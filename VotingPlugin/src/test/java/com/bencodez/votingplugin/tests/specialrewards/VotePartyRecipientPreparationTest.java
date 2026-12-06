package com.bencodez.votingplugin.tests.specialrewards;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

import java.lang.reflect.Field;
import java.sql.SQLException;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;
import java.util.UUID;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.RejectedExecutionException;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.function.Supplier;
import java.util.logging.Logger;

import org.bukkit.Bukkit;
import org.bukkit.configuration.file.YamlConfiguration;
import org.bukkit.entity.Entity;
import org.bukkit.entity.Player;
import org.bukkit.plugin.PluginManager;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import com.bencodez.advancedcore.AdvancedCorePlugin.UserStorageOwner;
import com.bencodez.advancedcore.api.misc.MiscUtils;
import com.bencodez.advancedcore.api.rewards.RewardHandler;
import com.bencodez.advancedcore.api.rewards.RewardOptions;
import com.bencodez.advancedcore.api.user.UserStorage;
import com.bencodez.advancedcore.api.user.usercache.UserDataCache;
import com.bencodez.advancedcore.api.user.usercache.UserDataManager;
import com.bencodez.advancedcore.api.user.userstorage.mysql.MySQL;
import com.bencodez.simpleapi.scheduler.BukkitScheduler;
import com.bencodez.simpleapi.sql.Column;
import com.bencodez.simpleapi.sql.DataType;
import com.bencodez.simpleapi.sql.mysql.queries.Query;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.config.SpecialRewardsConfig;
import com.bencodez.votingplugin.data.ServerData;
import com.bencodez.votingplugin.specialrewards.voteparty.VoteParty;
import com.bencodez.votingplugin.user.UserManager;
import com.bencodez.votingplugin.user.VotingPluginUser;

/** Controlled preparation boundaries, reusing the existing shared-reward fixtures. */
class VotePartyRecipientPreparationTest {
    private static final UUID ID = UUID.fromString("00000000-0000-0000-0000-000000000123");
    private final ArrayDeque<Runnable> storage = new ArrayDeque<>();
    private final ArrayDeque<Runnable> platform = new ArrayDeque<>();
    private final java.util.Map<String, AtomicInteger> counts = new java.util.HashMap<>();
    private final AtomicInteger personal = new AtomicInteger(3);
    private boolean worker;
    private ScheduledExecutorService timer;
    private final AtomicReference<Runnable> recoveryPulse = new AtomicReference<>();
    private Consumer<Runnable> platformSubmission = platform::add;
    private final AtomicReference<java.util.concurrent.ScheduledFuture<?>> recoveryHandle = new AtomicReference<>();
    private final List<com.bencodez.simpleapi.folialib.wrapper.task.WrappedTask> handles = new ArrayList<>();
    private final AtomicReference<UserStorageOwner> nativeOwner = new AtomicReference<>();
    private ServerData server;
    private com.bencodez.advancedcore.data.ServerData file;
    private PluginManager events;
    private YamlConfiguration fileRoot;
    private VotingPluginMain plugin;
    private UserDataManager manager;
    private MySQL mysql;
    private UserManager users;
    private VotingPluginUser user;
    private SpecialRewardsConfig config;
    private RewardHandler rewards;
    private YamlConfiguration rewardData;
    private VoteParty party;
    private MockedStatic<Bukkit> bukkit;
    private MockedStatic<com.bencodez.advancedcore.AdvancedCorePlugin> advancedCore;
    private MockedStatic<MiscUtils> misc;

    @BeforeEach
    @SuppressWarnings("unchecked")
    void setUp() throws Exception {
        plugin = mock(VotingPluginMain.class);
        var core = mock(com.bencodez.advancedcore.api.user.UserManager.class);
        manager = mock(UserDataManager.class);
        mysql = mock(MySQL.class, RETURNS_DEEP_STUBS);
        users = mock(UserManager.class);
        user = mock(VotingPluginUser.class);
        config = mock(SpecialRewardsConfig.class);
        server = mock(ServerData.class);
        fileRoot = new YamlConfiguration();
        var state = fileRoot.createSection("VotingPlugin");
        state.set("VoteParty.Total", 3);
        state.set("VoteParty.Voted", List.of(ID.toString()));
        rewardData = new YamlConfiguration();
        rewardData.set("VoteParty.VotesRequired", 3);
        rewards = mock(RewardHandler.class);
        when(plugin.getUserManager()).thenReturn(core);
        when(core.getDataManager()).thenReturn(manager);
        when(plugin.getVotingPluginUserManager()).thenReturn(users);
        when(plugin.getSpecialRewardsConfig()).thenReturn(config);
        var clock = mock(com.bencodez.advancedcore.api.time.TimeChecker.class);
        when(clock.getTime()).thenReturn(java.time.LocalDateTime.of(2026, 12, 5, 12, 0));
        when(plugin.getTimeChecker()).thenReturn(clock);
        when(plugin.getServerData()).thenReturn(server);
        file = mock(com.bencodez.advancedcore.data.ServerData.class);
        when(plugin.getServerDataFile()).thenReturn(file);
        when(file.mutateFinalData(any())).thenAnswer(c -> {
            assertTrue(worker, "recovery publication must stay off platform threads");
            ((Consumer<org.bukkit.configuration.file.FileConfiguration>) c.getArgument(0)).accept(fileRoot);
            return java.util.concurrent.CompletableFuture.completedFuture(null);
        });
        when(plugin.getRewardHandler()).thenReturn(rewards);
        when(plugin.getLogger()).thenReturn(mock(Logger.class));
        when(plugin.isEnabled()).thenReturn(true);
        when(plugin.getPlaceholders()).thenReturn(mock(com.bencodez.votingplugin.placeholders.PlaceHolders.class));
        when(server.getData()).thenAnswer(c -> fileRoot.getConfigurationSection("VotingPlugin"));
        doAnswer(c -> { fileRoot.getConfigurationSection("VotingPlugin").set(c.getArgument(0), c.getArgument(1)); return null; })
                .when(server).setInt(anyString(), anyInt());
        doAnswer(c -> { fileRoot.getConfigurationSection("VotingPlugin").set(c.getArgument(0), c.getArgument(1)); return null; })
                .when(server).setStringList(anyString(), anyList());
        when(config.isVotePartyEnabled()).thenReturn(true);
        when(config.isVotePartyGiveAllPlayers()).thenReturn(true);
        when(config.isVotePartyResetCount()).thenReturn(true);
        when(config.getVotePartyVotesRequired()).thenReturn(3);
        when(config.getVotePartyUserVotesRequired()).thenReturn(2);
        when(config.getData()).thenReturn(rewardData);
        when(config.getVotePartyRewardsPath()).thenReturn("VoteParty.Rewards");
        when(manager.hasSharedSqlBackend()).thenReturn(true);
        timer = mock(ScheduledExecutorService.class);
        when(manager.getTimer()).thenReturn(timer);
        acceptStorageSubmissions();
        var recoveryTimer = mock(ScheduledExecutorService.class);
        when(plugin.getTimer()).thenReturn(recoveryTimer);
        doAnswer(c -> {
            recoveryPulse.set(c.getArgument(0));
            var cancelled = new java.util.concurrent.atomic.AtomicBoolean();
            var handle = mock(java.util.concurrent.ScheduledFuture.class);
            when(handle.isCancelled()).thenAnswer(call -> cancelled.get());
            when(handle.cancel(anyBoolean())).thenAnswer(call -> { cancelled.set(true); return true; });
            recoveryHandle.set(handle); return handle;
        }).when(recoveryTimer).scheduleWithFixedDelay(any(Runnable.class), eq(1L), eq(1L), eq(java.util.concurrent.TimeUnit.SECONDS));
        when(timer.schedule(any(Runnable.class), anyLong(), any(java.util.concurrent.TimeUnit.class)))
                .thenReturn(mock(java.util.concurrent.ScheduledFuture.class));
        doAnswer(c -> {
            assertTrue(worker, "maintenance must stay on the worker");
            ((Runnable) c.getArgument(0)).run(); return null;
        }).when(manager).runStorageMaintenance(any(Runnable.class));
        when(mysql.getTableName()).thenReturn("synthetic_users");
        when(mysql.qi(anyString())).thenAnswer(c -> "`" + c.getArgument(0) + "`");
        when(rewards.giveRewardAsync(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class)))
                .thenReturn(java.util.concurrent.CompletableFuture.completedFuture(null));
        when(manager.isPlatformOwnedThread()).thenAnswer(c -> !worker);
        nativeOwner.set(new UserStorageOwner(UserStorage.MYSQL, mysql, null));
        when(manager.sharedNativeUserStorageOwner()).thenAnswer(c -> nativeOwner.get());
        when(manager.withSharedNativeUserStorage(any())).thenAnswer(c -> {
            assertTrue(worker, "native admission must stay on the storage worker");
            return ((Function<UserStorageOwner, ?>) c.getArgument(0)).apply(nativeOwner.get());
        });
        org.mockito.stubbing.Answer<Boolean> defer = c -> {
            if (worker && c.getArguments().length == 4) return false;
            Supplier<Object> work = c.getArgument(0);
            Consumer<Object> success = c.getArgument(1);
            Consumer<Throwable> failure = c.getArgument(2);
            storage.add(() -> {
                try { Object result = work.get(); platform.add(() -> success.accept(result)); }
                catch (RuntimeException error) { platform.add(() -> failure.accept(error)); }
            });
            return true;
        };
        when(manager.deferSharedStorageResult(any(), any(), any(), nullable(Entity.class))).thenAnswer(defer);
        when(manager.deferSharedStorageResultFromPlatform(any(), any(), any())).thenAnswer(defer);
        when(manager.deferSharedStorageWork(any())).thenAnswer(c -> {
            if (worker) return false;
            storage.add(c.getArgument(0)); return true;
        });
        when(manager.getPublishedCache(ID)).thenReturn(mock(UserDataCache.class));
        when(user.getJavaUUID()).thenReturn(ID);
        when(user.getUUID()).thenReturn(ID.toString());
        when(user.getPlugin()).thenReturn(plugin);
        when(user.isOnline()).thenReturn(true);
        when(user.getVotePartyVotes()).thenAnswer(c -> personal.get());
        doAnswer(c -> { personal.set(c.getArgument(0)); return null; }).when(user).setVotePartyVotes(anyInt());
        doAnswer(c -> { personal.set(0); return null; }).when(core)
                .removeAllKeyValues("VotePartyVotes", DataType.INTEGER);
        when(users.getVotingPluginUser(ID, true)).thenReturn(user);
        // Model the legacy UUID API: null query failure becomes an empty result.
        when(users.getAllUUIDs()).thenAnswer(c -> {
            ArrayList<Column> rows = mysql.getRowsQuery();
            return rows == null ? new ArrayList<>() : new ArrayList<>();
        });
        when(mysql.getRowsQuery()).thenReturn(new ArrayList<>());
        var scheduler = mock(BukkitScheduler.class);
        when(plugin.getBukkitScheduler()).thenReturn(scheduler);
        var folia = mock(com.bencodez.simpleapi.folialib.FoliaLib.class);
        var implementation = mock(com.bencodez.simpleapi.folialib.impl.PlatformScheduler.class);
        when(scheduler.getFoliaLib()).thenReturn(folia);
        when(folia.getImpl()).thenReturn(implementation);
        when(implementation.runLater(any(Runnable.class), anyLong())).thenAnswer(c -> {
            platformSubmission.accept(c.getArgument(0));
            var handle = mock(com.bencodez.simpleapi.folialib.wrapper.task.WrappedTask.class);
            handles.add(handle); return handle;
        });
        when(implementation.runAtEntityLater(any(Entity.class), any(Runnable.class), any(Runnable.class), anyLong()))
                .thenAnswer(c -> {
                    platform.add(c.getArgument(1));
                    return mock(com.bencodez.simpleapi.folialib.wrapper.task.WrappedTask.class);
                });
        doAnswer(c -> { platformSubmission.accept(c.getArgument(1)); return null; })
                .when(scheduler).runTask(eq(plugin), any(Runnable.class));
        doAnswer(c -> { platformSubmission.accept(c.getArgument(1)); return null; })
                .when(scheduler).runTask(eq(plugin), any(Runnable.class), any(Entity.class));
        bukkit = mockStatic(Bukkit.class);
        var coreInstance = mock(com.bencodez.advancedcore.AdvancedCorePlugin.class, RETURNS_DEEP_STUBS);
        when(coreInstance.getOptions().getServer()).thenReturn("synthetic-backend");
        advancedCore = mockStatic(com.bencodez.advancedcore.AdvancedCorePlugin.class);
        advancedCore.when(com.bencodez.advancedcore.AdvancedCorePlugin::getInstance).thenReturn(coreInstance);
        var player = mock(Player.class);
        when(player.getUniqueId()).thenReturn(ID);
        when(player.getName()).thenReturn("SyntheticVoter");
        when(users.getVotingPluginUser(player)).thenReturn(user);
        bukkit.when(Bukkit::getOnlinePlayers).thenReturn(List.of(player));
        events = mock(PluginManager.class);
        bukkit.when(Bukkit::getPluginManager).thenReturn(events);
        var platformServer = mock(org.bukkit.Server.class);
        when(plugin.getServer()).thenReturn(platformServer);
        when(platformServer.getPluginManager()).thenReturn(events);
        misc = mockStatic(MiscUtils.class);
        misc.when(MiscUtils::getInstance).thenReturn(mock(MiscUtils.class));
        counts.put(ID.toString(), personal);
        doAnswer(c -> { counts.values().forEach(value -> value.set(0)); return null; }).when(core)
                .removeAllKeyValues("VotePartyVotes", DataType.INTEGER);
        party = new VoteParty(plugin);
        when(plugin.getVoteParty()).thenReturn(party);
    }

    @AfterEach
    void closeStatics() { advancedCore.close(); misc.close(); bukkit.close(); }

    private void acceptStorageSubmissions() {
        doAnswer(c -> { storage.add(c.getArgument(0)); return null; }).when(timer).execute(any(Runnable.class));

    }

    private void recoveryPulse() {
        assertNotNull(recoveryPulse.get(), "recovery must have a wakeup independent of the failed user-storage job");
        if (!recoveryHandle.get().isCancelled()) recoveryPulse.get().run();
    }

    private void drain() {
        for (int steps = 0; !storage.isEmpty() || !platform.isEmpty(); steps++) {
            assertTrue(steps < 100, "completion must be bounded");
            while (!storage.isEmpty()) {
                worker = true;
                try { storage.remove().run(); } finally { worker = false; }
            }
            while (!platform.isEmpty()) platform.remove().run();
        }
    }

    @Test void callerAdmissionDoesNotQueryOrDebitOrBroadcast() {
        party.check(user, false);
        verify(mysql, never()).getRowsQuery(); assertEquals(3, party.getTotalVotes());
        assertEquals(3, personal.get()); verify(rewards, never()).giveReward(any(), any(), anyString(), any());
        misc.verify(() -> MiscUtils.getInstance(), never());
    }
    @Test void onlineOnlySkipsStoredEnumeration() {
        when(config.isVotePartyGiveOnlinePlayersOnly()).thenReturn(true);
        party.giveRewards(user, false); drain(); verify(mysql, never()).getRowsQuery();
    }
    @Test void enumerationFailureDoesNotConsumeCountsOrSendEffects() {
        when(mysql.getRowsQuery()).thenReturn(null);
        party.check(user, false); drain();
        assertEquals(3, party.getTotalVotes()); assertEquals(3, personal.get());
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
    }
    @Test void successfulEmptyQueryStillGivesOrdinaryOnlineRewards() {
        when(mysql.getRowsQuery()).thenAnswer(c -> {
            assertTrue(worker, "SQL must use storage worker");
            assertFalse(Thread.holdsLock(party), "SQL must not hold party monitor");
            return new ArrayList<>();
        });
        party.check(user, false); drain();
        verify(mysql).getRowsQuery(); assertEquals(0, party.getTotalVotes());
        verify(rewards).giveReward(eq(user), matchingRewardData(), eq("VoteParty.Rewards"), any(RewardOptions.class));
    }
    private org.bukkit.configuration.file.FileConfiguration matchingRewardData() {
        return argThat(data -> data != null && data.saveToString().equals(rewardData.saveToString()));
    }
    private VotingPluginUser anotherUser(String id) {
        UUID uuid = UUID.fromString(id);
        var count = new AtomicInteger(); counts.put(id, count);
        var other = mock(VotingPluginUser.class);
        when(other.getPlugin()).thenReturn(plugin); when(other.getUUID()).thenReturn(id);
        when(other.getJavaUUID()).thenReturn(uuid); when(other.isOnline()).thenReturn(true);
        when(other.getVotePartyVotes()).thenAnswer(c -> count.get());
        doAnswer(c -> { count.set(c.getArgument(0)); return null; }).when(other).setVotePartyVotes(anyInt());
        when(users.getVotingPluginUser(uuid, true)).thenReturn(other);
        when(manager.getPublishedCache(uuid)).thenReturn(mock(UserDataCache.class));
        return other;
    }
    @Test void laterDistinctCohortsAreNotClearedOrRewardedByEarlierPreparation() {
        when(config.isVotePartyGiveAllPlayers()).thenReturn(false);
        when(config.getVotePartyUserVotesRequired()).thenReturn(0);
        var second = anotherUser("00000000-0000-0000-0000-000000000456");
        var third = anotherUser("00000000-0000-0000-0000-000000000789");
        var number = new AtomicInteger();
        var broadcaster = MiscUtils.getInstance();
        doAnswer(c -> { number.incrementAndGet(); return null; }).when(broadcaster).broadcast(nullable(String.class));
        var rewarded = new java.util.HashMap<String, Integer>();
        doAnswer(c -> { VotingPluginUser current = c.getArgument(0); rewarded.put(current.getUUID(), number.get()); return null; })
                .when(rewards).giveReward(any(VotingPluginUser.class), matchingRewardData(), anyString(), any(RewardOptions.class));
        party.check(user, false);
        worker = true; try { storage.remove().run(); } finally { worker = false; }
        assertFalse(platform.isEmpty(), "party preparation owns a pending platform snapshot");
        for (var next : List.of(second, third)) for (int n = 0; n < 3; n++) {
            party.addTotal(next); party.addVotePlayer(next);
        }
        drain();
        assertEquals(0, party.getTotalVotes());
        assertEquals(3, number.get());
        assertEquals(1, rewarded.get(ID.toString())); assertEquals(2, rewarded.get(second.getUUID()));
        assertEquals(3, rewarded.get(third.getUUID()), "future cohort must reach its own party");
    }
    @Test void queryAndDetachedLookupDoNotHoldThePartyMonitor() {
        when(mysql.getRowsQuery()).thenAnswer(c -> {
            assertTrue(worker);
            var ownerAdmission = java.util.concurrent.CompletableFuture.runAsync(() -> {
                synchronized (party) { /* A platform admission can acquire the monitor while SQL is blocked. */ }
            });
            ownerAdmission.get(2, java.util.concurrent.TimeUnit.SECONDS);
            assertFalse(Thread.holdsLock(party));
            return new ArrayList<>();
        });
        when(users.getVotingPluginUser(ID, true)).thenAnswer(c -> {
            assertTrue(worker); assertFalse(Thread.holdsLock(party), "detached user lookup must not hold party monitor");
            return user;
        });
        party.check(user, false); drain();
        verify(mysql).getRowsQuery();
    }

    private void startBeforePlatformSnapshot() {
        party.check(user, false);
        worker = true; try { storage.remove().run(); } finally { worker = false; }
    }
    @Test void queryFailureCanRecoverWithoutReplacingThePartyState() {
        when(mysql.getRowsQuery()).thenReturn(null); party.check(user, false); drain();
        assertEquals(3, party.getTotalVotes());
        when(mysql.getRowsQuery()).thenReturn(new ArrayList<>()); party.check(user, false); drain();
        assertEquals(0, party.getTotalVotes()); verify(mysql, times(2)).getRowsQuery();
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
    }
    @Test void malformedStoredUuidFailsBeforeDebit() {
        when(mysql.getRowsQuery()).thenReturn(new ArrayList<>(List.of(new Column("uuid",
                new com.bencodez.simpleapi.sql.data.DataValueString("not-a-uuid")))));
        party.check(user, false); drain(); assertEquals(3, party.getTotalVotes()); assertEquals(3, personal.get());
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
    }
    @Test void resetBeforePlatformSnapshotInvalidatesPreparation() {
        startBeforePlatformSnapshot(); party.reset(true); drain();
        assertEquals(0, party.getTotalVotes()); verify(mysql, never()).getRowsQuery();
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
    }
    @Test void thresholdChangeBeforePlatformSnapshotDoesNotConsumeTheOldThreshold() {
        startBeforePlatformSnapshot(); when(config.getVotePartyVotesRequired()).thenReturn(6); drain();
        assertEquals(3, party.getTotalVotes()); assertEquals(3, personal.get());
        verify(mysql, never()).getRowsQuery();
    }
    @Test void cancellationKeepsReleasedDebitAndPersonalEligibility() {
        doAnswer(c -> { ((com.bencodez.votingplugin.events.VotePartyEvent)c.getArgument(0)).setCancelled(true); return null; })
                .when(events).callEvent(any(com.bencodez.votingplugin.events.VotePartyEvent.class));
        party.check(user, false); drain(); assertEquals(0, party.getTotalVotes()); assertEquals(3, personal.get());
        verify(mysql, never()).getRowsQuery();
    }
    @Test void dayAndWeekRestrictionsDoNotStartPreparation() {
        when(config.isVotePartyOnlyOncePerDay()).thenReturn(true); when(server.isLastVotePartySameDay()).thenReturn(true);
        party.check(user, false); drain(); verify(mysql, never()).getRowsQuery();
        when(config.isVotePartyOnlyOncePerDay()).thenReturn(false);
        when(config.isVotePartyOnlyOncePerWeek()).thenReturn(true); when(server.isLastVotePartySameWeek()).thenReturn(true);
        party.check(user, false); drain(); verify(mysql, never()).getRowsQuery(); assertEquals(3, party.getTotalVotes());
    }
    @Test void ownerReplacementBeforePreparationDoesNotConsumeCounts() {
        startBeforePlatformSnapshot(); nativeOwner.set(new UserStorageOwner(UserStorage.MYSQL, mock(MySQL.class), null));
        drain(); verify(mysql, never()).getRowsQuery(); assertEquals(3, party.getTotalVotes()); assertEquals(3, personal.get());
    }
    @Test void eventFailureReleasesPreparationForTheNextAttempt() {
        doThrow(new IllegalStateException("synthetic event failure")).doNothing().when(events)
                .callEvent(any(com.bencodez.votingplugin.events.VotePartyEvent.class));
        party.check(user, false); assertDoesNotThrow(this::drain);
        assertEquals(3, party.getTotalVotes());
        party.check(user, false); drain(); assertEquals(0, party.getTotalVotes());
    }

    @Test void onlineAndOfflineStoredRecipientsAreDeduplicatedWithTheirPersonalMinimum() {
        var offline = anotherUser("00000000-0000-0000-0000-000000000456");
        when(offline.isOnline()).thenReturn(false); counts.get(offline.getUUID()).set(3);
        String offlineId = offline.getUUID();
        when(mysql.getRowsQuery()).thenReturn(new ArrayList<>(List.of(
                new Column("uuid", new com.bencodez.simpleapi.sql.data.DataValueString(ID.toString())),
                new Column("uuid", new com.bencodez.simpleapi.sql.data.DataValueString(offlineId)),
                new Column("uuid", new com.bencodez.simpleapi.sql.data.DataValueString(offlineId)))));
        party.check(user, false); drain();
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
        var options = org.mockito.ArgumentCaptor.forClass(RewardOptions.class);
        verify(rewards).giveReward(eq(offline), matchingRewardData(), anyString(), options.capture());
        assertFalse(options.getValue().isOnline());
    }
    @Test void personalMinimumIsCapturedBeforeTheOrdinaryReset() {
        personal.set(1); party.check(user, false); drain();
        assertEquals(0, party.getTotalVotes());
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
    }
    @Test void forcedManualPartyKeepsOrdinaryOptionsAndDoesNotFireAutomaticEvent() {
        party.giveRewards(user, true); drain();
        assertEquals(3, party.getTotalVotes());
        verify(events, never()).callEvent(any(com.bencodez.votingplugin.events.VotePartyEvent.class));
        var options = org.mockito.ArgumentCaptor.forClass(RewardOptions.class);
        verify(rewards).giveReward(eq(user), matchingRewardData(), eq("VoteParty.Rewards"), options.capture());
        assertEquals("synthetic-backend", options.getValue().getServer());
        assertEquals("true", options.getValue().getPlaceholders().get("FirstVotePartyToday"));
    }
    @Test void disabledPluginBeforeOwnerSnapshotDoesNotConsumeParty() {
        startBeforePlatformSnapshot(); when(plugin.isEnabled()).thenReturn(false); drain();
        assertEquals(3, party.getTotalVotes()); assertEquals(3, personal.get()); verify(mysql, never()).getRowsQuery();
    }

    @Test void cacheRepopulationFailureAfterMaintenanceDoesNotConsumeTheParty() {
        var retired = new java.util.concurrent.atomic.AtomicBoolean();
        var published = mock(UserDataCache.class);
        when(manager.getPublishedCache(ID)).thenAnswer(c -> retired.get() ? null : published);
        doAnswer(c -> { retired.set(true); ((Runnable)c.getArgument(0)).run(); return null; })
                .when(manager).runStorageMaintenance(any(Runnable.class));
        party.check(user, false); drain();
        assertEquals(3, party.getTotalVotes()); assertEquals(3, personal.get());
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
    }
    @Test void failedQueryRetainsTheOriginalCohortAlongsideLaterVotes() {
        when(config.isVotePartyGiveAllPlayers()).thenReturn(true);
        var second = anotherUser("00000000-0000-0000-0000-000000000456");
        when(mysql.getRowsQuery()).thenReturn(null);
        startBeforePlatformSnapshot();
        for (int n = 0; n < 3; n++) { party.addTotal(second); party.addVotePlayer(second); }
        drain(); assertEquals(6, party.getTotalVotes()); assertEquals(3, personal.get());
        when(config.isVotePartyGiveAllPlayers()).thenReturn(false);
        when(mysql.getRowsQuery()).thenReturn(new ArrayList<>());
        party.check(user, false); drain();
        assertEquals(0, party.getTotalVotes());
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
        verify(rewards).giveReward(eq(second), matchingRewardData(), anyString(), any(RewardOptions.class));
    }

    @Test void zeroThresholdKeepsOnePartyPerExplicitCheckInsteadOfAnAutomaticLoop() {
        when(config.getVotePartyVotesRequired()).thenReturn(0);
        rewardData.set("VoteParty.VotesRequired", 0);
        party.check(user, false); drain();
        assertEquals(3, party.getTotalVotes());
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
    }

    @Test void rejectedCommittedWakeupRetainsPayloadAndThenChecksTheNextParty() {
        var attempts = new AtomicInteger(); var rejected = new AtomicInteger();
        platformSubmission = task -> {
            if (attempts.incrementAndGet() == 2) { rejected.incrementAndGet(); throw new RejectedExecutionException(); }
            platform.add(task);
        };
        startBeforePlatformSnapshot();
        for (int n = 0; n < 3; n++) party.addTotal(user);
        drain(); assertEquals(1, rejected.get()); assertEquals(3, party.getTotalVotes());
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
        recoveryPulse(); drain();
        assertEquals(0, party.getTotalVotes());
        verify(rewards, times(2)).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
        recoveryPulse(); drain();
        verify(rewards, times(2)).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
    }
    @Test void cancelledPrestartWakeupCanRecoverWithoutAnotherVote() {
        startBeforePlatformSnapshot();
        Runnable stale = platform.remove();
        if (!handles.isEmpty()) when(handles.get(0).isCancelled()).thenReturn(true);
        recoveryPulse(); drain();
        assertEquals(0, party.getTotalVotes());
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
        stale.run(); drain();
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
    }
    @Test void forceWhileAutomaticPreparationIsCancelledStillRunsInWorkerOrder() {
        doAnswer(c -> { ((com.bencodez.votingplugin.events.VotePartyEvent)c.getArgument(0)).setCancelled(true); return null; })
                .when(events).callEvent(any(com.bencodez.votingplugin.events.VotePartyEvent.class));
        startBeforePlatformSnapshot(); party.giveRewards(user, true); drain();
        var options = org.mockito.ArgumentCaptor.forClass(RewardOptions.class);
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), options.capture());
        assertEquals("synthetic-backend", options.getValue().getServer());
        assertEquals(0, party.getTotalVotes());
    }
    @Test void forceWhileAutomaticQueryFailsIsRetainedForItsOwnAttempt() {
        when(mysql.getRowsQuery()).thenReturn(null, new ArrayList<>());
        startBeforePlatformSnapshot(); party.giveRewards(user, true); drain();
        verify(mysql, times(2)).getRowsQuery();
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
        assertEquals(3, party.getTotalVotes());
    }
    @Test void metadataSettersPublishInsideTheSameLockAsInvalidation() {
        doAnswer(c -> {
            assertTrue(Thread.holdsLock(party), "count publication must exclude cohort snapshot");
            fileRoot.getConfigurationSection("VotingPlugin").set(c.getArgument(0), c.getArgument(1)); return null;
        }).when(server).setInt(anyString(), anyInt());
        doAnswer(c -> {
            assertTrue(Thread.holdsLock(party), "voter publication must exclude cohort snapshot");
            fileRoot.getConfigurationSection("VotingPlugin").set(c.getArgument(0), c.getArgument(1)); return null;
        }).when(server).setStringList(anyString(), anyList());
        party.setTotalVotes(3); party.setVotedUsers(new ArrayList<>(List.of(ID.toString())));
    }
    @Test void futureSuffixIsCapturedUnderTheInvalidationLock() throws Exception {
        var guarded = new ArrayList<String>() {
            @Override public String get(int index) {
                assertTrue(Thread.holdsLock(party), "future suffix read must exclude invalidation");
                return super.get(index);
            }
        };
        Field field = VoteParty.class.getDeclaredField("contributions"); field.setAccessible(true); field.set(party, guarded);
        startBeforePlatformSnapshot(); party.addTotal(user); drain();
        assertEquals(1, party.getTotalVotes());
    }
    @Test @SuppressWarnings("unchecked")
    void retiredEntitySchedulerUsesDistinctOfflineFallback() {
        var player = mock(Player.class); when(player.getUniqueId()).thenReturn(ID);
        bukkit.when(() -> Bukkit.getPlayer(ID)).thenReturn(player);
        var scheduler = plugin.getBukkitScheduler().getFoliaLib().getImpl();
        when(scheduler.runAtEntityWithFallback(eq(player), any(), any(Runnable.class)))
                .thenReturn(com.bencodez.votingplugin.tests.util.EntityTaskResultTestCompat.schedulerRetired());
        party.check(user, false); drain();
        var options = org.mockito.ArgumentCaptor.forClass(RewardOptions.class);
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), options.capture());
        assertFalse(options.getValue().isOnline(), "retirement fallback must use ordinary offline reward behavior");
    }

    @Test void rejectedInitialWakeupRecoversWithoutAnotherVote() {
        var attempts = new java.util.concurrent.atomic.AtomicInteger();
        platformSubmission = task -> {
            if (attempts.getAndIncrement() == 0) throw new java.util.concurrent.RejectedExecutionException();
            platform.add(task);
        };
        party.check(user, false); drain();
        assertEquals(3, party.getTotalVotes());
        recoveryPulse(); drain();
        assertEquals(0, party.getTotalVotes());
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
    }

    @Test void onlineOnlyRecipientLoggingOutAfterPreparationGetsNoOfflineReward() {
        when(config.isVotePartyGiveOnlinePlayersOnly()).thenReturn(true);
        startBeforePlatformSnapshot(); platform.remove().run();
        worker = true; try { while (!storage.isEmpty()) storage.remove().run(); } finally { worker = false; }
        assertEquals(0, party.getTotalVotes(), "preparation committed before logout");
        when(user.isOnline()).thenReturn(false);
        drain();
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
    }
    @Test @SuppressWarnings("unchecked")
    void onlineOnlyRetiredEntityDoesNotFallBackToOfflineReward() {
        when(config.isVotePartyGiveOnlinePlayersOnly()).thenReturn(true);
        var player = mock(Player.class); when(player.getUniqueId()).thenReturn(ID);
        bukkit.when(() -> Bukkit.getPlayer(ID)).thenReturn(player);
        var scheduler = plugin.getBukkitScheduler().getFoliaLib().getImpl();
        when(scheduler.runAtEntityWithFallback(eq(player), any(), any(Runnable.class)))
                .thenReturn(com.bencodez.votingplugin.tests.util.EntityTaskResultTestCompat.schedulerRetired());
        party.check(user, false); drain();
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
    }

    @Test void committedEffectsKeepTheirConfigurationAcrossReload() {
        rewardData.set("VoteParty.Rewards.Messages", List.of("original reward"));
        when(config.getVotePartyBroadcast()).thenReturn("original broadcast");
        rewardData.set("VoteParty.Broadcast", "original broadcast");
        startBeforePlatformSnapshot(); platform.remove().run();
        worker = true; try { while (!storage.isEmpty()) storage.remove().run(); } finally { worker = false; }
        assertEquals(0, party.getTotalVotes());
        rewardData.set("VoteParty.Rewards.Messages", List.of("replacement reward"));
        when(config.getVotePartyBroadcast()).thenReturn("replacement broadcast");
        drain();
        var data = org.mockito.ArgumentCaptor.forClass(org.bukkit.configuration.file.FileConfiguration.class);
        verify(rewards).giveReward(eq(user), data.capture(), anyString(), any(RewardOptions.class));
        assertEquals(List.of("original reward"), data.getValue().getStringList("VoteParty.Rewards.Messages"));
        var broadcaster = MiscUtils.getInstance();
        verify(broadcaster).broadcast("original broadcast");
        verify(broadcaster, never()).broadcast("replacement broadcast");
    }
    @Test void parkedForceRetainsWakeupAfterTransientWorkerRejection() {
        startBeforePlatformSnapshot(); party.giveRewards(user, true);
        worker = true; try { while (!storage.isEmpty()) storage.remove().run(); } finally { worker = false; }
        var rejected = new java.util.concurrent.atomic.AtomicBoolean();
        doAnswer(c -> {
            if (!rejected.getAndSet(true)) throw new RejectedExecutionException();
            storage.add(c.getArgument(0)); return null;
        }).when(timer).execute(any(Runnable.class));
        doAnswer(c -> { ((com.bencodez.votingplugin.events.VotePartyEvent)c.getArgument(0)).setCancelled(true); return null; })
                .when(events).callEvent(any(com.bencodez.votingplugin.events.VotePartyEvent.class));
        drain(); recoveryPulse(); drain();
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
    }
    @Test void cancelledTrackedCohortAdvancesGlobalPositionWithoutDiscardingFutureContributions() {
        when(config.isVotePartyGiveAllPlayers()).thenReturn(false);
        when(config.getVotePartyUserVotesRequired()).thenReturn(0);
        var second = anotherUser("00000000-0000-0000-0000-000000000456");
        var third = anotherUser("00000000-0000-0000-0000-000000000789");
        var eventsSeen = new AtomicInteger();
        doAnswer(c -> {
            if (eventsSeen.incrementAndGet() == 2)
                ((com.bencodez.votingplugin.events.VotePartyEvent)c.getArgument(0)).setCancelled(true);
            return null;
        }).when(events).callEvent(any(com.bencodez.votingplugin.events.VotePartyEvent.class));
        startBeforePlatformSnapshot();
        for (var next : List.of(second, third)) for (int n = 0; n < 3; n++) {
            party.addTotal(next); party.addVotePlayer(next);
        }
        drain();
        assertEquals(3, eventsSeen.get(), "complete suffix resumes without another vote");
        assertEquals(0, party.getTotalVotes());
        verify(rewards).giveReward(eq(third), matchingRewardData(), anyString(), any(RewardOptions.class));
    }

    @Test void cancelledAccountingUsesTheOrderedStorageWorker() {
        doAnswer(c -> {
            assertTrue(worker, "cancelled accounting must serialize with accepted votes");
            fileRoot.getConfigurationSection("VotingPlugin").set(c.getArgument(0), c.getArgument(1)); return null;
        }).when(server).setInt(anyString(), anyInt());
        doAnswer(c -> { ((com.bencodez.votingplugin.events.VotePartyEvent)c.getArgument(0)).setCancelled(true); return null; })
                .when(events).callEvent(any(com.bencodez.votingplugin.events.VotePartyEvent.class));
        party.check(user, false); drain(); assertEquals(0, party.getTotalVotes());
    }
    @Test void cancellationDrainsAnAlreadyCompleteSuffixWithoutAnotherVote() {
        var seen = new AtomicInteger();
        doAnswer(c -> {
            if (seen.incrementAndGet() == 1)
                ((com.bencodez.votingplugin.events.VotePartyEvent)c.getArgument(0)).setCancelled(true);
            return null;
        }).when(events).callEvent(any(com.bencodez.votingplugin.events.VotePartyEvent.class));
        startBeforePlatformSnapshot();
        for (int n = 0; n < 3; n++) party.addTotal(user);
        party.check(user, false); drain();
        assertEquals(0, party.getTotalVotes()); assertEquals(2, seen.get());
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
    }
    @Test void resetDisabledRetainsOneCoalescedCheckDuringPreparationWithoutLooping() {
        when(config.isVotePartyResetCount()).thenReturn(false);
        when(config.getVotePartyUserVotesRequired()).thenReturn(0);
        var seen = new AtomicInteger();
        doAnswer(c -> { seen.incrementAndGet(); return null; })
                .when(events).callEvent(any(com.bencodez.votingplugin.events.VotePartyEvent.class));
        startBeforePlatformSnapshot();
        party.addTotal(user); party.check(user, false); party.check(user, false);
        drain();
        assertEquals(4, party.getTotalVotes()); assertEquals(2, seen.get());
        verify(rewards, times(2)).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
    }
    @Test void workerCounterReadAndPublicationShareTheMetadataLock() {
        var current = fileRoot.getConfigurationSection("VotingPlugin");
        var guarded = mock(org.bukkit.configuration.ConfigurationSection.class,
                org.mockito.AdditionalAnswers.delegatesTo(current));
        doAnswer(c -> {
            assertTrue(Thread.holdsLock(party), "worker counter read must not precede admission lock");
            return current.getInt(c.getArgument(0));
        }).when(guarded).getInt("VoteParty.Total");
        when(server.getData()).thenReturn(guarded);
        party.addTotal(user);
        worker = true; try { storage.remove().run(); } finally { worker = false; }
    }

    @Test void rejectedCancelledContinuationRetriesTheSameEventAndDebit() {
        startBeforePlatformSnapshot();
        var rejected = new java.util.concurrent.atomic.AtomicBoolean();
        doAnswer(c -> {
            if (!rejected.getAndSet(true)) throw new RejectedExecutionException();
            storage.add(c.getArgument(0)); return null;
        }).when(timer).execute(any(Runnable.class));
        doAnswer(c -> { ((com.bencodez.votingplugin.events.VotePartyEvent)c.getArgument(0)).setCancelled(true); return null; })
                .when(events).callEvent(any(com.bencodez.votingplugin.events.VotePartyEvent.class));
        drain(); assertEquals(3, party.getTotalVotes());
        recoveryPulse(); drain();
        assertEquals(0, party.getTotalVotes(), "the retained cancellation must debit once after worker recovery");
        assertEquals(3, personal.get());
        verify(events).callEvent(any(com.bencodez.votingplugin.events.VotePartyEvent.class));
        recoveryPulse(); drain(); assertEquals(0, party.getTotalVotes());
    }
    @Test void syntheticSuffixCheckDoesNotReplaceExplicitPendingRouting() {
        startBeforePlatformSnapshot();
        for (int n = 0; n < 3; n++) party.addTotal(user);
        party.check(user, true); drain();
        var options = org.mockito.ArgumentCaptor.forClass(RewardOptions.class);
        verify(rewards, times(2)).giveReward(eq(user), matchingRewardData(), anyString(), options.capture());
        assertEquals("synthetic-backend", options.getAllValues().get(1).getServer());
        assertEquals(0, party.getTotalVotes());
    }

    private void assertTriggeringVoteReminder(boolean cancelled, boolean queryFailure, int expectedNeeded) {
        party.setTotalVotes(2);
        when(user.getPlayerName()).thenReturn("SyntheticVoter");
        when(config.getVotePartyVoteReminderAtVotes()).thenReturn(new ArrayList<>(List.of(0, 3)));
        when(config.getVotePartyVoteReminderBroadcast()).thenReturn("needed-%votesrequired%");
        if (cancelled) doAnswer(c -> {
            ((com.bencodez.votingplugin.events.VotePartyEvent)c.getArgument(0)).setCancelled(true); return null;
        }).when(events).callEvent(any(com.bencodez.votingplugin.events.VotePartyEvent.class));
        if (queryFailure) when(mysql.getRowsQuery()).thenReturn(null);
        party.vote(user, true, false, true); drain();
        var broadcaster = MiscUtils.getInstance();
        verify(broadcaster).broadcast("needed-" + expectedNeeded);
        verify(broadcaster, never()).broadcast("needed-" + (expectedNeeded == 0 ? 3 : 0));
    }
    @Test void successfulTriggerReminderUsesConfirmedDebitedTotal() {
        assertTriggeringVoteReminder(false, false, 3);
    }
    @Test void cancelledTriggerReminderUsesConfirmedDebitedTotal() {
        assertTriggeringVoteReminder(true, false, 3);
    }
    @Test void failedPreparationReminderUsesUnconsumedTotal() {
        assertTriggeringVoteReminder(false, true, 0);
    }
    @Test void reloadBeforeCommitCannotAttachReplacementEffectsToTheOldCohort() {
        rewardData.set("VoteParty.Rewards.Messages", List.of("original reward"));
        startBeforePlatformSnapshot();
        var replacement = new YamlConfiguration();
        replacement.set("VoteParty.Rewards.Messages", List.of("replacement reward"));
        doReturn(replacement).when(config).getData();
        drain();
        assertEquals(3, party.getTotalVotes(), "old preparation must be invalidated before debit on config publication change");
        assertEquals(3, personal.get());
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
    }
    @Test void effectScalarsAndYamlComeFromOneConfigurationPublication() {
        rewardData.set("VoteParty.Broadcast", "original broadcast");
        rewardData.set("VoteParty.Rewards.Messages", List.of("original reward"));
        when(config.getVotePartyBroadcast()).thenReturn("replacement scalar");
        party.check(user, false); drain();
        var broadcaster = MiscUtils.getInstance();
        verify(broadcaster).broadcast("original broadcast");
        verify(broadcaster, never()).broadcast("replacement scalar");
    }

    @Test void inProgressReloadCannotPrepareUsingStaleThresholdFields() {
        rewardData.set("VoteParty.VotesRequired", 100);
        party.check(user, false); drain();
        assertEquals(3, party.getTotalVotes()); assertEquals(3, personal.get());
        verify(mysql, never()).getRowsQuery();
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
    }
    @Test void inProgressReloadCannotPrepareUsingStaleEligibilityFields() {
        rewardData.set("VoteParty.UserVotesRequired", 100);
        party.check(user, false); drain();
        assertEquals(3, party.getTotalVotes()); assertEquals(3, personal.get());
        verify(mysql, never()).getRowsQuery();
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
    }

    @Test void absentEffectFieldsPreserveTheExistingConfiguredFallback() {
        when(config.getVotePartyBroadcast()).thenReturn("retained broadcast");
        party.check(user, false); drain();
        var broadcaster = MiscUtils.getInstance();
        verify(broadcaster).broadcast("retained broadcast");
    }

    @Test void asynchronousPartyEventUsesTheStorageWorkerProviderContract() {
        doAnswer(c -> {
            var event = (com.bencodez.votingplugin.events.VotePartyEvent)c.getArgument(0);
            assertTrue(event.isAsynchronous());
            if (!worker) throw new IllegalStateException("asynchronous event on platform thread");
            assertFalse(Thread.holdsLock(party), "event listeners must not run under party admission");
            return null;
        }).when(events).callEvent(any(com.bencodez.votingplugin.events.VotePartyEvent.class));
        party.check(user, false); drain();
        assertEquals(0, party.getTotalVotes());
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
    }
    @Test void emptyPrimaryCommandsRetainLegacyAndLoadedRandomFallbacks() {
        rewardData.set("VoteParty.GlobalCommands", List.of());
        rewardData.set("VoteParty.Commands", List.of("legacy-command"));
        rewardData.set("VoteParty.GlobalRandomCommand", List.of());
        when(config.getVotePartyGlobalCommands()).thenReturn(new ArrayList<>(List.of("legacy-command")));
        when(config.getVotePartyGlobalRandomCommand()).thenReturn(new ArrayList<>(List.of("retained-random")));
        var server = plugin.getServer(); var console = mock(org.bukkit.command.ConsoleCommandSender.class);
        bukkit.when(Bukkit::getServer).thenReturn(server);
        bukkit.when(Bukkit::getConsoleSender).thenReturn(console);
        party.check(user, false); drain();
        verify(server).dispatchCommand(console, "legacy-command");
        verify(server).dispatchCommand(console, "retained-random");
    }
    @Test void overlappingVotesKeepDistinctImmutableReminderDecisions() {
        party.setTotalVotes(2);
        when(user.getPlayerName()).thenReturn("SyntheticVoter");
        var second = anotherUser("00000000-0000-0000-0000-000000000456");
        when(second.getPlayerName()).thenReturn("SecondSynthetic");
        when(config.getVotePartyVoteReminderAtVotes()).thenReturn(new ArrayList<>(List.of(2, 3)));
        when(config.getVotePartyVoteReminderBroadcast()).thenReturn("needed-%votesrequired% %player%");
        party.vote(user, true, false, true); party.vote(second, true, false, true); drain();
        var broadcaster = MiscUtils.getInstance();
        verify(broadcaster).broadcast("needed-3 SyntheticVoter");
        verify(broadcaster).broadcast("needed-2 SecondSynthetic");
        verify(broadcaster, never()).broadcast("needed-2 SyntheticVoter");
    }

    @Test @SuppressWarnings({"unchecked", "rawtypes"})
    void reminderVanishLookupRunsOnlyOnTheEntityOwner() {
        party.setTotalVotes(2);
        when(user.getPlayerName()).thenReturn("SyntheticVoter");
        when(config.getVotePartyVoteReminderAtVotes()).thenReturn(new ArrayList<>(List.of(3)));
        when(config.getVotePartyVoteReminderBroadcast()).thenReturn("needed-%votesrequired%");
        var player = mock(Player.class); when(player.getUniqueId()).thenReturn(ID);
        bukkit.when(() -> Bukkit.getPlayer(ID)).thenReturn(player);
        var owned = new java.util.concurrent.atomic.AtomicBoolean();
        when(user.isVanished()).thenAnswer(c -> {
            assertTrue(owned.get(), "vanish lookup must use entity ownership, not storage/global owner"); return false;
        });
        var scheduler = plugin.getBukkitScheduler().getFoliaLib().getImpl();
        when(scheduler.runAtEntityWithFallback(eq(player), any(), any(Runnable.class))).thenAnswer(c -> {
            java.util.concurrent.CompletableFuture result = new java.util.concurrent.CompletableFuture();
            java.util.function.Consumer callback = c.getArgument(1);
            platform.add(() -> {
                owned.set(true);
                try { callback.accept(null); } finally { owned.set(false); }
                result.complete(com.bencodez.votingplugin.tests.util.EntityTaskResultTestCompat.success().join());
            });
            return result;
        });
        party.vote(user, true, false, true); drain();
        var broadcaster = MiscUtils.getInstance();
        verify(broadcaster).broadcast("needed-3");
    }
    @Test void belowThresholdAdmissionDoesNotCopyTheHistoricalCohort() {
        party.setTotalVotes(2);
        var original = fileRoot.getConfigurationSection("VotingPlugin");
        var guarded = mock(org.bukkit.configuration.ConfigurationSection.class,
                org.mockito.AdditionalAnswers.delegatesTo(original));
        doAnswer(c -> { throw new AssertionError("below-threshold check copied the historical cohort"); })
                .when(guarded).getStringList("VoteParty.Voted");
        when(server.getData()).thenReturn(guarded);
        party.check(user, false); drain();
        verify(mysql, never()).getRowsQuery();
    }
    @Test void remindersFollowTheirOwnConsecutivePartyBoundary() {
        party.setTotalVotes(2);
        when(config.getVotePartyVoteReminderAtVotes()).thenReturn(new ArrayList<>(List.of(1, 2, 3)));
        when(config.getVotePartyVoteReminderBroadcast()).thenReturn("needed-%votesrequired% %player%");
        when(user.getPlayerName()).thenReturn("FirstSynthetic");
        var second = anotherUser("00000000-0000-0000-0000-000000000456");
        var third = anotherUser("00000000-0000-0000-0000-000000000789");
        var fourth = anotherUser("00000000-0000-0000-0000-000000000abc");
        when(second.getPlayerName()).thenReturn("SecondSynthetic");
        when(third.getPlayerName()).thenReturn("ThirdSynthetic");
        when(fourth.getPlayerName()).thenReturn("FourthSynthetic");
        for (var voter : List.of(user, second, third, fourth)) party.vote(voter, true, false, true);
        drain();
        var broadcaster = MiscUtils.getInstance();
        verify(broadcaster).broadcast("needed-3 FirstSynthetic");
        verify(broadcaster).broadcast("needed-2 SecondSynthetic");
        verify(broadcaster).broadcast("needed-1 ThirdSynthetic");
        verify(broadcaster).broadcast("needed-3 FourthSynthetic");
        assertEquals(0, party.getTotalVotes());
    }

    private void distinctReminderNames() {
        when(user.getPlayerName()).thenReturn("FirstSynthetic");
        when(config.getVotePartyVoteReminderAtVotes()).thenReturn(new ArrayList<>(List.of(2, 3, 5, 6)));
        when(config.getVotePartyVoteReminderBroadcast()).thenReturn("needed-%votesrequired% %player%");
    }
    @Test void manualPreparationDoesNotConsumeThePendingAutomaticReminder() {
        party.setTotalVotes(2); distinctReminderNames();
        party.giveRewards(user, false); party.vote(user, true, false, true); drain();
        var broadcaster = MiscUtils.getInstance();
        verify(broadcaster).broadcast("needed-3 FirstSynthetic");
        assertEquals(0, party.getTotalVotes());
    }
    @Test void laterVoteAfterCommitCannotChangeAnEarlierReminder() {
        party.setTotalVotes(2); distinctReminderNames();
        var second = anotherUser("00000000-0000-0000-0000-000000000456");
        when(second.getPlayerName()).thenReturn("SecondSynthetic");
        party.vote(user, true, false, true);
        worker = true; try { storage.remove().run(); } finally { worker = false; }
        platform.remove().run();
        worker = true; try { while (!storage.isEmpty()) storage.remove().run(); } finally { worker = false; }
        assertEquals(0, party.getTotalVotes());
        party.vote(second, true, false, true);
        worker = true; try { while (!storage.isEmpty()) storage.remove().run(); } finally { worker = false; }
        drain();
        var broadcaster = MiscUtils.getInstance();
        verify(broadcaster).broadcast("needed-3 FirstSynthetic");
        verify(broadcaster).broadcast("needed-2 SecondSynthetic");
        verify(broadcaster, never()).broadcast("needed-2 FirstSynthetic");
    }
    @Test void confirmedThresholdIncreaseIsReflectedInEachWaitingReminder() {
        party.setTotalVotes(2); distinctReminderNames();
        when(config.getVotePartyIncreaseVotesRequired()).thenReturn(3);
        var extra = new AtomicInteger();
        when(server.getVotePartyExtraRequired()).thenAnswer(c -> extra.get());
        doAnswer(c -> { extra.set(c.getArgument(0)); return null; }).when(server).setVotePartyExtraRequired(anyInt());
        var second = anotherUser("00000000-0000-0000-0000-000000000456");
        when(second.getPlayerName()).thenReturn("SecondSynthetic");
        party.vote(user, true, false, true); party.vote(second, true, false, true); drain();
        var broadcaster = MiscUtils.getInstance();
        verify(broadcaster).broadcast("needed-6 FirstSynthetic");
        verify(broadcaster).broadcast("needed-5 SecondSynthetic");
        assertEquals(1, party.getTotalVotes()); assertEquals(6, party.getVotesRequired());
    }

    @Test void resetDisabledReminderIncludesTheCommittedThresholdIncrease() {
        party.setTotalVotes(0);
        when(config.getVotePartyVotesRequired()).thenReturn(1); rewardData.set("VoteParty.VotesRequired", 1);
        when(config.isVotePartyResetCount()).thenReturn(false);
        when(config.getVotePartyIncreaseVotesRequired()).thenReturn(3);
        when(config.getVotePartyVoteReminderAtVotes()).thenReturn(new ArrayList<>(List.of(3)));
        when(config.getVotePartyVoteReminderBroadcast()).thenReturn("needed-%votesrequired%");
        when(user.getPlayerName()).thenReturn("SyntheticVoter");
        var extra = new AtomicInteger();
        when(server.getVotePartyExtraRequired()).thenAnswer(c -> extra.get());
        doAnswer(c -> { extra.set(c.getArgument(0)); return null; }).when(server).setVotePartyExtraRequired(anyInt());
        party.vote(user, true, false, true); drain();
        assertEquals(1, party.getTotalVotes()); assertEquals(4, party.getVotesRequired());
        var broadcaster = MiscUtils.getInstance();
        verify(broadcaster).broadcast("needed-3");
    }
    @Test void declinedAdmissionRetainsRecoveryForEveryPendingManualRequest() {
        when(config.getVotePartyBroadcast()).thenReturn("manual-party");
        startBeforePlatformSnapshot();
        for (int n = 0; n < 3; n++) party.giveRewards(user, false);
        worker = true; try { while (!storage.isEmpty()) storage.remove().run(); } finally { worker = false; }
        rewardData.set("VoteParty.UserVotesRequired", 100);
        drain(); recoveryPulse(); drain();
        rewardData.set("VoteParty.UserVotesRequired", 2);
        recoveryPulse(); drain();
        var broadcaster = MiscUtils.getInstance();
        verify(broadcaster, times(3)).broadcast("manual-party");
        verify(mysql, times(3)).getRowsQuery();
        assertEquals(3, party.getTotalVotes());
    }

    @Test void recoveryWakeupsDoNotAccumulateBehindABlockedStorageWorker() {
        startBeforePlatformSnapshot();
        recoveryPulse(); recoveryPulse(); recoveryPulse();
        assertEquals(1, storage.size(), "only one recovery wakeup may wait behind storage work");
        drain(); assertEquals(0, party.getTotalVotes());
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
    }

    @Test void resetIsOneOrderedOperationAfterAnAlreadyQueuedVote() {
        party.setTotalVotes(0);
        party.vote(user, true, false, true);
        party.reset(true);
        drain();
        assertEquals(0, party.getTotalVotes(), "reset must follow the earlier queued vote in full");
        assertTrue(party.getVotedUsers().isEmpty()); assertEquals(0, personal.get());
        verify(mysql, never()).getRowsQuery();
    }
    @Test void admittedForceSurvivesEquivalentPrecommitConfigurationReplacement() throws Exception {
        party.giveRewards(user, true);
        worker = true; try { storage.remove().run(); } finally { worker = false; }
        var replacement = new YamlConfiguration(); replacement.loadFromString(rewardData.saveToString());
        doReturn(replacement).when(config).getData();
        drain(); recoveryPulse(); drain();
        var options = org.mockito.ArgumentCaptor.forClass(RewardOptions.class);
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), options.capture());
        assertEquals("synthetic-backend", options.getValue().getServer());
        verify(mysql).getRowsQuery();
        assertEquals(3, party.getTotalVotes());
    }

    @Test void forcedQueryFailureBacksOffAndRecoversWithoutAnotherRequest() {
        when(mysql.getRowsQuery()).thenReturn(null);
        party.giveRewards(user, true); drain();
        verify(mysql).getRowsQuery(); assertEquals(3, party.getTotalVotes()); assertEquals(3, personal.get());
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
        when(mysql.getRowsQuery()).thenReturn(new ArrayList<>());
        recoveryPulse(); drain();
        verify(mysql, times(2)).getRowsQuery();
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
    }
    @Test void explicitResetStillCancelsAnUncommittedForcedAttempt() {
        party.giveRewards(user, true);
        worker = true; try { storage.remove().run(); } finally { worker = false; }
        party.reset(true); drain(); recoveryPulse(); drain();
        assertEquals(0, party.getTotalVotes()); assertEquals(0, personal.get());
        verify(mysql, never()).getRowsQuery();
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
    }

    @Test void resetCancelsTheForcedHeadDuringItsRetryGap() {
        when(config.getVotePartyUserVotesRequired()).thenReturn(0);
        when(mysql.getRowsQuery()).thenReturn(null);
        party.giveRewards(user, true); drain();
        party.reset(true); drain();
        party.addTotal(user); party.addVotePlayer(user); drain();
        when(mysql.getRowsQuery()).thenReturn(new ArrayList<>());
        recoveryPulse(); drain();
        assertEquals(1, party.getTotalVotes()); assertEquals(1, personal.get());
        verify(mysql).getRowsQuery();
        verify(rewards, never()).giveReward(any(), any(), anyString(), any());
    }
    @Test void ordinaryVoteCannotRestartFailedForceBeforeItsRecoveryPulse() {
        party.setTotalVotes(0); when(mysql.getRowsQuery()).thenReturn(null);
        party.giveRewards(user, true); drain();
        party.vote(user, true, false, true); drain();
        verify(mysql).getRowsQuery();
        assertEquals(1, party.getTotalVotes());
        when(mysql.getRowsQuery()).thenReturn(new ArrayList<>());
        recoveryPulse(); drain();
        verify(mysql, times(2)).getRowsQuery();
        assertEquals(1, personal.get(), "the waiting vote must survive the older force");
    }
    @Test void forcedRetryKeepsItsReservedCohortAcrossNewVotes() {
        when(config.isVotePartyGiveAllPlayers()).thenReturn(false);
        when(config.getVotePartyUserVotesRequired()).thenReturn(0);
        doThrow(new IllegalStateException("synthetic load failure")).when(users).getVotingPluginUser(ID, true);
        party.giveRewards(user, true); drain();
        var second = anotherUser("00000000-0000-0000-0000-000000000456");
        party.addTotal(second); party.addVotePlayer(second); drain();
        doReturn(user).when(users).getVotingPluginUser(ID, true);
        recoveryPulse(); drain();
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
        verify(rewards, never()).giveReward(eq(second), any(), anyString(), any());
        assertEquals(1, counts.get(second.getUUID()).get()); assertEquals(4, party.getTotalVotes());
    }
    @Test void automaticRetryKeepsVotesReceivedAfterTheFailedAttempt() {
        when(config.isVotePartyGiveAllPlayers()).thenReturn(false);
        when(config.getVotePartyUserVotesRequired()).thenReturn(0);
        doThrow(new IllegalStateException("synthetic load failure")).when(users).getVotingPluginUser(ID, true);
        party.check(user, false); drain();
        var second = anotherUser("00000000-0000-0000-0000-000000000456");
        doReturn(user).when(users).getVotingPluginUser(ID, true);
        party.vote(second, true, false, true); drain();
        verify(rewards).giveReward(eq(user), matchingRewardData(), anyString(), any(RewardOptions.class));
        verify(rewards, never()).giveReward(eq(second), any(), anyString(), any());
        assertEquals(1, counts.get(second.getUUID()).get()); assertEquals(1, party.getTotalVotes());
    }

}
