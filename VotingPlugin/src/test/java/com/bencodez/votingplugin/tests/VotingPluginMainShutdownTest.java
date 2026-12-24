package com.bencodez.votingplugin.tests;

import com.bencodez.votingplugin.*;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.concurrent.ScheduledExecutorService;

import org.junit.jupiter.api.Test;

import com.bencodez.votingplugin.signs.Signs;
import com.bencodez.votingplugin.timequeue.TimeQueueHandler;
import com.bencodez.votingplugin.placeholders.PlaceholderPlayerPresence;
import com.bencodez.votingplugin.webhook.VotingPluginWebhookManager;

class VotingPluginMainShutdownTest {
    @Test
    void lateVoteTimerIsOptionalDuringPartialStartup() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        invokeShutdownVoteTimer(plugin);
        assertNull(field(plugin, "voteTimer"));
    }

    @Test
    void voteTimerCleanupIsRepeatable() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        ScheduledExecutorService timer = java.util.concurrent.Executors.newSingleThreadScheduledExecutor();
        setField(plugin, "voteTimer", timer);
        invokeShutdownVoteTimer(plugin);
        assertDoesNotThrow(() -> invokeShutdownVoteTimer(plugin));
        org.junit.jupiter.api.Assertions.assertSame(timer, field(plugin, "voteTimer"));
        org.junit.jupiter.api.Assertions.assertTrue(timer.isShutdown());
    }

    @Test
    void publicUnloadSkipsLateOptionalResourcesAndIsIdempotent() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        setField(plugin, "plugin", plugin);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);

        assertDoesNotThrow(plugin::onUnLoad);
        assertDoesNotThrow(plugin::onUnLoad);
        assertNull(field(plugin, "signs"));
        assertNull(field(plugin, "timeQueueHandler"));
        verify((java.util.concurrent.ExecutorService) field(plugin, "backendHostedControlLifecycle")).shutdownNow();
        verify((java.util.concurrent.ExecutorService) field(plugin, "backendControlConnectorLifecycle")).shutdownNow();
    }

    @Test
    void stoppedTimerRemainsVisibleUntilOverflowAndProducerHandlersClose() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);
        var timer = java.util.concurrent.Executors.newSingleThreadScheduledExecutor();
        var queue = mock(com.bencodez.votingplugin.listeners.VotifierVoteOverflowQueue.class);
        setField(plugin, "voteTimer", timer);
        setField(plugin, "votifierVoteOverflowQueue", queue);
        var duringClose = new java.util.concurrent.atomic.AtomicReference<ScheduledExecutorService>();
        var rejected = new java.util.concurrent.atomic.AtomicBoolean();
        var ran = new java.util.concurrent.atomic.AtomicBoolean();
        org.mockito.Mockito.doAnswer(call -> {
            duringClose.set(plugin.getVoteTimer());
            rejected.set(!com.bencodez.votingplugin.util.VoteTaskAdmission.trySubmit(plugin.getVoteTimer(),
                    () -> ran.set(true)));
            return null;
        }).when(queue).close();
        try (var handlers = org.mockito.Mockito.mockStatic(org.bukkit.event.HandlerList.class)) {
            plugin.onUnLoad();
            org.junit.jupiter.api.Assertions.assertSame(timer, duringClose.get());
            org.junit.jupiter.api.Assertions.assertTrue(rejected.get());
            org.junit.jupiter.api.Assertions.assertFalse(ran.get());
            handlers.verify(() -> org.bukkit.event.HandlerList.unregisterAll(plugin));
            assertNull(plugin.getVoteTimer());
        } finally { timer.shutdownNow(); }
    }

    @Test
    void integratedUnloadClosesTheCurrentStreakMenuOnce() throws Exception {
        var plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);
        var menu = mock(com.bencodez.votingplugin.streaks.VoteStreaksMenu.class);
        var signs = shutdownSignsMock();
        setField(plugin, "voteStreaksMenu", menu);
        setField(plugin, "signs", signs);
        assertDoesNotThrow(plugin::onUnLoad);
        assertDoesNotThrow(plugin::onUnLoad);
        verify(menu).close();
        verify(signs).storeSignsForShutdown();
    }

    @Test
    void failedStreakMenuCloseDoesNotSkipOtherCleanupAndRetriesOnRepeat() throws Exception {
        var plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);
        var menu = mock(com.bencodez.votingplugin.streaks.VoteStreaksMenu.class);
        var signs = shutdownSignsMock();
        setField(plugin, "voteStreaksMenu", menu);
        setField(plugin, "signs", signs);
        doThrow(new IllegalStateException("synthetic close failure")).doNothing().when(menu).close();
        assertDoesNotThrow(plugin::onUnLoad);
        verify(signs).storeSignsForShutdown();
        assertDoesNotThrow(plugin::onUnLoad);
        verify(menu, org.mockito.Mockito.times(2)).close();
        verify(signs).storeSignsForShutdown();
    }

    @Test
    void failedDiscordCloseDoesNotSkipDisplayRetirementAndRetriesOnlyTheFailedStep() throws Exception {
        var plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);
        var generation = new java.util.concurrent.atomic.AtomicLong();
        setField(plugin, "topVoterDisplayGeneration", generation);
        var discord = mock(com.bencodez.votingplugin.discord.DiscordHandler.class);
        setField(plugin, "discordHandler", discord);
        doThrow(new IllegalStateException("synthetic Discord close failure")).doNothing().when(discord).close();
        var pending = new java.util.concurrent.CompletableFuture<com.bencodez.advancedcore.api.user.presence.PlayerPresence>();
        var filter = new com.bencodez.votingplugin.topvoter.TopVoterDisplayFilter(row -> pending);
        setField(plugin, "topVoterDisplayFilter", filter);
        var rankings = new java.util.LinkedHashMap<com.bencodez.votingplugin.topvoter.TopVoterPlayer, Integer>();
        rankings.put(new com.bencodez.votingplugin.topvoter.TopVoterPlayer(java.util.UUID.randomUUID(), "Example", 1L), 10);
        var display = filter.projectAsync(rankings, true).toCompletableFuture();
        org.junit.jupiter.api.Assertions.assertFalse(display.isDone());
        var signs = shutdownSignsMock();
        setField(plugin, "signs", signs);
        try (var handlers = org.mockito.Mockito.mockStatic(org.bukkit.event.HandlerList.class)) {
            assertDoesNotThrow(plugin::onUnLoad);
            org.junit.jupiter.api.Assertions.assertTrue(display.isDone(), "A failed independent close must not strand pending display evidence");
            org.junit.jupiter.api.Assertions.assertEquals(rankings, display.getNow(null));
            verify(signs).storeSignsForShutdown();
            assertDoesNotThrow(plugin::onUnLoad);
            verify(discord, org.mockito.Mockito.times(2)).close();
            verify(discord).retireLeaderboardPublications();
            verify(signs).storeSignsForShutdown();
            org.junit.jupiter.api.Assertions.assertEquals(1L, generation.get());
            pending.complete(com.bencodez.advancedcore.api.user.presence.PlayerPresence.NEVER_JOINED);
            org.junit.jupiter.api.Assertions.assertEquals(rankings, display.getNow(null));
        }
    }

    @Test
    void publicUnloadCleansInitializedQueueAndSignResources() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        setField(plugin, "plugin", plugin);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);
        Signs signs = shutdownSignsMock();
        TimeQueueHandler timeQueue = mock(TimeQueueHandler.class);
        setField(plugin, "signs", signs);
        setField(plugin, "timeQueueHandler", timeQueue);

        plugin.onUnLoad();

        verify(signs).storeSignsForShutdown();
        verify(timeQueue).saveForShutdown();
        plugin.onUnLoad();
        verify(signs).storeSignsForShutdown();
    }

    @Test
    void failedCleanupDoesNotSkipLaterResources() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        setField(plugin, "plugin", plugin);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);
        Signs signs = shutdownSignsMock();
        TimeQueueHandler timeQueue = mock(TimeQueueHandler.class);
        VotingPluginWebhookManager webhook = mock(VotingPluginWebhookManager.class);
        doThrow(new IllegalStateException("webhook close failed")).when(webhook).shutdown();
        doThrow(new IllegalStateException("queue save failed")).when(timeQueue).saveForShutdown();
        setField(plugin, "webhookManager", webhook);
        setField(plugin, "signs", signs);
        setField(plugin, "timeQueueHandler", timeQueue);

        assertDoesNotThrow(plugin::onUnLoad);

        verify(webhook).shutdown();
        verify(timeQueue).saveForShutdown();
        verify(signs).storeSignsForShutdown();
    }

    @Test
    void repeatedUnloadRetriesFailedBackendAndWebhookWithoutRepeatingSuccessfulResources() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);
        var backend = mock(com.bencodez.votingplugin.backendproxy.BackendProxyHandler.class);
        var webhook = mock(VotingPluginWebhookManager.class);
        var signs = shutdownSignsMock();
        org.mockito.Mockito.doReturn(backend).when(plugin).getBackendProxyHandler();
        org.mockito.Mockito.doThrow(new IllegalStateException("synthetic backend close failure")).doNothing()
                .when(backend).closeForShutdown();
        org.mockito.Mockito.doThrow(new IllegalStateException("synthetic webhook close failure")).doNothing()
                .when(webhook).shutdown();
        setField(plugin, "webhookManager", webhook); setField(plugin, "signs", signs);
        try (var handlers = org.mockito.Mockito.mockStatic(org.bukkit.event.HandlerList.class)) {
            assertDoesNotThrow(plugin::onUnLoad);
            assertDoesNotThrow(plugin::onUnLoad);
            assertDoesNotThrow(plugin::onUnLoad);
            verify(backend, org.mockito.Mockito.times(2)).closeForShutdown();
            verify(webhook, org.mockito.Mockito.times(2)).shutdown();
            verify(signs).storeSignsForShutdown();
            handlers.verify(() -> org.bukkit.event.HandlerList.unregisterAll(plugin));
        }
    }

    @Test
    void failedTimerShutdownRetainsItsReferenceUntilARepeatCanStopIt() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);
        var timer = mock(ScheduledExecutorService.class);
        org.mockito.Mockito.doThrow(new IllegalStateException("synthetic forced stop failure"))
                .doThrow(new IllegalStateException("synthetic repeated forced stop failure"))
                .doAnswer(call -> java.util.List.of())
                .when(timer).shutdownNow();
        setField(plugin, "voteTimer", timer);
        try (var handlers = org.mockito.Mockito.mockStatic(org.bukkit.event.HandlerList.class)) {
            assertDoesNotThrow(plugin::onUnLoad);
            org.junit.jupiter.api.Assertions.assertSame(timer, plugin.getVoteTimer());
            assertDoesNotThrow(plugin::onUnLoad);
            assertDoesNotThrow(plugin::onUnLoad);
            assertNull(plugin.getVoteTimer());
            verify(timer, org.mockito.Mockito.times(2)).shutdown();
            verify(timer, org.mockito.Mockito.times(3)).shutdownNow();
            handlers.verify(() -> org.bukkit.event.HandlerList.unregisterAll(plugin));
        }
    }

    @Test
    void concurrentUnloadDoesNotRepeatAnActiveResourceClose() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);
        var backend = mock(com.bencodez.votingplugin.backendproxy.BackendProxyHandler.class);
        org.mockito.Mockito.doReturn(backend).when(plugin).getBackendProxyHandler();
        var entered = new java.util.concurrent.CountDownLatch(1);
        var release = new java.util.concurrent.CountDownLatch(1);
        var worker = java.util.concurrent.Executors.newSingleThreadExecutor();
        org.mockito.Mockito.doAnswer(call -> {
            entered.countDown();
            org.junit.jupiter.api.Assertions.assertTrue(release.await(10, java.util.concurrent.TimeUnit.SECONDS));
            return null;
        }).when(backend).closeForShutdown();
        try {
            var first = worker.submit(plugin::onUnLoad);
            org.junit.jupiter.api.Assertions.assertTrue(entered.await(5, java.util.concurrent.TimeUnit.SECONDS));
            assertDoesNotThrow(plugin::onUnLoad);
            verify(backend).closeForShutdown();
            release.countDown(); first.get(5, java.util.concurrent.TimeUnit.SECONDS);
            assertDoesNotThrow(plugin::onUnLoad);
            verify(backend).closeForShutdown();
        } finally {
            release.countDown(); worker.shutdownNow();
            org.junit.jupiter.api.Assertions.assertTrue(worker.awaitTermination(5, java.util.concurrent.TimeUnit.SECONDS));
        }
    }

    @Test
    void repeatedUnloadRetriesOnlyFailedTimedVotePersistence() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);
        TimeQueueHandler timeQueue = mock(TimeQueueHandler.class);
        Signs signs = shutdownSignsMock();
        org.mockito.Mockito.doThrow(new IllegalStateException("disk unavailable")).doNothing()
                .when(timeQueue).saveForShutdown();
        setField(plugin, "timeQueueHandler", timeQueue);
        setField(plugin, "signs", signs);
        assertDoesNotThrow(plugin::onUnLoad);
        assertDoesNotThrow(plugin::onUnLoad);
        verify(timeQueue, org.mockito.Mockito.times(2)).saveForShutdown();
        verify(signs).storeSignsForShutdown();
    }

    @Test
    void gracefulTimerShutdownDoesNotForceStop() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        ScheduledExecutorService timer = mock(ScheduledExecutorService.class);
        org.mockito.Mockito.when(timer.awaitTermination(1, java.util.concurrent.TimeUnit.SECONDS)).thenReturn(true);
        setField(plugin, "voteTimer", timer);

        invokeShutdownVoteTimer(plugin);

        verify(timer).shutdown();
        verify(timer, never()).shutdownNow();
    }

    @Test
    void timerTimeoutForcesStop() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        ScheduledExecutorService timer = mock(ScheduledExecutorService.class);
        org.mockito.Mockito.when(timer.awaitTermination(1, java.util.concurrent.TimeUnit.SECONDS)).thenReturn(false);
        setField(plugin, "voteTimer", timer);

        invokeShutdownVoteTimer(plugin);

        verify(timer).shutdownNow();
    }

    @Test
    void interruptedTimerShutdownRestoresInterruptAndForcesStop() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        ScheduledExecutorService timer = mock(ScheduledExecutorService.class);
        doThrow(new InterruptedException()).when(timer).awaitTermination(1, java.util.concurrent.TimeUnit.SECONDS);
        setField(plugin, "voteTimer", timer);

        invokeShutdownVoteTimer(plugin);

        try {
            org.junit.jupiter.api.Assertions.assertTrue(Thread.currentThread().isInterrupted());
        } finally {
            Thread.interrupted();
        }
        verify(timer).shutdownNow();
    }

    @Test
    void failedForcedTimerStopStillClosesInitializedQueuesAndListenersOnce() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        setField(plugin, "plugin", plugin);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);
        ScheduledExecutorService timer = mock(ScheduledExecutorService.class);
        doThrow(new IllegalStateException("controlled forced-stop failure")).when(timer).shutdownNow();
        setField(plugin, "voteTimer", timer);
        var queue = mock(com.bencodez.votingplugin.listeners.VotifierVoteOverflowQueue.class);
        var cooldown = mock(com.bencodez.votingplugin.cooldown.CoolDownCheck.class);
        var reminders = mock(com.bencodez.votingplugin.votereminding.VoteRemindersManager.class);
        setField(plugin, "votifierVoteOverflowQueue", queue);
        setField(plugin, "coolDownCheck", cooldown);
        setField(plugin, "voteRemindersManager", reminders);
        try (var handlers = org.mockito.Mockito.mockStatic(org.bukkit.event.HandlerList.class)) {
            assertDoesNotThrow(plugin::onUnLoad);
            assertDoesNotThrow(plugin::onUnLoad);
            verify(queue).close();
            verify(cooldown).shutdown();
            verify(reminders).shutdown();
            handlers.verify(() -> org.bukkit.event.HandlerList.unregisterAll(plugin));
        }
        org.junit.jupiter.api.Assertions.assertSame(timer, field(plugin, "voteTimer"));
        verify(timer, org.mockito.Mockito.times(4)).shutdownNow();
        assertNull(field(plugin, "votifierVoteOverflowQueue"));
    }

    @Test
    void rejectedMysqlStartupRetainsItsCauseAndFullDisableCleansEarlyResources() throws Exception {
        assertRejectedStartup(RejectingDriver.class, 1045, "28000", "controlled authentication rejection");
    }

    @Test
    void mysql1040TooManyConnectionsRetainsItsCauseAndAllowsRepeatedDisable() throws Exception {
        assertRejectedStartup(TooManyConnectionsDriver.class, 1040, "08004", "Too many connections");
    }

    private void assertRejectedStartup(Class<? extends java.sql.Driver> driver, int code, String state,
            String message) throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        var options = mock(com.bencodez.advancedcore.AdvancedCoreConfigOptions.class,
                org.mockito.Mockito.RETURNS_DEEP_STUBS);
        org.mockito.Mockito.doReturn(options).when(plugin).getOptions();
        org.mockito.Mockito.doReturn(java.util.logging.Logger.getLogger("startup-fixture")).when(plugin).getLogger();
        org.mockito.Mockito.when(options.getDebug().isDebug()).thenReturn(true);
        setField(plugin, "plugin", plugin);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);
        var logger = mock(java.util.logging.Logger.class);
        org.mockito.Mockito.doReturn(logger).when(plugin).getLogger();
        ScheduledExecutorService coreTimer = java.util.concurrent.Executors.newSingleThreadScheduledExecutor();
        setField(plugin, "timer", coreTimer);
        setField(plugin, "loadUserData", true);
        var configuration = new org.bukkit.configuration.file.YamlConfiguration();
        configuration.set("Host", "127.0.0.1"); configuration.set("Port", 3306);
        configuration.set("Username", "fixture"); configuration.set("Password", "fixture");
        configuration.set("Database", "fixture"); configuration.set("MaxConnections", 1);
        configuration.set("ConnectionTimeout", 1000); configuration.set("MinimumIdle", 0);
        configuration.set("Driver", driver.getName());
        configuration.set("Debug", true);
        try {
            IllegalStateException failure = org.junit.jupiter.api.Assertions.assertThrows(IllegalStateException.class,
                    () -> new com.bencodez.advancedcore.api.user.userstorage.mysql.MySQL(plugin, "Users", configuration));
            Throwable original = failure;
            while (original.getCause() != null) original = original.getCause();
            java.sql.SQLException sql = org.junit.jupiter.api.Assertions.assertInstanceOf(java.sql.SQLException.class, original);
            org.junit.jupiter.api.Assertions.assertEquals(code, sql.getErrorCode());
            org.junit.jupiter.api.Assertions.assertEquals(state, sql.getSQLState());
            org.junit.jupiter.api.Assertions.assertEquals(message, sql.getMessage());
            assertNull(plugin.getMysql(), "rejected constructor must not publish storage");
            assertDoesNotThrow(plugin::onDisable);
            org.junit.jupiter.api.Assertions.assertTrue(coreTimer.isTerminated());
            assertNull(field(plugin, "voteTimer"));
            assertNull(field(plugin, "signs"));
            assertDoesNotThrow(plugin::onDisable);
            org.junit.jupiter.api.Assertions.assertSame(original, rootCause(failure));
            verify(logger, never()).warning(org.mockito.ArgumentMatchers.anyString());
            verify(logger, never()).log(org.mockito.ArgumentMatchers.eq(java.util.logging.Level.WARNING),
                    org.mockito.ArgumentMatchers.anyString(), org.mockito.ArgumentMatchers.any(Throwable.class));
        } finally { coreTimer.shutdownNow(); }
    }

    @Test
    void signPersistenceDoesNotReblockUnloadAfterATimedVoteCheckpointTimesOut(
            @org.junit.jupiter.api.io.TempDir java.nio.file.Path directory) throws Exception {
        var entered = new java.util.concurrent.CountDownLatch(1);
        var release = new java.util.concurrent.CountDownLatch(1);
        var firstMove = new java.util.concurrent.atomic.AtomicBoolean(true);
        var caller = java.util.concurrent.Executors.newSingleThreadExecutor();
        var producers = new java.util.concurrent.ScheduledThreadPoolExecutor(1);
        producers.setExecuteExistingDelayedTasksAfterShutdownPolicy(false);
        try (var schedulers = org.mockito.Mockito.mockConstruction(
                com.bencodez.simpleapi.scheduler.BukkitScheduler.class)) {
            var plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
            setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
            setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
            initializeEarlyLifecycle(plugin);
            org.mockito.Mockito.doReturn(directory.toFile()).when(plugin).getDataFolder();
            var fence = com.bencodez.votingplugin.util.ServerDataPublicationFence.beginGeneration(
                    directory.resolve("ServerData.yml"));
            setField(plugin, "serverDataPublicationFence", fence);
            var backing = new com.bencodez.advancedcore.data.ServerData(plugin) {
                @Override protected void moveAtomically(java.nio.file.Path source, java.nio.file.Path target)
                        throws java.io.IOException {
                    if (firstMove.compareAndSet(true, false)) {
                        entered.countDown();
                        try {
                            if (!release.await(10, java.util.concurrent.TimeUnit.SECONDS))
                                throw new java.io.IOException("Synthetic stalled writer was not released");
                        } catch (InterruptedException failure) {
                            Thread.currentThread().interrupt();
                            throw new java.io.IOException(failure);
                        }
                    }
                    super.moveAtomically(source, target);
                }
            };
            backing.setData(new org.bukkit.configuration.file.YamlConfiguration());
            var facade = new com.bencodez.votingplugin.data.GenerationFencedServerDataFile(plugin, backing, fence);
            org.mockito.Mockito.doReturn(facade).when(plugin).getServerDataFile();
            var data = new com.bencodez.votingplugin.data.ServerData(plugin);
            org.mockito.Mockito.doReturn(data).when(plugin).getServerData();
            org.mockito.Mockito.doReturn(producers).when(plugin).getVoteTimer();
            var queue = new TimeQueueHandler(plugin);
            queue.addVote("SyntheticVoter", "SyntheticSite");
            producers.shutdown();
            org.junit.jupiter.api.Assertions.assertTrue(producers.awaitTermination(2,
                    java.util.concurrent.TimeUnit.SECONDS));
            setField(plugin, "timeQueueHandler", queue);
            var signs = new Signs(plugin);
            var sign = mock(com.bencodez.votingplugin.signs.SignHandler.class, CALLS_REAL_METHODS);
            for (var entry : java.util.Map.<String, Object>of("plugin", plugin, "sign", "0",
                    "data", "SyntheticSign", "position", 1).entrySet()) {
                var f = com.bencodez.votingplugin.signs.SignHandler.class.getDeclaredField(entry.getKey());
                f.setAccessible(true);
                f.set(sign, entry.getValue());
            }
            var world = mock(org.bukkit.World.class);
            org.mockito.Mockito.when(world.getName()).thenReturn("SyntheticWorld");
            sign.setLocation(new org.bukkit.Location(world, -1.5, 64, 2.5));
            signs.getSigns().add(sign);
            setField(plugin, "signs", signs);
            try {
                var unload = caller.submit(() -> {
                    try (var handlers = org.mockito.Mockito.mockStatic(org.bukkit.event.HandlerList.class)) {
                        plugin.onUnLoad();
                        handlers.verify(() -> org.bukkit.event.HandlerList.unregisterAll(plugin));
                    }
                });
                org.junit.jupiter.api.Assertions.assertTrue(entered.await(5,
                        java.util.concurrent.TimeUnit.SECONDS), "Actual SDK file writer did not reach disk boundary");
                org.junit.jupiter.api.Assertions.assertDoesNotThrow(
                        () -> unload.get(3, java.util.concurrent.TimeUnit.SECONDS),
                        "Sign persistence must not reacquire the stalled YAML monitor on the unload caller");
                org.junit.jupiter.api.Assertions.assertEquals(1, release.getCount(),
                        "Unload must complete before the stalled writer is released");
            } finally {
                release.countDown();
                var pendingSigns = (java.util.concurrent.CompletionStage<?>) field(plugin, "signShutdownPublication");
                if (pendingSigns != null) pendingSigns.toCompletableFuture().get(5, java.util.concurrent.TimeUnit.SECONDS);
                queue.saveForShutdown();
                var disk = org.bukkit.configuration.file.YamlConfiguration.loadConfiguration(
                        directory.resolve("ServerData.yml").toFile());
                org.junit.jupiter.api.Assertions.assertEquals("SyntheticSign", disk.getString("VotingPlugin.Signs.0.Data"));
                org.junit.jupiter.api.Assertions.assertEquals(1, data.getTimedVoteCacheKeys().size(),
                        "Final sign publication must preserve the timed-vote checkpoint");
                caller.shutdown();
                org.junit.jupiter.api.Assertions.assertTrue(caller.awaitTermination(5,
                        java.util.concurrent.TimeUnit.SECONDS));
                fence.retire();
            }
        } finally {
            release.countDown();
            caller.shutdownNow();
            producers.shutdownNow();
        }
    }

    @Test
    void repeatedUnloadRetriesAFailedSignPublicationWithoutRepeatingListenerCleanup() throws Exception {
        var plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        setField(plugin, "unloadInProgress", new java.util.concurrent.atomic.AtomicBoolean());
        setField(plugin, "placeholderPlayerPresence", new PlaceholderPlayerPresence());
        initializeEarlyLifecycle(plugin);
        var signs = mock(Signs.class);
        var pending = new java.util.concurrent.CompletableFuture<Void>();
        org.mockito.Mockito.when(signs.storeSignsForShutdown()).thenReturn(
                java.util.concurrent.CompletableFuture.failedFuture(new IllegalStateException("Synthetic I/O")),
                pending.minimalCompletionStage());
        setField(plugin, "signs", signs);
        try (var handlers = org.mockito.Mockito.mockStatic(org.bukkit.event.HandlerList.class)) {
            plugin.onUnLoad();
            plugin.onUnLoad();
            plugin.onUnLoad();
            verify(signs, org.mockito.Mockito.times(2)).storeSignsForShutdown();
            verify(signs, never()).storeSigns();
            handlers.verify(() -> org.bukkit.event.HandlerList.unregisterAll(plugin));
            pending.complete(null);
            plugin.onUnLoad();
            verify(signs, org.mockito.Mockito.times(2)).storeSignsForShutdown();
        }
    }

    private static Signs shutdownSignsMock() {
        var signs = mock(Signs.class);
        org.mockito.Mockito.when(signs.storeSignsForShutdown())
                .thenReturn(java.util.concurrent.CompletableFuture.completedFuture(null));
        return signs;
    }

    private static Throwable rootCause(Throwable failure) {
        while (failure.getCause() != null) failure = failure.getCause();
        return failure;
    }

    public static final class TooManyConnectionsDriver extends RejectingDriver {
        @Override
        public java.sql.Connection connect(String url, java.util.Properties properties) throws java.sql.SQLException {
            throw new java.sql.SQLNonTransientConnectionException("Too many connections", "08004", 1040);
        }
    }

    public static class RejectingDriver implements java.sql.Driver {
        public java.sql.Connection connect(String url, java.util.Properties properties) throws java.sql.SQLException {
            throw new java.sql.SQLException("controlled authentication rejection", "28000", 1045);
        }
        public boolean acceptsURL(String url) { return url != null && url.startsWith("jdbc:"); }
        public java.sql.DriverPropertyInfo[] getPropertyInfo(String url, java.util.Properties properties) {
            return new java.sql.DriverPropertyInfo[0];
        }
        public int getMajorVersion() { return 1; }
        public int getMinorVersion() { return 0; }
        public boolean jdbcCompliant() { return false; }
        public java.util.logging.Logger getParentLogger() { return java.util.logging.Logger.getGlobal(); }
    }

    private static void initializeEarlyLifecycle(VotingPluginMain plugin) throws Exception {
        // The real plugin initializes this display retirement counter before startup.
        setField(plugin, "topVoterDisplayGeneration", new java.util.concurrent.atomic.AtomicLong());
        // Mockito bypasses the SDK constructor that creates this lock.
        setField(plugin, "lifecycleLock", new Object());
        var hosted = mock(java.util.concurrent.ExecutorService.class);
        var connector = mock(ScheduledExecutorService.class);
        org.mockito.Mockito.when(hosted.awaitTermination(10, java.util.concurrent.TimeUnit.SECONDS)).thenReturn(true);
        org.mockito.Mockito.when(connector.awaitTermination(10, java.util.concurrent.TimeUnit.SECONDS)).thenReturn(true);
        setField(plugin, "pendingNativeUserStorageCloseLock", new Object());
        setField(plugin, "pendingNativeUserStorageCloses", new java.util.ArrayList<>());
        setField(plugin, "backendHostedControlLifecycle", hosted);
        setField(plugin, "backendControlConnectorLifecycle", connector);
        setField(plugin, "backendHostedControlManagers", java.util.concurrent.ConcurrentHashMap.newKeySet());
        org.mockito.Mockito.doReturn(java.util.logging.Logger.getLogger("shutdown-fixture")).when(plugin).getLogger();
    }

    private static void invokeShutdownVoteTimer(VotingPluginMain plugin) throws Exception {
        Method method = VotingPluginMain.class.getDeclaredMethod("shutdownVoteTimer");
        method.setAccessible(true);
        method.invoke(plugin);
    }

    private static Object field(VotingPluginMain plugin, String name) throws Exception {
        Field field = VotingPluginMain.class.getDeclaredField(name);
        field.setAccessible(true);
        return field.get(plugin);
    }

    private static void setField(VotingPluginMain plugin, String name, Object value) throws Exception {
        Field field = findField(name);
        field.setAccessible(true);
        field.set(plugin, value);
    }

    private static Field findField(String name) throws Exception {
        Class<?> type = VotingPluginMain.class;
        while (type != null) {
            try { return type.getDeclaredField(name); }
            catch (NoSuchFieldException ignored) { type = type.getSuperclass(); }
        }
        throw new NoSuchFieldException(name);
    }
}
