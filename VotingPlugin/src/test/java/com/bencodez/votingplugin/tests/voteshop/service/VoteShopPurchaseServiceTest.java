package com.bencodez.votingplugin.tests.voteshop.service;

import com.bencodez.votingplugin.tests.support.ReflectiveAccess;

import com.bencodez.votingplugin.tests.voteshop.service.SharedMysqlCompensationStoreAccess;
import com.bencodez.votingplugin.tests.voteshop.service.SharedMysqlPurchaseJournalAccess;
import com.bencodez.votingplugin.voteshop.service.VoteShopPurchaseResult;
import com.bencodez.votingplugin.voteshop.service.VoteShopPurchaseService;

import com.bencodez.votingplugin.tests.util.EntityTaskResultTestCompat;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.times;

import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.nio.file.Path;
import java.time.LocalDateTime;
import java.time.ZoneId;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.HashMap;
import java.util.Locale;
import java.util.TimeZone;
import java.util.UUID;

import org.bukkit.configuration.file.FileConfiguration;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;

import com.bencodez.advancedcore.api.user.UserStorage;
import com.bencodez.advancedcore.api.user.UserData;
import com.bencodez.advancedcore.api.user.UserDataFetchMode;
import com.bencodez.advancedcore.api.user.usercache.UserDataCache;
import com.bencodez.simpleapi.sql.data.DataValue;
import com.bencodez.advancedcore.api.user.userstorage.mysql.MySQL;
import com.bencodez.advancedcore.api.rewards.RewardHandler;
import com.bencodez.advancedcore.api.rewards.RewardOptions;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.user.SharedMysqlCacheReconciler;
import com.bencodez.votingplugin.voteshop.shop.VoteShopDefinition;
import com.bencodez.votingplugin.user.VotingPluginUser;
import com.bencodez.votingplugin.voteshop.shop.VoteShopItem;

class VoteShopPurchaseServiceTest {
	private static void stubSnapshotInvalidation(UserDataCache cache,
			HashMap<String, com.bencodez.simpleapi.sql.data.DataValue> values) {
		org.mockito.Mockito.doAnswer(call -> {
			for (String key : (String[]) call.getRawArguments()[0]) values.remove(key);
			return null;
		}).when(cache).invalidateStorageSnapshot(org.mockito.ArgumentMatchers.any(String[].class));
	}

	@Test
	void purchaseRecoveryEligibilityIgnoresCurrentPerServerPointsSetting() {
		VotingPluginMain plugin = mock(VotingPluginMain.class, org.mockito.Mockito.RETURNS_DEEP_STUBS);
		when(plugin.getStorageType()).thenReturn(UserStorage.MYSQL);
		when(plugin.getBungeeSettings().isPerServerPoints()).thenReturn(true);

		assertTrue(VoteShopPurchaseServiceAccess.canRecoverSharedMysqlPurchases(plugin));
	}

	@Test
	void missingOrInvalidNetworkTimeZoneUsesUtc() {
		assertEquals(ZoneId.of("UTC"), VoteShopPurchaseServiceAccess.networkTimeZone(null));
		assertEquals(ZoneId.of("UTC"), VoteShopPurchaseServiceAccess.networkTimeZone("  "));
		assertEquals(ZoneId.of("UTC"), VoteShopPurchaseServiceAccess.networkTimeZone("not/a-zone"));
		assertEquals(ZoneId.of("America/Regina"),
				VoteShopPurchaseServiceAccess.networkTimeZone("America/Regina"));
	}

	@Test
	void utcLimitGenerationDoesNotDependOnJvmDefaultTimeZone() {
		TimeZone previous = TimeZone.getDefault();
		LocalDateTime current = LocalDateTime.of(2026, 9, 8, 23, 30);
		long now = current.atZone(ZoneId.of("UTC")).toInstant().toEpochMilli();
		try {
			TimeZone.setDefault(TimeZone.getTimeZone("Pacific/Honolulu"));
			LocalDateTime honoluluCurrent = VoteShopPurchaseServiceAccess.networkCurrentTime(
					now, VoteShopPurchaseServiceAccess.networkTimeZone(""), 0);
			VoteShopPurchaseServiceAccess.LimitGeneration honolulu = VoteShopPurchaseServiceAccess.limitGeneration(honoluluCurrent, now, true, true, true, 0);
			TimeZone.setDefault(TimeZone.getTimeZone("Pacific/Kiritimati"));
			LocalDateTime kiritimatiCurrent = VoteShopPurchaseServiceAccess.networkCurrentTime(
					now, VoteShopPurchaseServiceAccess.networkTimeZone("invalid"), 0);
			VoteShopPurchaseServiceAccess.LimitGeneration kiritimati = VoteShopPurchaseServiceAccess.limitGeneration(kiritimatiCurrent, now, true, true, true, 0);
			assertEquals(current, honoluluCurrent);
			assertEquals(current, kiritimatiCurrent);
			assertEquals(honolulu, kiritimati);
		} finally {
			TimeZone.setDefault(previous);
		}
	}

	@Test
	void unconfirmedRewardClaimIsCompensatedBeforeTheRewardCanStart() {
		assertTrue(VoteShopPurchaseServiceAccess.requiresCompensation(
				SharedMysqlPurchaseJournalAccess.ClaimOutcome.INDETERMINATE));
		assertTrue(VoteShopPurchaseServiceAccess.requiresCompensation(
				SharedMysqlPurchaseJournalAccess.ClaimOutcome.NOT_CLAIMED));
		assertFalse(VoteShopPurchaseServiceAccess.requiresCompensation(
				SharedMysqlPurchaseJournalAccess.ClaimOutcome.CLAIMED));
	}

	@Test
	void retainsSynchronousPurchaseDescriptorsForBinaryCompatibility() throws Exception {
		assertEquals(VoteShopPurchaseResult.class, VoteShopPurchaseService.class
				.getMethod("purchase", org.bukkit.entity.Player.class, VotingPluginUser.class, VoteShopItem.class)
				.getReturnType());
		assertEquals(VoteShopPurchaseResult.class, com.bencodez.votingplugin.voteshop.VoteShopManager.class
				.getMethod("purchase", org.bukkit.entity.Player.class, VotingPluginUser.class, VoteShopItem.class)
				.getReturnType());
	}

	@Test
	void limitGenerationUsesTheEarliestConfiguredResetBoundary() {
		LocalDateTime current = LocalDateTime.of(2026, 9, 8, 12, 0);
		long now = current.atZone(ZoneId.of("UTC")).toInstant().toEpochMilli();
		VoteShopPurchaseServiceAccess.LimitGeneration generation = VoteShopPurchaseServiceAccess.limitGeneration(current, now, true, true, true, 0);

		assertTrue(generation.value().contains("D:2026-09-08"));
		assertTrue(generation.value().contains("W:"));
		assertTrue(generation.value().contains("M:2026-9"));
		assertEquals(now + 43_200_000L, generation.expiresAt());
	}

	@Test
	void weeklyGenerationChangesAtEveryConfiguredWeekBoundary() {
		LocalDateTime current = LocalDateTime.of(2026, 9, 8, 12, 0);
		String currentGeneration = VoteShopPurchaseServiceAccess.weeklyGenerationId(current, 0);
		LocalDateTime nextBoundary = current.toLocalDate().plusDays(1).atStartOfDay();
		while (VoteShopPurchaseServiceAccess.weeklyGenerationId(nextBoundary, 0).equals(currentGeneration)) {
			nextBoundary = nextBoundary.plusDays(1);
		}

		assertEquals(VoteShopPurchaseServiceAccess.weeklyGenerationId(current, 0),
				VoteShopPurchaseServiceAccess.weeklyGenerationId(nextBoundary.minusNanos(1), 0));
		assertNotEquals(VoteShopPurchaseServiceAccess.weeklyGenerationId(current, 0),
				VoteShopPurchaseServiceAccess.weeklyGenerationId(nextBoundary, 0));
	}

	@Test
	void weeklyGenerationAndBoundaryIgnoreJvmDefaultLocale() {
		Locale previous = Locale.getDefault();
		LocalDateTime current = LocalDateTime.of(2027, 1, 3, 12, 0);
		long now = current.atZone(ZoneId.of("UTC")).toInstant().toEpochMilli();
		try {
			Locale.setDefault(Locale.US);
			String usGeneration = VoteShopPurchaseServiceAccess.weeklyGenerationId(current, 0);
			VoteShopPurchaseServiceAccess.LimitGeneration usLimit = VoteShopPurchaseServiceAccess.limitGeneration(current, now, false, true, false, 0);
			Locale.setDefault(Locale.GERMANY);
			String germanGeneration = VoteShopPurchaseServiceAccess.weeklyGenerationId(current, 0);
			VoteShopPurchaseServiceAccess.LimitGeneration germanLimit = VoteShopPurchaseServiceAccess.limitGeneration(current, now, false, true, false, 0);

			assertEquals(usGeneration, germanGeneration);
			assertEquals(usLimit, germanLimit);
		} finally {
			Locale.setDefault(previous);
		}
	}

	@Test
	void sharedMysqlResetUsesTheJournalEpochTransaction() throws Exception {
		MySQL table = mock(MySQL.class);
		com.bencodez.simpleapi.sql.mysql.MySQL sql = mock(com.bencodez.simpleapi.sql.mysql.MySQL.class,
				org.mockito.Mockito.RETURNS_DEEP_STUBS);
		Connection schemaConnection = mock(Connection.class);
		Connection resetConnection = mock(Connection.class);
		PreparedStatement schema = mock(PreparedStatement.class);
		PreparedStatement generation = mock(PreparedStatement.class);
		PreparedStatement generationExpiry = mock(PreparedStatement.class);
		PreparedStatement epochColumn = mock(PreparedStatement.class);
		PreparedStatement epochTable = mock(PreparedStatement.class);
		PreparedStatement epochGeneration = mock(PreparedStatement.class);
		PreparedStatement index = mock(PreparedStatement.class);
		PreparedStatement markerInsert = mock(PreparedStatement.class);
		PreparedStatement markerSelect = mock(PreparedStatement.class);
		PreparedStatement wipe = mock(PreparedStatement.class);
		PreparedStatement advance = mock(PreparedStatement.class);
		ResultSet epoch = mock(ResultSet.class);
		UserDataCache initialCache = mock(UserDataCache.class);
		UserDataCache recreatedCache = mock(UserDataCache.class);
		VotingPluginUser refreshedUser = mock(VotingPluginUser.class);
		UUID cachedUuid = UUID.fromString("00000000-0000-0000-0000-000000000001");
		HashMap<String, DataValue> initialValues = new HashMap<>();
		initialValues.put("VoteShopLimitdaily", mock(DataValue.class));
		HashMap<String, DataValue> recreatedValues = new HashMap<>();
		recreatedValues.put("VoteShopLimitdaily", mock(DataValue.class));
		recreatedValues.put("DailyTotal", mock(DataValue.class));
		var liveCaches = new java.util.concurrent.ConcurrentHashMap<UUID, UserDataCache>();
		liveCaches.put(cachedUuid, initialCache);
		when(table.getTableName()).thenReturn("VotingPlugin_Users");
		when(table.qi(anyString())).thenAnswer(invocation -> "`" + invocation.getArgument(0) + "`");
		when(table.getMysql()).thenReturn(sql);
		when(sql.getConnectionManager().getConnection()).thenReturn(schemaConnection, resetConnection);
		when(schemaConnection.prepareStatement(anyString())).thenReturn(schema, generation, generationExpiry,
				epochColumn, epochTable, epochGeneration, index);
		when(resetConnection.prepareStatement(anyString())).thenReturn(markerInsert, markerSelect, wipe, advance);
		when(epoch.next()).thenReturn(true);
		when(epoch.getLong(1)).thenReturn(11L);
		when(markerSelect.executeQuery()).thenReturn(epoch);
		when(advance.executeUpdate()).thenReturn(1);
		when(initialCache.getCache()).thenReturn(initialValues);
		stubSnapshotInvalidation(initialCache, initialValues);
		when(recreatedCache.getCache()).thenReturn(recreatedValues);
		stubSnapshotInvalidation(recreatedCache, recreatedValues);
		doAnswer(invocation -> {
			liveCaches.put(cachedUuid, recreatedCache);
			return 1;
		}).when(wipe).executeUpdate();
		VotingPluginMain plugin = sharedMysqlPlugin(table);
		when(plugin.getUserManager().getDataManager().getUserDataCache()).thenReturn(liveCaches);
		when(plugin.getVotingPluginUserManager().getVotingPluginUser(cachedUuid, false)).thenReturn(refreshedUser);
		ArgumentCaptor<Runnable> refill = ArgumentCaptor.forClass(Runnable.class);

		VoteShopPurchaseService.resetSharedMysqlLimit(plugin, "VoteShopLimitdaily");

		verify(table).checkColumn("VoteShopLimitdaily", com.bencodez.simpleapi.sql.DataType.INTEGER);
		verify(resetConnection).commit();
		ArgumentCaptor<String> sqlText = ArgumentCaptor.forClass(String.class);
		verify(resetConnection, times(4)).prepareStatement(sqlText.capture());
		assertTrue(sqlText.getAllValues().get(2).contains("`VoteShopLimitdaily` = 0"));
		verify(initialCache, never()).dump();
		assertFalse(initialValues.containsKey("VoteShopLimitdaily"));
		assertFalse(recreatedValues.containsKey("VoteShopLimitdaily"));
		assertTrue(recreatedValues.containsKey("DailyTotal"));
		verify(plugin.getBukkitScheduler()).runTaskAsynchronously(eq(plugin), refill.capture());
		refill.getValue().run();
		verify(refreshedUser).cache();
	}

	@Test
	void perServerMysqlResetWipesAndAdvancesLegacySharedPurchaseEpochInOneTransaction() throws Exception {
		MySQL table = mock(MySQL.class);
		com.bencodez.simpleapi.sql.mysql.MySQL sql = mock(com.bencodez.simpleapi.sql.mysql.MySQL.class,
				org.mockito.Mockito.RETURNS_DEEP_STUBS);
		Connection schemaConnection = mock(Connection.class);
		Connection resetConnection = mock(Connection.class);
		PreparedStatement schema = mock(PreparedStatement.class);
		PreparedStatement generation = mock(PreparedStatement.class);
		PreparedStatement generationExpiry = mock(PreparedStatement.class);
		PreparedStatement epochColumn = mock(PreparedStatement.class);
		PreparedStatement epochTable = mock(PreparedStatement.class);
		PreparedStatement epochGeneration = mock(PreparedStatement.class);
		PreparedStatement index = mock(PreparedStatement.class);
		PreparedStatement markerInsert = mock(PreparedStatement.class);
		PreparedStatement markerSelect = mock(PreparedStatement.class);
		PreparedStatement wipe = mock(PreparedStatement.class);
		PreparedStatement advance = mock(PreparedStatement.class);
		ResultSet epoch = mock(ResultSet.class);
		when(table.getTableName()).thenReturn("PerServerUsers");
		when(table.qi(anyString())).thenAnswer(invocation -> "`" + invocation.getArgument(0) + "`");
		when(table.getMysql()).thenReturn(sql);
		when(sql.getConnectionManager().getConnection()).thenReturn(schemaConnection, resetConnection);
		when(schemaConnection.prepareStatement(anyString())).thenReturn(schema, generation, generationExpiry,
				epochColumn, epochTable, epochGeneration, index);
		when(resetConnection.prepareStatement(anyString())).thenReturn(markerInsert, markerSelect, wipe, advance);
		when(epoch.next()).thenReturn(true);
		when(epoch.getLong(1)).thenReturn(4L);
		when(markerSelect.executeQuery()).thenReturn(epoch);
		when(advance.executeUpdate()).thenReturn(1);
		VotingPluginMain plugin = sharedMysqlPlugin(table);
		when(plugin.getBungeeSettings().isPerServerPoints()).thenReturn(true);
		when(plugin.getUserManager().getDataManager().getUserDataCache())
				.thenReturn(new java.util.concurrent.ConcurrentHashMap<>());

		assertTrue(VoteShopPurchaseService.resetMysqlLimitWithPurchaseFence(
				plugin, "VoteShopLimitdaily", "D:2026-09-13"));

		verify(table).checkColumn("VoteShopLimitdaily", com.bencodez.simpleapi.sql.DataType.INTEGER);
		verify(resetConnection).commit();
		ArgumentCaptor<String> sqlText = ArgumentCaptor.forClass(String.class);
		verify(resetConnection, times(4)).prepareStatement(sqlText.capture());
		assertTrue(sqlText.getAllValues().stream().anyMatch(statement -> statement.contains("`VoteShopLimitdaily` = 0")));
		verify(wipe).executeUpdate();
		verify(advance).setLong(1, 5L);
		verify(advance).setString(2, "D:2026-09-13");
		InOrder serializedReset = inOrder(markerSelect, wipe, advance, resetConnection);
		serializedReset.verify(markerSelect).executeQuery();
		serializedReset.verify(wipe).executeUpdate();
		serializedReset.verify(advance).executeUpdate();
		serializedReset.verify(resetConnection).commit();
	}

	@Test
	void sharedMysqlResetWaitsForAnInFlightCacheDump() throws Exception {
		CountDownLatch dumpEntered = new CountDownLatch(1);
		CountDownLatch releaseDump = new CountDownLatch(1);
		CountDownLatch resetAttempted = new CountDownLatch(1);
		CountDownLatch resetEntered = new CountDownLatch(1);
		ExecutorService workers = Executors.newFixedThreadPool(2);
		try {
			Future<?> dump = workers.submit(() -> VoteShopPurchaseServiceAccess.withSharedMysqlCacheDumpFence(() -> {
				dumpEntered.countDown();
				try {
					assertTrue(releaseDump.await(2, TimeUnit.SECONDS));
				} catch (InterruptedException interrupted) {
					Thread.currentThread().interrupt();
					throw new AssertionError(interrupted);
				}
			}));
			assertTrue(dumpEntered.await(1, TimeUnit.SECONDS));

			Future<?> reset = workers.submit(() -> {
				resetAttempted.countDown();
				VoteShopPurchaseServiceAccess.withSharedMysqlCacheResetFence(resetEntered::countDown);
			});
			assertTrue(resetAttempted.await(1, TimeUnit.SECONDS));
			assertFalse(resetEntered.await(100, TimeUnit.MILLISECONDS),
					"a reset must not commit while an older cache dump can still write");

			releaseDump.countDown();
			dump.get(1, TimeUnit.SECONDS);
			reset.get(1, TimeUnit.SECONDS);
			assertEquals(0, resetEntered.getCount());
		} finally {
			releaseDump.countDown();
			workers.shutdownNow();
		}
	}

	@Test
	void localPurchaseRefreshesCacheBeforeCheckingPointsWhenConfigured() {
		VotingPluginMain plugin = mock(VotingPluginMain.class, org.mockito.Mockito.RETURNS_DEEP_STUBS);
		when(plugin.getStorageType()).thenReturn(UserStorage.SQLITE);
		when(plugin.getConfigFile().isExtraVoteShopCheck()).thenReturn(true);
		VoteShopDefinition definition = mock(VoteShopDefinition.class);
		when(definition.isEnabled()).thenReturn(true);
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getPermission()).thenReturn("");
		when(item.getCost()).thenReturn(10);
		VotingPluginUser user = mock(VotingPluginUser.class);
		when(user.getPoints()).thenReturn(0);
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();

		try (org.mockito.MockedStatic<org.bukkit.Bukkit> bukkit = org.mockito.Mockito.mockStatic(org.bukkit.Bukkit.class)) {
			bukkit.when(org.bukkit.Bukkit::isPrimaryThread).thenReturn(true);
			when(plugin.getBukkitScheduler().getFoliaLib()).thenReturn(null);
			new VoteShopPurchaseService(plugin, definition).purchase(mock(org.bukkit.entity.Player.class), user, item,
					result::set);
		}

		assertEquals(VoteShopPurchaseResult.NOT_ENOUGH_POINTS, result.get());
		InOrder refreshBeforeValidation = inOrder(user);
		refreshBeforeValidation.verify(user).cache();
		refreshBeforeValidation.verify(user).getPoints();
	}

	@Test
	void sharedMysqlGuiValidationDoesNotReadOrRefreshDynamicUserState() {
		VotingPluginMain plugin = sharedMysqlPlugin(mock(MySQL.class));
		VoteShopDefinition definition = mock(VoteShopDefinition.class);
		when(definition.isEnabled()).thenReturn(true);
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getPermission()).thenReturn("");
		when(item.getLimit()).thenReturn(1);
		when(item.getIdentifier()).thenReturn("daily");
		when(item.getCost()).thenReturn(10);
		VotingPluginUser user = mock(VotingPluginUser.class);
		VoteShopPurchaseService service = new VoteShopPurchaseService(plugin, definition);

		service.refreshUserForPurchaseValidation(user, item, true);
		VoteShopPurchaseResult result = service.validatePurchase(mock(org.bukkit.entity.Player.class), user, item);

		assertEquals(VoteShopPurchaseResult.SUCCESS, result);
		verify(user, never()).cache();
		verify(user, never()).getVoteShopIdentifierLimit(anyString());
		verify(user, never()).getPoints();
	}

	@Test
	void perServerMysqlLimitedPurchaseStillDefersSharedLimitValidationToTheJournal() {
		VotingPluginMain plugin = sharedMysqlPlugin(mock(MySQL.class));
		when(plugin.getBungeeSettings().isPerServerPoints()).thenReturn(true);
		VoteShopDefinition definition = mock(VoteShopDefinition.class);
		when(definition.isEnabled()).thenReturn(true);
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getPermission()).thenReturn("");
		when(item.getLimit()).thenReturn(1);
		when(item.getIdentifier()).thenReturn("daily");
		when(item.getCost()).thenReturn(10);
		VotingPluginUser user = purchaseUser();
		when(user.getVoteShopIdentifierLimit("daily")).thenReturn(1);
		when(user.getPoints()).thenReturn(0);
		VoteShopPurchaseService service = new VoteShopPurchaseService(plugin, definition);
		service.refreshUserForPurchaseValidation(user, item, true);

		assertEquals(VoteShopPurchaseResult.SUCCESS,
				service.validatePurchase(mock(org.bukkit.entity.Player.class), user, item));

		verify(user, never()).cache();
		verify(user, never()).getVoteShopIdentifierLimit(anyString());
		verify(user, never()).getPoints();
	}

	@Test
	void claimedRewardUsesLegacyEntitySchedulerWhenFoliaIsUnavailable() {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		RewardHandler rewardHandler = mock(RewardHandler.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(null);
		when(plugin.getRewardHandler()).thenReturn(rewardHandler);
		when(rewardHandler.giveRewardAsync(any(), any(FileConfiguration.class), anyString(), any()))
				.thenReturn(CompletableFuture.completedFuture(null));
		when(plugin.getLogger()).thenReturn(mock(java.util.logging.Logger.class));
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		when(player.isOnline()).thenReturn(true);
		when(player.getUniqueId()).thenReturn(UUID.fromString("00000000-0000-0000-0000-000000000001"));
		when(player.getName()).thenReturn("player");
		doAnswer(invocation -> {
			invocation.getArgument(1, Runnable.class).run();
			return null;
		}).when(scheduler).runTask(eq(plugin), any(Runnable.class), eq(player));
		VotingPluginUser user = purchaseUser();
		when(user.getPlayerName()).thenReturn("player");
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getIdentifier()).thenReturn("daily");
		when(item.getCost()).thenReturn(10);
		when(item.getRewardsPath()).thenReturn("Shop.daily.Rewards");
		when(item.getPurchaseMessage()).thenReturn("Purchased");
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", "VoteShopLimitdaily");

		try (org.mockito.MockedStatic<org.bukkit.Bukkit> bukkit = org.mockito.Mockito.mockStatic(org.bukkit.Bukkit.class)) {
			bukkit.when(org.bukkit.Bukkit::getPluginManager).thenReturn(mock(org.bukkit.plugin.PluginManager.class));
			VoteShopPurchaseServiceAccess.scheduleClaimedReward(new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class)), player, user, item,
					new HashMap<>(), mock(FileConfiguration.class), ignored -> { }, debit);
		}

		verify(scheduler, times(2)).runTask(eq(plugin), any(Runnable.class), eq(player));
		ArgumentCaptor<RewardOptions> options = ArgumentCaptor.forClass(RewardOptions.class);
		verify(rewardHandler).giveRewardAsync(eq(user), any(FileConfiguration.class), eq("Shop.daily.Rewards"),
				options.capture());
		assertTrue(options.getValue().isOnlineSet());
		assertTrue(options.getValue().isOnline());
		assertNotNull(options.getValue().getAsyncReplayCheckpointConsumer());
		verify(user, never()).isOnline();
	}

	@Test
	void legacyClaimedRewardCompensatesWhenPlayerLogsOutBeforeQueuedCallback() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		RewardHandler rewardHandler = mock(RewardHandler.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(null);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(plugin.getRewardHandler()).thenReturn(rewardHandler);
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		when(player.isOnline()).thenReturn(false);
		ArgumentCaptor<Runnable> entityCallback = ArgumentCaptor.forClass(Runnable.class);
		doAnswer(invocation -> null).when(scheduler).runTask(eq(plugin), entityCallback.capture(), eq(player));
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		when(journal.markCompensating("purchase-1")).thenReturn(true);
		when(journal.refundCompensatingReward("purchase-1")).thenReturn(false);
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", null);

		VoteShopPurchaseServiceAccess.scheduleClaimedReward(new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class)),
				player, mock(VotingPluginUser.class), mock(VoteShopItem.class), new HashMap<>(),
				mock(FileConfiguration.class), ignored -> {}, debit);
		entityCallback.getValue().run();

		ArgumentCaptor<Runnable> compensation = ArgumentCaptor.forClass(Runnable.class);
		verify(persistenceExecutor).execute(compensation.capture());
		compensation.getValue().run();
		journal.verify().markCompensating("purchase-1");
		journal.verify().refundCompensatingReward("purchase-1");
		verify(rewardHandler, never()).giveRewardAsync(any(), any(), anyString(), any());
	}

	@Test
	void claimedPurchaseWaitsForRewardCompletionBeforeEventAndSettlement() {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		RewardHandler rewardHandler = mock(RewardHandler.class);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		CompletableFuture<Void> rewardCompletion = new CompletableFuture<>();
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(null);
		when(plugin.getRewardHandler()).thenReturn(rewardHandler);
		when(plugin.getLogger()).thenReturn(mock(java.util.logging.Logger.class));
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(rewardHandler.giveRewardAsync(any(), any(FileConfiguration.class), anyString(), any()))
				.thenReturn(rewardCompletion);
		doAnswer(invocation -> {
			invocation.getArgument(1, Runnable.class).run();
			return null;
		}).when(scheduler).runTask(eq(plugin), any(Runnable.class), any(org.bukkit.entity.Player.class));
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		when(player.isOnline()).thenReturn(true);
		when(player.getUniqueId()).thenReturn(UUID.fromString("00000000-0000-0000-0000-000000000001"));
		when(player.getName()).thenReturn("player");
		VotingPluginUser user = purchaseUser();
		when(user.getPlayerName()).thenReturn("player");
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getIdentifier()).thenReturn("daily");
		when(item.getCost()).thenReturn(10);
		when(item.getRewardsPath()).thenReturn("Shop.daily.Rewards");
		when(item.getPurchaseMessage()).thenReturn("Purchased");
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", "VoteShopLimitdaily");
		org.bukkit.plugin.PluginManager pluginManager = mock(org.bukkit.plugin.PluginManager.class);

		try (org.mockito.MockedStatic<org.bukkit.Bukkit> bukkit = org.mockito.Mockito.mockStatic(org.bukkit.Bukkit.class)) {
			bukkit.when(org.bukkit.Bukkit::getPluginManager).thenReturn(pluginManager);
			VoteShopPurchaseServiceAccess.scheduleClaimedReward(new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class)), player, user, item,
					new HashMap<>(), mock(FileConfiguration.class), ignored -> { }, debit);
			verify(pluginManager, never()).callEvent(any());
			verify(persistenceExecutor, never()).execute(any(Runnable.class));

			rewardCompletion.complete(null);

			verify(pluginManager).callEvent(any(com.bencodez.votingplugin.events.VoteShopPurchaseEvent.class));
			verify(persistenceExecutor).execute(any(Runnable.class));
		}
	}

	@Test
	void localPurchaseOffTheServerThreadFiresItsEventOnIt() {
		assertLocalPurchaseEvent(false);
	}

	@Test
	void localPurchaseOnTheServerThreadFiresItsEventAtOnce() {
		assertLocalPurchaseEvent(true);
	}

	private void assertLocalPurchaseEvent(boolean serverThread) {
		VotingPluginMain plugin = mock(VotingPluginMain.class, org.mockito.Mockito.RETURNS_DEEP_STUBS);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(plugin.getStorageType()).thenReturn(com.bencodez.advancedcore.api.user.UserStorage.SQLITE);
		VoteShopDefinition definition = mock(VoteShopDefinition.class);
		when(definition.isEnabled()).thenReturn(true);
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getPermission()).thenReturn("");
		when(item.getIdentifier()).thenReturn("daily");
		when(item.getCost()).thenReturn(10);
		when(item.getRewardsPath()).thenReturn("Shop.daily.Rewards");
		when(item.getPurchaseMessage()).thenReturn("Purchased");
		VotingPluginUser user = purchaseUser();
		when(user.getPoints()).thenReturn(10);
		when(user.removePoints(10, true)).thenReturn(true);
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		when(player.isOnline()).thenReturn(true);
		org.bukkit.plugin.PluginManager pluginManager = mock(org.bukkit.plugin.PluginManager.class);
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();

		try (org.mockito.MockedStatic<org.bukkit.Bukkit> bukkit = org.mockito.Mockito.mockStatic(org.bukkit.Bukkit.class)) {
			bukkit.when(org.bukkit.Bukkit::getPluginManager).thenReturn(pluginManager);
			bukkit.when(org.bukkit.Bukkit::isPrimaryThread).thenReturn(serverThread);
			new VoteShopPurchaseService(plugin, definition).purchase(player, user, item, value -> {
				verify(pluginManager).callEvent(any());
				result.set(value);
			});
			if (!serverThread) {
				verify(pluginManager, never()).callEvent(any());
				assertEquals(null, result.get(), "the caller must not go on before the event");
				ArgumentCaptor<Runnable> onServerThread = ArgumentCaptor.forClass(Runnable.class);
				verify(scheduler).runTask(eq(plugin), onServerThread.capture(), eq(player));
				onServerThread.getValue().run();
			}
			assertEquals(VoteShopPurchaseResult.SUCCESS, result.get());
			ArgumentCaptor<org.bukkit.event.Event> event = ArgumentCaptor.forClass(org.bukkit.event.Event.class);
			verify(pluginManager).callEvent(event.capture());
			assertFalse(event.getValue().isAsynchronous());
			verify(user).sendMessage("Purchased");
		}
	}

	@Test
	void localPurchaseOnAnotherRegionOfFoliaGoesToTheThreadOfThePlayer() {
		VotingPluginMain plugin = mock(VotingPluginMain.class, org.mockito.Mockito.RETURNS_DEEP_STUBS);
		when(plugin.getStorageType()).thenReturn(com.bencodez.advancedcore.api.user.UserStorage.SQLITE);
		var folia = plugin.getBukkitScheduler().getFoliaLib().getImpl();
		when(folia.runAtEntityWithFallback(any(), any(), any())).thenReturn(new CompletableFuture<>());
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		VoteShopPurchaseService service = new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class));
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();

		try (org.mockito.MockedStatic<org.bukkit.Bukkit> bukkit = org.mockito.Mockito.mockStatic(org.bukkit.Bukkit.class)) {
			bukkit.when(org.bukkit.Bukkit::isPrimaryThread).thenReturn(true);
			service.purchase(player, purchaseUser(), mock(VoteShopItem.class), result::set);
			assertEquals(null, result.get());
			verify(folia).runAtEntityWithFallback(eq(player), any(), any());

			when(folia.isOwnedByCurrentRegion(player)).thenReturn(true);
			service.purchase(player, purchaseUser(), mock(VoteShopItem.class), result::set);
			assertEquals(VoteShopPurchaseResult.SHOP_DISABLED, result.get());
			verify(folia).runAtEntityWithFallback(eq(player), any(), any());
		}
	}

	@Test
	void failedLocalPurchaseIsReportedOnTheServerThread() {
		VotingPluginMain plugin = mock(VotingPluginMain.class, org.mockito.Mockito.RETURNS_DEEP_STUBS);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(plugin.getStorageType()).thenReturn(com.bencodez.advancedcore.api.user.UserStorage.SQLITE);
		VoteShopItem item = mock(VoteShopItem.class);
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();

		when(player.isOnline()).thenReturn(true);

		try (org.mockito.MockedStatic<org.bukkit.Bukkit> bukkit = org.mockito.Mockito.mockStatic(org.bukkit.Bukkit.class)) {
			new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class)).purchase(player, purchaseUser(), item,
					result::set);
		}

		assertEquals(null, result.get());
		ArgumentCaptor<Runnable> onServerThread = ArgumentCaptor.forClass(Runnable.class);
		verify(scheduler).runTask(eq(plugin), onServerThread.capture(), eq(player));
		onServerThread.getValue().run();
		assertEquals(VoteShopPurchaseResult.SHOP_DISABLED, result.get());
	}

	@Test
	void localPurchaseOfAPlayerWhoLeavesBeforeTheTaskOnPaperOpensNothing() {
		assertEventWithoutMenu(false);
	}

	@Test
	void localPurchaseOfAPlayerWhoHasLeftFiresItsEventButOpensNothing() {
		assertEventWithoutMenu(true);
	}

	private void assertEventWithoutMenu(boolean taskRefused) {
		VotingPluginMain plugin = mock(VotingPluginMain.class, org.mockito.Mockito.RETURNS_DEEP_STUBS);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(plugin.getStorageType()).thenReturn(com.bencodez.advancedcore.api.user.UserStorage.SQLITE);
		VoteShopDefinition definition = mock(VoteShopDefinition.class);
		when(definition.isEnabled()).thenReturn(true);
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getPermission()).thenReturn("");
		when(item.getIdentifier()).thenReturn("daily");
		when(item.getRewardsPath()).thenReturn("Shop.daily.Rewards");
		when(item.getPurchaseMessage()).thenReturn("Purchased");
		VotingPluginUser user = purchaseUser();
		when(user.removePoints(0, true)).thenReturn(true);
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		if (taskRefused) org.mockito.Mockito.doThrow(new IllegalStateException("retired")).when(scheduler)
				.runTask(eq(plugin), any(Runnable.class), eq(player));
		org.bukkit.plugin.PluginManager pluginManager = mock(org.bukkit.plugin.PluginManager.class);
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();

		try (org.mockito.MockedStatic<org.bukkit.Bukkit> bukkit = org.mockito.Mockito.mockStatic(org.bukkit.Bukkit.class)) {
			bukkit.when(org.bukkit.Bukkit::getPluginManager).thenReturn(pluginManager);
			new VoteShopPurchaseService(plugin, definition).purchase(player, user, item, result::set);
			ArgumentCaptor<Runnable> scheduled = ArgumentCaptor.forClass(Runnable.class);
			if (taskRefused) verify(scheduler).runTask(eq(plugin), scheduled.capture());
			else verify(scheduler).runTask(eq(plugin), scheduled.capture(), eq(player));
			scheduled.getValue().run();
			verify(pluginManager).callEvent(any(com.bencodez.votingplugin.events.VoteShopPurchaseEvent.class));
			assertEquals(null, result.get());
		}
	}

	@Test
	void rejectedInitialSharedMysqlSubmissionCompletesAsFailed() {
		MySQL table = mock(MySQL.class);
		VotingPluginMain plugin = sharedMysqlPlugin(table);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		org.mockito.Mockito.doThrow(new java.util.concurrent.RejectedExecutionException("saturated"))
				.when(persistenceExecutor).execute(any(Runnable.class));
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		doAnswer(invocation -> {
			invocation.getArgument(1, Runnable.class).run();
			return null;
		}).when(scheduler).runTask(eq(plugin), any(Runnable.class), eq(player));
		VoteShopDefinition definition = mock(VoteShopDefinition.class);
		when(definition.isEnabled()).thenReturn(true);
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getPermission()).thenReturn("");
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();

		new VoteShopPurchaseService(plugin, definition).purchase(player, purchaseUser(), item, result::set);

		assertEquals(VoteShopPurchaseResult.FAILED, result.get());
		verify(persistenceExecutor).execute(any(Runnable.class));
		verify(table, never()).getMysql();
	}

	@Test
	void sharedMysqlCacheDrainFailureCompletesAsFailed() {
		MySQL table = mock(MySQL.class);
		VotingPluginMain plugin = sharedMysqlPlugin(table);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		doAnswer(invocation -> {
			invocation.getArgument(1, Runnable.class).run();
			return null;
		}).when(scheduler).runTask(eq(plugin), any(Runnable.class), eq(player));
		VoteShopDefinition definition = mock(VoteShopDefinition.class);
		when(definition.isEnabled()).thenReturn(true);
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getPermission()).thenReturn("");
		VotingPluginUser user = purchaseUser();
		UserDataCache cache = mock(UserDataCache.class);
		when(user.isCached()).thenReturn(true);
		when(user.getCache()).thenReturn(cache);
		when(cache.getCache()).thenReturn(new HashMap<>());
		var dataManager = plugin.getUserManager().getDataManager();
		org.mockito.Mockito.doThrow(new IllegalStateException("cache retirement failed"))
				.when(dataManager).removeCache(any(UUID.class), org.mockito.ArgumentMatchers.isNull());
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();

		new VoteShopPurchaseService(plugin, definition).purchase(player, user, item, result::set);
		ArgumentCaptor<Runnable> databaseWork = ArgumentCaptor.forClass(Runnable.class);
		verify(persistenceExecutor).execute(databaseWork.capture());
		databaseWork.getValue().run();

		assertEquals(VoteShopPurchaseResult.FAILED, result.get());
		verify(table, never()).getMysql();
	}

	@Test
	void sharedMysqlDebitIsRefundedWhenEntitySchedulerRetiresWithoutFallback() throws Exception {
		MySQL table = mock(MySQL.class);
		com.bencodez.simpleapi.sql.mysql.MySQL sql = mock(com.bencodez.simpleapi.sql.mysql.MySQL.class,
				org.mockito.Mockito.RETURNS_DEEP_STUBS);
		Connection schemaConnection = mock(Connection.class);
		Connection pendingConnection = mock(Connection.class);
		Connection compensatingConnection = mock(Connection.class);
		Connection cleanupConnection = mock(Connection.class);
		Connection debitConnection = mock(Connection.class);
		Connection refundConnection = mock(Connection.class);
		PreparedStatement schema = mock(PreparedStatement.class);
		PreparedStatement schemaGeneration = mock(PreparedStatement.class);
		PreparedStatement schemaGenerationExpiry = mock(PreparedStatement.class);
		PreparedStatement schemaIndex = mock(PreparedStatement.class);
		PreparedStatement pending = mock(PreparedStatement.class);
		PreparedStatement compensating = mock(PreparedStatement.class);
		PreparedStatement cleanupSelect = mock(PreparedStatement.class);
		PreparedStatement cleanupDelete = mock(PreparedStatement.class);
		PreparedStatement reserve = mock(PreparedStatement.class);
		PreparedStatement debit = mock(PreparedStatement.class);
		PreparedStatement refundMark = mock(PreparedStatement.class);
		PreparedStatement refundSelect = mock(PreparedStatement.class);
		PreparedStatement refund = mock(PreparedStatement.class);
		PreparedStatement refundUpdate = mock(PreparedStatement.class);
		ResultSet noPendingRows = emptyRows();
		ResultSet noCompensatingRows = emptyRows();
		ResultSet noTerminalRows = emptyRows();
		ResultSet pendingPurchase = purchaseRow("COMPENSATING", "Points", null, 10);
		when(table.getTableName()).thenReturn("VotingPlugin_Users");
		when(table.qi(anyString())).thenAnswer(invocation -> "`" + invocation.getArgument(0) + "`");
		when(table.getMysql()).thenReturn(sql);
		when(sql.getConnectionManager().getConnection()).thenReturn(schemaConnection, debitConnection, refundConnection);
		when(schemaConnection.prepareStatement(anyString())).thenReturn(schema, schemaGeneration,
				schemaGenerationExpiry, schemaIndex);
		when(pendingConnection.prepareStatement(anyString())).thenReturn(pending);
		when(pending.executeQuery()).thenReturn(noPendingRows);
		when(compensatingConnection.prepareStatement(anyString())).thenReturn(compensating);
		when(compensating.executeQuery()).thenReturn(noCompensatingRows);
		when(cleanupConnection.prepareStatement(anyString())).thenReturn(cleanupSelect, cleanupDelete);
		when(cleanupSelect.executeQuery()).thenReturn(noTerminalRows);
		when(debitConnection.prepareStatement(anyString())).thenReturn(reserve, debit);
		when(refundConnection.prepareStatement(anyString())).thenReturn(refundMark, refundSelect, refund, refundUpdate);
		when(refundSelect.executeQuery()).thenReturn(pendingPurchase);
		when(debit.executeUpdate()).thenReturn(1);
		when(refundMark.executeUpdate()).thenReturn(1);
		when(refund.executeUpdate()).thenReturn(1);
		when(refundUpdate.executeUpdate()).thenReturn(1);
		VotingPluginMain plugin = sharedMysqlPlugin(table);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		com.bencodez.simpleapi.folialib.FoliaLib folia = mock(com.bencodez.simpleapi.folialib.FoliaLib.class);
		com.bencodez.simpleapi.folialib.impl.PlatformScheduler entityScheduler =
				mock(com.bencodez.simpleapi.folialib.impl.PlatformScheduler.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(folia);
		when(folia.getImpl()).thenReturn(entityScheduler);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(plugin.isEnabled()).thenReturn(true);
		VoteShopDefinition definition = mock(VoteShopDefinition.class);
		when(definition.isEnabled()).thenReturn(true);
		when(definition.getTitle()).thenReturn("Vote Shop");
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getCost()).thenReturn(10);
		when(item.getLimit()).thenReturn(0);
		VotingPluginUser user = purchaseUser();
		AtomicInteger completions = new AtomicInteger();
		AtomicReference<VoteShopPurchaseResult> completionResult = new AtomicReference<>();

		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		doAnswer(invocation -> {
			invocation.getArgument(1, Runnable.class).run();
			return null;
		}).when(scheduler).runTask(eq(plugin), any(Runnable.class), eq(player));
		when(entityScheduler.runAtEntityWithFallback(org.mockito.ArgumentMatchers.eq(player), any(),
				any(Runnable.class))).thenReturn(EntityTaskResultTestCompat.schedulerRetired());
		new VoteShopPurchaseService(plugin, definition).purchase(player, user, item, result -> {
			completionResult.set(result);
			completions.incrementAndGet();
		});
		ArgumentCaptor<Runnable> work = ArgumentCaptor.forClass(Runnable.class);
		verify(persistenceExecutor).execute(work.capture());
		ExecutorService worker = Executors.newSingleThreadExecutor();
		Future<?> purchase = worker.submit(work.getValue());
		@SuppressWarnings("rawtypes")
		ArgumentCaptor<java.util.function.Consumer> scheduled = ArgumentCaptor.forClass(java.util.function.Consumer.class);
		ArgumentCaptor<Runnable> retirement = ArgumentCaptor.forClass(Runnable.class);
		verify(entityScheduler, org.mockito.Mockito.timeout(1000)).runAtEntityWithFallback(
					org.mockito.ArgumentMatchers.eq(player), scheduled.capture(), retirement.capture());
		purchase.get(5, TimeUnit.SECONDS);
		ArgumentCaptor<Runnable> compensation = ArgumentCaptor.forClass(Runnable.class);
		verify(persistenceExecutor, org.mockito.Mockito.timeout(1000).times(2)).execute(compensation.capture());
		compensation.getAllValues().get(1).run();

		ArgumentCaptor<String> refundSql = ArgumentCaptor.forClass(String.class);
		verify(refundConnection, times(4)).prepareStatement(refundSql.capture());
		assertTrue(refundSql.getAllValues().get(2).contains("`Points` = `Points` + ?"));
		verify(refund).setInt(1, 10);
		verify(refund, times(1)).executeUpdate();
		// Schema, reservation, cache refresh, and refund are the only database connections in the
		// scheduler-retirement path. Another checkout would be the reward claim and would make the debit unrecoverable.
		verify(sql.getConnectionManager(), times(4)).getConnection();
		verify(entityScheduler, times(2)).runAtEntityWithFallback(
				org.mockito.ArgumentMatchers.eq(player), any(), any(Runnable.class));
		ArgumentCaptor<Runnable> fallbackCompletion = ArgumentCaptor.forClass(Runnable.class);
		verify(scheduler).runTask(eq(plugin), fallbackCompletion.capture());
		fallbackCompletion.getValue().run();
		scheduled.getValue().accept(null);
		assertEquals(0, completions.get(), "a retired player callback must not run on the Folia global lane");
		org.junit.jupiter.api.Assertions.assertNull(completionResult.get());
		verify(plugin.getRewardHandler(), never()).giveReward(any(), any(), any(), any());
		worker.shutdownNow();
	}

	@Test
	void disabledShopResultStillSendsFeedback() {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		VoteShopDefinition definition = mock(VoteShopDefinition.class);
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);

		new VoteShopPurchaseService(plugin, definition).sendFailureMessage(player, mock(VotingPluginUser.class), null,
				VoteShopPurchaseResult.SHOP_DISABLED);

		verify(player).sendMessage(anyString());
	}

	@Test
	void rejectedClaimedRewardQueuesDurableRefundAndFencesLateCallback() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		com.bencodez.simpleapi.folialib.FoliaLib folia = mock(com.bencodez.simpleapi.folialib.FoliaLib.class);
		com.bencodez.simpleapi.folialib.impl.PlatformScheduler entityScheduler =
				mock(com.bencodez.simpleapi.folialib.impl.PlatformScheduler.class);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		RewardHandler rewardHandler = mock(RewardHandler.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(folia);
		when(folia.getImpl()).thenReturn(entityScheduler);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(plugin.getRewardHandler()).thenReturn(rewardHandler);
		@SuppressWarnings("rawtypes")
		ArgumentCaptor<java.util.function.Consumer> callback = ArgumentCaptor.forClass(java.util.function.Consumer.class);
		when(entityScheduler.runAtEntityWithFallback(any(), callback.capture(), any(Runnable.class)))
				.thenReturn(EntityTaskResultTestCompat.schedulerRetired());
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		when(journal.markCompensating("purchase-1")).thenReturn(true);
		when(journal.refundCompensatingReward("purchase-1")).thenReturn(false);
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", null);
		VoteShopPurchaseService service = new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class));
		VotingPluginUser user = mock(VotingPluginUser.class);

		VoteShopPurchaseServiceAccess.scheduleClaimedReward(service, mock(org.bukkit.entity.Player.class), user, mock(VoteShopItem.class),
				new java.util.HashMap<>(), mock(FileConfiguration.class), ignored -> {}, debit);

		ArgumentCaptor<Runnable> compensation = ArgumentCaptor.forClass(Runnable.class);
		verify(persistenceExecutor).execute(compensation.capture());
		journal.verify(never()).markCompensating(anyString());
		compensation.getValue().run();
		journal.verify().markCompensating("purchase-1");
		journal.verify().refundCompensatingReward("purchase-1");
		callback.getValue().accept(null);
		verify(rewardHandler, never()).giveReward(any(), any(), any(), any());
	}

	@Test
	void indeterminateRefundInvalidatesPointAndLimitSnapshots() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, org.mockito.Mockito.RETURNS_DEEP_STUBS);
		VotingPluginUser user = mock(VotingPluginUser.class);
		String uuid = "00000000-0000-0000-0000-000000000001";
		when(user.getUUID()).thenReturn(uuid);
		UserDataCache cache = mock(UserDataCache.class);
		java.util.HashMap<String, DataValue> values = new java.util.HashMap<>();
		values.put("Points", mock(DataValue.class));
		values.put("VoteShopLimit-item", mock(DataValue.class));
		when(cache.getCache()).thenReturn(values);
		stubSnapshotInvalidation(cache, values);
		when(plugin.getUserManager().getDataManager().getUserDataCache()).thenReturn(
				new java.util.concurrent.ConcurrentHashMap<>(java.util.Map.of(UUID.fromString(uuid), cache)));
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		when(journal.refundCompensatingReward("purchase-1"))
				.thenThrow(new java.sql.SQLException("commit acknowledgement lost"));
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", "VoteShopLimit-item");

		java.lang.reflect.Method refund = VoteShopPurchaseService.class.getDeclaredMethod(
				"refundCompensatingMysqlDebit", VotingPluginUser.class,
				ReflectiveAccess.type("com.bencodez.votingplugin.voteshop.service.VoteShopPurchaseService$SharedPurchaseDebit"));
		refund.setAccessible(true);
		ReflectiveAccess.invoke(refund, new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class)), new Object[]{user, debit});

		assertFalse(values.containsKey("Points"));
		assertFalse(values.containsKey("VoteShopLimit-item"));
		journal.verify().refundCompensatingReward("purchase-1");
	}

	@Test
	void rejectedCompensationExecutorStillRunsTheDurableRefund() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		com.bencodez.simpleapi.folialib.FoliaLib folia = mock(com.bencodez.simpleapi.folialib.FoliaLib.class);
		com.bencodez.simpleapi.folialib.impl.PlatformScheduler entityScheduler =
				mock(com.bencodez.simpleapi.folialib.impl.PlatformScheduler.class);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(folia);
		when(folia.getImpl()).thenReturn(entityScheduler);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(entityScheduler.runAtEntityWithFallback(any(), any(), any(Runnable.class)))
				.thenReturn(EntityTaskResultTestCompat.schedulerRetired());
		org.mockito.Mockito.doThrow(new java.util.concurrent.RejectedExecutionException("stopping"))
				.when(persistenceExecutor).execute(any(Runnable.class));
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		when(journal.markCompensating("purchase-1")).thenReturn(true);
		when(journal.refundCompensatingReward("purchase-1")).thenReturn(false);
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", null);

		VoteShopPurchaseServiceAccess.scheduleClaimedReward(new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class)),
				mock(org.bukkit.entity.Player.class), mock(VotingPluginUser.class), mock(VoteShopItem.class),
				new java.util.HashMap<>(), mock(FileConfiguration.class), ignored -> {}, debit);

		ArgumentCaptor<Runnable> asyncRefund = ArgumentCaptor.forClass(Runnable.class);
		verify(scheduler).runTaskAsynchronously(eq(plugin), asyncRefund.capture());
		journal.verify(never()).refundUnstartedReward(anyString());
		asyncRefund.getValue().run();
		journal.verify().refundCompensatingReward("purchase-1");
	}

	@Test
	void synchronousAsyncClaimRejectionSchedulesCompensationOffTheEntityLane() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		com.bencodez.simpleapi.folialib.FoliaLib folia = mock(com.bencodez.simpleapi.folialib.FoliaLib.class);
		com.bencodez.simpleapi.folialib.impl.PlatformScheduler entityScheduler =
				mock(com.bencodez.simpleapi.folialib.impl.PlatformScheduler.class);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(folia);
		when(folia.getImpl()).thenReturn(entityScheduler);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		doAnswer(invocation -> {
			@SuppressWarnings("rawtypes")
			java.util.function.Consumer callback = invocation.getArgument(1, java.util.function.Consumer.class);
			callback.accept(null);
			return EntityTaskResultTestCompat.success();
		}).when(entityScheduler).runAtEntityWithFallback(any(), any(), any(Runnable.class));
		org.mockito.Mockito.doThrow(new java.util.concurrent.RejectedExecutionException("stopping"))
				.when(scheduler).runTaskAsynchronously(eq(plugin), any(Runnable.class));
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		when(journal.markCompensating("purchase-1")).thenReturn(true);
		when(journal.refundCompensatingReward("purchase-1")).thenReturn(false);
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", null);
		VoteShopPurchaseService service = new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class));

		java.lang.reflect.Method complete = VoteShopPurchaseService.class.getDeclaredMethod("completeSharedMysqlPurchase",
				org.bukkit.entity.Player.class, VotingPluginUser.class, VoteShopItem.class, HashMap.class,
				FileConfiguration.class, java.util.function.Consumer.class,
				ReflectiveAccess.type("com.bencodez.votingplugin.voteshop.service.VoteShopPurchaseService$SharedPurchaseDebit"));
		complete.setAccessible(true);
		ReflectiveAccess.invoke(complete, service, new Object[]{mock(org.bukkit.entity.Player.class), mock(VotingPluginUser.class), mock(VoteShopItem.class), new HashMap<>(), mock(FileConfiguration.class), (java.util.function.Consumer<VoteShopPurchaseResult>) ignored -> { }, debit});

		ArgumentCaptor<Runnable> compensation = ArgumentCaptor.forClass(Runnable.class);
		verify(persistenceExecutor).execute(compensation.capture());
		journal.verify(never()).markCompensating(anyString());
		compensation.getValue().run();
		journal.verify().markCompensating("purchase-1");
	}

	@Test
	void rejectedClaimedRewardSettlementUsesAsyncFallbackAndCompletes() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		com.bencodez.simpleapi.folialib.FoliaLib folia = mock(com.bencodez.simpleapi.folialib.FoliaLib.class);
		com.bencodez.simpleapi.folialib.impl.PlatformScheduler entityScheduler =
				mock(com.bencodez.simpleapi.folialib.impl.PlatformScheduler.class);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		RewardHandler rewardHandler = mock(RewardHandler.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(folia);
		when(folia.getImpl()).thenReturn(entityScheduler);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(plugin.getRewardHandler()).thenReturn(rewardHandler);
		when(plugin.getLogger()).thenReturn(mock(java.util.logging.Logger.class));
		when(rewardHandler.giveRewardAsync(any(), any(FileConfiguration.class), anyString(), any()))
				.thenReturn(CompletableFuture.completedFuture(null));
		org.mockito.Mockito.doThrow(new java.util.concurrent.RejectedExecutionException("saturated"))
				.when(persistenceExecutor).execute(any(Runnable.class));

		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		when(player.getUniqueId()).thenReturn(UUID.fromString("00000000-0000-0000-0000-000000000001"));
		when(player.getName()).thenReturn("player");
		doAnswer(invocation -> {
			invocation.getArgument(1, Runnable.class).run();
			return null;
		}).when(scheduler).runTask(eq(plugin), any(Runnable.class), eq(player));
		@SuppressWarnings("rawtypes")
		ArgumentCaptor<java.util.function.Consumer> rewardCallback = ArgumentCaptor.forClass(java.util.function.Consumer.class);
		when(entityScheduler.runAtEntityWithFallback(eq(player), rewardCallback.capture(), any(Runnable.class)))
				.thenReturn(EntityTaskResultTestCompat.success());

		VotingPluginUser user = mock(VotingPluginUser.class);
		when(user.getPlayerName()).thenReturn("player");
		when(user.getUUID()).thenReturn("00000000-0000-0000-0000-000000000001");
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getIdentifier()).thenReturn("item");
		when(item.getCost()).thenReturn(10);
		when(item.getRewardsPath()).thenReturn("Shop.item.Rewards");
		when(item.getPurchaseMessage()).thenReturn("Purchased");
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		when(journal.complete("purchase-1")).thenReturn(true);
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", null);
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();

		try (org.mockito.MockedStatic<org.bukkit.Bukkit> bukkit = org.mockito.Mockito.mockStatic(org.bukkit.Bukkit.class)) {
			bukkit.when(org.bukkit.Bukkit::getPluginManager).thenReturn(mock(org.bukkit.plugin.PluginManager.class));
			VoteShopPurchaseServiceAccess.scheduleClaimedReward(new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class)), player, user, item,
					new HashMap<>(), mock(FileConfiguration.class), result::set, debit);
			rewardCallback.getValue().accept(null);
			rewardCallback.getAllValues().get(1).accept(null);
		}

		ArgumentCaptor<Runnable> fallback = ArgumentCaptor.forClass(Runnable.class);
		verify(scheduler).runTaskAsynchronously(eq(plugin), fallback.capture());
		fallback.getValue().run();
		verify(rewardHandler).giveRewardAsync(eq(user), any(FileConfiguration.class), eq("Shop.item.Rewards"), any());
		journal.verify().complete("purchase-1");
		assertEquals(VoteShopPurchaseResult.SUCCESS, result.get());
	}

	@Test
	void successfulRewardSettlesWhenPlayerRetiresBeforePresentation() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		com.bencodez.simpleapi.folialib.FoliaLib folia = mock(com.bencodez.simpleapi.folialib.FoliaLib.class);
		com.bencodez.simpleapi.folialib.impl.PlatformScheduler entityScheduler =
				mock(com.bencodez.simpleapi.folialib.impl.PlatformScheduler.class);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		RewardHandler rewardHandler = mock(RewardHandler.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(folia);
		when(folia.getImpl()).thenReturn(entityScheduler);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(plugin.getRewardHandler()).thenReturn(rewardHandler);
		when(plugin.getLogger()).thenReturn(mock(java.util.logging.Logger.class));
		when(rewardHandler.giveRewardAsync(any(), any(FileConfiguration.class), anyString(), any()))
				.thenReturn(CompletableFuture.completedFuture(null));
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		VotingPluginUser user = mock(VotingPluginUser.class);
		when(user.getPlayerName()).thenReturn("player");
		when(user.getUUID()).thenReturn("00000000-0000-0000-0000-000000000001");
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getIdentifier()).thenReturn("item");
		when(item.getCost()).thenReturn(10);
		when(item.getRewardsPath()).thenReturn("Shop.item.Rewards");
		@SuppressWarnings("rawtypes")
		ArgumentCaptor<java.util.function.Consumer> entityTask = ArgumentCaptor.forClass(java.util.function.Consumer.class);
		when(entityScheduler.runAtEntityWithFallback(eq(player), entityTask.capture(), any(Runnable.class)))
				.thenReturn(EntityTaskResultTestCompat.success(),
						EntityTaskResultTestCompat.schedulerRetired());
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		when(journal.complete("purchase-1")).thenReturn(true);
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", null);
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();

		VoteShopPurchaseServiceAccess.scheduleClaimedReward(new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class)), player, user, item,
				new HashMap<>(), mock(FileConfiguration.class), result::set, debit);
		entityTask.getValue().accept(null);
		ArgumentCaptor<Runnable> settlement = ArgumentCaptor.forClass(Runnable.class);
		verify(persistenceExecutor).execute(settlement.capture());
		settlement.getValue().run();

		journal.verify().complete("purchase-1");
		org.junit.jupiter.api.Assertions.assertNull(result.get());
		verify(scheduler, never()).runTask(eq(plugin), any(Runnable.class), eq(player));
	}

	@Test
	void claimedRewardFailureCompletesCallerAndRetainsJournalForReconciliation() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		com.bencodez.simpleapi.folialib.FoliaLib folia = mock(com.bencodez.simpleapi.folialib.FoliaLib.class);
		com.bencodez.simpleapi.folialib.impl.PlatformScheduler entityScheduler =
				mock(com.bencodez.simpleapi.folialib.impl.PlatformScheduler.class);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		RewardHandler rewardHandler = mock(RewardHandler.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(folia);
		when(folia.getImpl()).thenReturn(entityScheduler);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(plugin.getRewardHandler()).thenReturn(rewardHandler);
		when(plugin.getLogger()).thenReturn(mock(java.util.logging.Logger.class));
		when(rewardHandler.giveRewardAsync(any(), any(FileConfiguration.class), anyString(), any()))
				.thenReturn(CompletableFuture.failedFuture(new IllegalStateException("reward failed")));

		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		VotingPluginUser user = mock(VotingPluginUser.class);
		when(user.getPlayerName()).thenReturn("player");
		when(user.getUUID()).thenReturn("00000000-0000-0000-0000-000000000001");
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getIdentifier()).thenReturn("item");
		when(item.getCost()).thenReturn(10);
		when(item.getRewardsPath()).thenReturn("Shop.item.Rewards");
		@SuppressWarnings("rawtypes")
		ArgumentCaptor<java.util.function.Consumer> rewardCallback = ArgumentCaptor.forClass(java.util.function.Consumer.class);
		when(entityScheduler.runAtEntityWithFallback(eq(player), rewardCallback.capture(), any(Runnable.class)))
				.thenReturn(EntityTaskResultTestCompat.success());
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", null);
		AtomicInteger completions = new AtomicInteger();
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();

		VoteShopPurchaseServiceAccess.scheduleClaimedReward(new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class)), player, user, item,
				new HashMap<>(), mock(FileConfiguration.class), completion -> {
					result.set(completion);
					completions.incrementAndGet();
				}, debit);

		rewardCallback.getValue().accept(null);
		assertEquals(0, completions.get());
		rewardCallback.getAllValues().get(1).accept(null);
		assertEquals(1, completions.get());
		assertEquals(VoteShopPurchaseResult.RECONCILIATION_REQUIRED, result.get());
		journal.verify(never()).complete(anyString());
		journal.verify(never()).refundCompensatingReward(anyString());
		verify(persistenceExecutor, never()).execute(any(Runnable.class));
	}

	@Test
	void rejectedSettlementSchedulersReportReconciliationInsteadOfSuccess() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(null);
		when(plugin.getLogger()).thenReturn(mock(java.util.logging.Logger.class));
		org.mockito.Mockito.doThrow(new java.util.concurrent.RejectedExecutionException("persistence stopped"))
				.when(persistenceExecutor).execute(any(Runnable.class));
		org.mockito.Mockito.doThrow(new java.util.concurrent.RejectedExecutionException("async stopped"))
				.when(scheduler).runTaskAsynchronously(eq(plugin), any(Runnable.class));
		doAnswer(invocation -> {
			invocation.getArgument(1, Runnable.class).run();
			return null;
		}).when(scheduler).runTask(eq(plugin), any(Runnable.class), any(org.bukkit.entity.Player.class));
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", null);
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();
		VoteShopPurchaseService service = new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class));
		java.lang.reflect.Method settlement = VoteShopPurchaseService.class.getDeclaredMethod(
				"scheduleSharedMysqlSettlement", org.bukkit.entity.Player.class, java.util.function.Consumer.class,
				ReflectiveAccess.type("com.bencodez.votingplugin.voteshop.service.VoteShopPurchaseService$SharedPurchaseDebit"));
		settlement.setAccessible(true);

		ReflectiveAccess.invoke(settlement, service, new Object[]{player, (java.util.function.Consumer<VoteShopPurchaseResult>) result::set, debit});

		assertEquals(VoteShopPurchaseResult.RECONCILIATION_REQUIRED, result.get());
		journal.verify(never()).complete(anyString());
	}

	@Test
	void failedJournalSettlementReportsReconciliationInsteadOfSuccess() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(null);
		when(plugin.getLogger()).thenReturn(mock(java.util.logging.Logger.class));
		doAnswer(invocation -> {
			invocation.getArgument(0, Runnable.class).run();
			return null;
		}).when(persistenceExecutor).execute(any(Runnable.class));
		doAnswer(invocation -> {
			invocation.getArgument(1, Runnable.class).run();
			return null;
		}).when(scheduler).runTask(eq(plugin), any(Runnable.class), any(org.bukkit.entity.Player.class));
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		journal.stub(org.mockito.Mockito.doThrow(new SQLException("settlement failed"))).complete("purchase-1");
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", null);
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();
		VoteShopPurchaseService service = new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class));
		java.lang.reflect.Method settlement = VoteShopPurchaseService.class.getDeclaredMethod(
				"scheduleSharedMysqlSettlement", org.bukkit.entity.Player.class, java.util.function.Consumer.class,
				ReflectiveAccess.type("com.bencodez.votingplugin.voteshop.service.VoteShopPurchaseService$SharedPurchaseDebit"));
		settlement.setAccessible(true);

		ReflectiveAccess.invoke(settlement, service, new Object[]{player, (java.util.function.Consumer<VoteShopPurchaseResult>) result::set, debit});

		assertEquals(VoteShopPurchaseResult.RECONCILIATION_REQUIRED, result.get());
		journal.verify().complete("purchase-1");
	}

	@Test
	void uncommittedJournalSettlementReportsReconciliationInsteadOfSuccess() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(null);
		doAnswer(invocation -> {
			invocation.getArgument(0, Runnable.class).run();
			return null;
		}).when(persistenceExecutor).execute(any(Runnable.class));
		doAnswer(invocation -> {
			invocation.getArgument(1, Runnable.class).run();
			return null;
		}).when(scheduler).runTask(eq(plugin), any(Runnable.class), any(org.bukkit.entity.Player.class));
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		when(journal.complete("purchase-1")).thenReturn(false);
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", null);
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();
		VoteShopPurchaseService service = new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class));
		java.lang.reflect.Method settlement = VoteShopPurchaseService.class.getDeclaredMethod(
				"scheduleSharedMysqlSettlement", org.bukkit.entity.Player.class, java.util.function.Consumer.class,
				ReflectiveAccess.type("com.bencodez.votingplugin.voteshop.service.VoteShopPurchaseService$SharedPurchaseDebit"));
		settlement.setAccessible(true);

		ReflectiveAccess.invoke(settlement, service, new Object[]{player, (java.util.function.Consumer<VoteShopPurchaseResult>) result::set, debit});

		assertEquals(VoteShopPurchaseResult.RECONCILIATION_REQUIRED, result.get());
		journal.verify().complete("purchase-1");
	}

	@Test
	void rejectedCompensationSchedulersLeaveADurableRecoveryMarker(@TempDir Path temporaryDirectory) throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		com.bencodez.simpleapi.folialib.FoliaLib folia = mock(com.bencodez.simpleapi.folialib.FoliaLib.class);
		com.bencodez.simpleapi.folialib.impl.PlatformScheduler entityScheduler =
				mock(com.bencodez.simpleapi.folialib.impl.PlatformScheduler.class);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		when(scheduler.getFoliaLib()).thenReturn(folia);
		when(folia.getImpl()).thenReturn(entityScheduler);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(plugin.getDataFolder()).thenReturn(temporaryDirectory.toFile());
		when(entityScheduler.runAtEntityWithFallback(any(), any(), any(Runnable.class)))
				.thenReturn(EntityTaskResultTestCompat.schedulerRetired());
		org.mockito.Mockito.doThrow(new java.util.concurrent.RejectedExecutionException("stopping"))
				.when(persistenceExecutor).execute(any(Runnable.class));
		org.mockito.Mockito.doThrow(new java.util.concurrent.RejectedExecutionException("disabling"))
				.when(scheduler).runTaskAsynchronously(eq(plugin), any(Runnable.class));
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		when(journal.markCompensating("purchase-1")).thenReturn(true);
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", null);

		VoteShopPurchaseServiceAccess.scheduleClaimedReward(new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class)),
				mock(org.bukkit.entity.Player.class), mock(VotingPluginUser.class), mock(VoteShopItem.class),
				new java.util.HashMap<>(), mock(FileConfiguration.class), ignored -> {}, debit);

		journal.verify(never()).markCompensating(anyString());
		verify(scheduler).runTaskAsynchronously(eq(plugin), any(Runnable.class));
		journal.verify(never()).refundCompensatingReward(anyString());
		assertEquals(java.util.List.of("purchase-1"),
				new SharedMysqlCompensationStoreAccess(temporaryDirectory).loadBatch());
	}

	@Test
	void failedCompensationMarkerIsRetriedByPeriodicRecovery(@TempDir Path temporaryDirectory) throws Exception {
		VotingPluginMain plugin = mockPluginForCompensation(temporaryDirectory);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler = plugin.getBukkitScheduler();
		var entityScheduler = plugin.getBukkitScheduler().getFoliaLib().getImpl();
		when(entityScheduler.runAtEntityWithFallback(any(), any(), any(Runnable.class)))
				.thenReturn(EntityTaskResultTestCompat.schedulerRetired());
		SharedMysqlPurchaseJournalAccess journal = SharedMysqlPurchaseJournalAccess.mock();
		when(journal.markCompensating("purchase-1"))
				.thenThrow(new java.sql.SQLException("down"))
				.thenThrow(new java.sql.SQLException("still down"))
				.thenReturn(true);
		when(journal.recoverAndCleanup(anyLong())).thenReturn(java.util.List.of());
		VoteShopPurchaseServiceAccess.SharedPurchaseDebit debit = new VoteShopPurchaseServiceAccess.SharedPurchaseDebit(
				VoteShopPurchaseResult.SUCCESS, journal, "purchase-1", "Points", null);

		VoteShopPurchaseServiceAccess.scheduleClaimedReward(new VoteShopPurchaseService(plugin, mock(VoteShopDefinition.class)),
				mock(org.bukkit.entity.Player.class), mock(VotingPluginUser.class), mock(VoteShopItem.class),
				new java.util.HashMap<>(), mock(FileConfiguration.class), ignored -> {}, debit);
		ArgumentCaptor<Runnable> compensation = ArgumentCaptor.forClass(Runnable.class);
		verify(plugin.getTimer()).execute(compensation.capture());
		compensation.getValue().run();
		assertEquals(java.util.List.of("purchase-1"),
				new SharedMysqlCompensationStoreAccess(temporaryDirectory).loadBatch());
		VoteShopPurchaseServiceAccess.recoverSharedMysqlPurchases(plugin, journal);
		assertEquals(java.util.List.of("purchase-1"),
				new SharedMysqlCompensationStoreAccess(temporaryDirectory).loadBatch());
		VoteShopPurchaseServiceAccess.recoverSharedMysqlPurchases(plugin, journal);
		assertTrue(new SharedMysqlCompensationStoreAccess(temporaryDirectory).loadBatch().isEmpty());

		journal.verify(times(3)).markCompensating("purchase-1");
		journal.verify(times(2)).recoverAndCleanup(anyLong());
		verify(scheduler, never()).runTaskAsynchronously(eq(plugin), any(Runnable.class));
	}

	private static VotingPluginMain mockPluginForCompensation(Path dataDirectory) {
		VotingPluginMain plugin = mock(VotingPluginMain.class, org.mockito.Mockito.RETURNS_DEEP_STUBS);
		when(plugin.getDataFolder()).thenReturn(dataDirectory.toFile());
		var entityScheduler = plugin.getBukkitScheduler().getFoliaLib().getImpl();
		when(entityScheduler.runAtEntityWithFallback(any(), any(), any(Runnable.class)))
				.thenReturn(EntityTaskResultTestCompat.schedulerRetired());
		return plugin;
	}

	@Test
	void sharedMysqlDebitWaitsForAndRemovesExistingCache() throws Exception {
		MySQL table = mock(MySQL.class);
		com.bencodez.simpleapi.sql.mysql.MySQL sql = mock(com.bencodez.simpleapi.sql.mysql.MySQL.class,
				org.mockito.Mockito.RETURNS_DEEP_STUBS);
		Connection connection = mock(Connection.class);
		PreparedStatement statement = mock(PreparedStatement.class);
		when(table.getTableName()).thenReturn("VotingPlugin_Users");
		when(table.qi(anyString())).thenAnswer(invocation -> "`" + invocation.getArgument(0) + "`");
		when(table.getMysql()).thenReturn(sql);
		when(sql.getConnectionManager().getConnection()).thenReturn(connection);
		when(connection.prepareStatement(anyString())).thenReturn(statement);
		when(statement.executeUpdate()).thenReturn(1);
		VotingPluginMain plugin = sharedMysqlPlugin(table);
		VotingPluginUser user = purchaseUser();
		UserDataCache cache = mock(UserDataCache.class);
		when(user.isCached()).thenReturn(true, false);
		when(user.getCache()).thenReturn(cache);
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getCost()).thenReturn(10);
		when(item.getLimit()).thenReturn(0);

		assertEquals(VoteShopPurchaseResult.SUCCESS,
				VoteShopPurchaseServiceAccess.debitSharedMysql(new VoteShopPurchaseService(plugin, null), user, item));

		verify(cache, never()).dump();
		verify(plugin.getUserManager().getDataManager()).removeCache(
				java.util.UUID.fromString("00000000-0000-0000-0000-000000000001"), null);
	}

	@Test
	void sharedMysqlDebitStripsOptimisticPointsBeforeAtomicCacheRetirement() throws Exception {
		MySQL table = mock(MySQL.class);
		com.bencodez.simpleapi.sql.mysql.MySQL sql = mock(com.bencodez.simpleapi.sql.mysql.MySQL.class,
				org.mockito.Mockito.RETURNS_DEEP_STUBS);
		Connection connection = mock(Connection.class);
		PreparedStatement statement = mock(PreparedStatement.class);
		when(table.getTableName()).thenReturn("VotingPlugin_Users");
		when(table.qi(anyString())).thenAnswer(invocation -> "`" + invocation.getArgument(0) + "`");
		when(table.getMysql()).thenReturn(sql);
		when(sql.getConnectionManager().getConnection()).thenReturn(connection);
		when(connection.prepareStatement(anyString())).thenReturn(statement);
		when(statement.executeUpdate()).thenReturn(1);
		VotingPluginMain plugin = sharedMysqlPlugin(table);
		VotingPluginUser user = purchaseUser();
		UserDataCache cache = mock(UserDataCache.class);
		DataValue prediction = mock(DataValue.class);
		DataValue dailyTotal = mock(DataValue.class);
		HashMap<String, DataValue> values = new HashMap<>();
		values.put("Points", prediction);
		values.put("DailyTotal", dailyTotal);
		when(user.isCached()).thenReturn(true, false);
		when(user.getCache()).thenReturn(cache);
		when(cache.getCache()).thenReturn(values);
		stubSnapshotInvalidation(cache, values);
		java.lang.reflect.Method record = SharedMysqlCacheReconciler.class.getDeclaredMethod(
				"recordOptimisticPoint", UserDataCache.class, String.class, DataValue.class);
		record.setAccessible(true);
		ReflectiveAccess.invoke(record, null, new Object[]{cache, "Points", prediction});
		var dataManager = plugin.getUserManager().getDataManager();
		doAnswer(invocation -> {
			assertFalse(values.containsKey("Points"));
			assertSame(dailyTotal, values.get("DailyTotal"));
			assertFalse(Thread.holdsLock(cache), "cache retirement must not inherit the legacy cache monitor");
			return null;
		}).when(dataManager).removeCache(any(UUID.class), org.mockito.ArgumentMatchers.isNull());
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getCost()).thenReturn(10);
		when(item.getLimit()).thenReturn(0);

		assertEquals(VoteShopPurchaseResult.SUCCESS,
				VoteShopPurchaseServiceAccess.debitSharedMysql(new VoteShopPurchaseService(plugin, null), user, item));

		verify(cache, never()).dump();
		verify(dataManager).removeCache(any(UUID.class), org.mockito.ArgumentMatchers.isNull());
	}

	@Test
	void sharedMysqlDebitClosesItsConnectionBeforeRefreshingTheCache() throws Exception {
		MySQL table = mock(MySQL.class);
		com.bencodez.simpleapi.sql.mysql.MySQL sql = mock(com.bencodez.simpleapi.sql.mysql.MySQL.class,
				org.mockito.Mockito.RETURNS_DEEP_STUBS);
		Connection connection = mock(Connection.class);
		PreparedStatement statement = mock(PreparedStatement.class);
		UserDataCache cache = mock(UserDataCache.class);
		when(table.getTableName()).thenReturn("VotingPlugin_Users");
		when(table.qi(anyString())).thenAnswer(invocation -> "`" + invocation.getArgument(0) + "`");
		when(table.getMysql()).thenReturn(sql);
		when(sql.getConnectionManager().getConnection()).thenReturn(connection);
		when(connection.prepareStatement(anyString())).thenReturn(statement);
		when(statement.executeUpdate()).thenReturn(1);
		VotingPluginMain plugin = sharedMysqlPlugin(table);
		VotingPluginUser user = purchaseUser();
		UUID userUuid = UUID.fromString(user.getUUID());
		HashMap<String, DataValue> cachedValues = new HashMap<>();
		cachedValues.put("Points", mock(DataValue.class));
		when(plugin.getUserManager().getDataManager().getUserDataCache()).thenReturn(
				new java.util.concurrent.ConcurrentHashMap<>(java.util.Map.of(userUuid, cache)));
		when(cache.getCache()).thenReturn(cachedValues);
		stubSnapshotInvalidation(cache, cachedValues);
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getCost()).thenReturn(10);
		when(item.getLimit()).thenReturn(0);

		assertEquals(VoteShopPurchaseResult.SUCCESS,
				VoteShopPurchaseServiceAccess.debitSharedMysql(new VoteShopPurchaseService(plugin, null), user, item));

		InOrder closeBeforeRefresh = inOrder(connection, cache);
		closeBeforeRefresh.verify(connection).close();
		closeBeforeRefresh.verify(cache).invalidateStorageSnapshot(org.mockito.ArgumentMatchers.any(String[].class));
		assertFalse(cachedValues.containsKey("Points"));
		verify(cache, never()).addChange(any(), org.mockito.ArgumentMatchers.anyBoolean());
	}

	@Test
	void sharedMysqlFailureReleasesDebitConnectionBeforeClassifyingTheLimit() throws Exception {
		MySQL table = mock(MySQL.class);
		com.bencodez.simpleapi.sql.mysql.MySQL sql = mock(com.bencodez.simpleapi.sql.mysql.MySQL.class,
				org.mockito.Mockito.RETURNS_DEEP_STUBS);
		Connection connection = mock(Connection.class);
		PreparedStatement statement = mock(PreparedStatement.class);
		when(table.getTableName()).thenReturn("VotingPlugin_Users");
		when(table.qi(anyString())).thenAnswer(invocation -> "`" + invocation.getArgument(0) + "`");
		when(table.getMysql()).thenReturn(sql);
		when(sql.getConnectionManager().getConnection()).thenReturn(connection);
		when(connection.prepareStatement(anyString())).thenReturn(statement);
		when(statement.executeUpdate()).thenReturn(0);
		VotingPluginUser user = purchaseUser();
		UserData data = mock(UserData.class);
		when(user.getUserData()).thenReturn(data);
		when(data.getInt("VoteShopLimitdaily", UserDataFetchMode.NO_CACHE)).thenReturn(1);
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getCost()).thenReturn(10);
		when(item.getLimit()).thenReturn(1);
		when(item.getIdentifier()).thenReturn("daily");

		assertEquals(VoteShopPurchaseResult.LIMIT_REACHED,
				VoteShopPurchaseServiceAccess.debitSharedMysql(new VoteShopPurchaseService(sharedMysqlPlugin(table), null), user, item));

		InOrder closeThenClassify = inOrder(connection, data);
		closeThenClassify.verify(connection).close();
		closeThenClassify.verify(data).getInt("VoteShopLimitdaily", UserDataFetchMode.NO_CACHE);
	}

	@Test
	void perServerMysqlUnlimitedPurchaseQueuesJournalReservationOffCallingThread() throws Exception {
		MySQL table = mock(MySQL.class);
		com.bencodez.simpleapi.sql.mysql.MySQL sql = mock(com.bencodez.simpleapi.sql.mysql.MySQL.class,
				org.mockito.Mockito.RETURNS_DEEP_STUBS);
		VotingPluginMain plugin = sharedMysqlPlugin(table);
		when(plugin.getBungeeSettings().isPerServerPoints()).thenReturn(true);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(table.getMysql()).thenReturn(sql);
		VoteShopDefinition definition = mock(VoteShopDefinition.class);
		when(definition.isEnabled()).thenReturn(true);
		when(definition.getTitle()).thenReturn("Vote Shop");
		VotingPluginUser user = purchaseUser();
		when(user.getPoints()).thenReturn(0);
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getCost()).thenReturn(10);
		when(item.getLimit()).thenReturn(0);

		new VoteShopPurchaseService(plugin, definition).purchase(mock(org.bukkit.entity.Player.class), user, item,
				result -> { });

		verify(persistenceExecutor).execute(any(Runnable.class));
		verify(sql.getConnectionManager(), never()).getConnection();
		verify(user, never()).removePoints(org.mockito.ArgumentMatchers.anyInt(),
				org.mockito.ArgumentMatchers.anyBoolean());
	}

	@Test
	void sharedMysqlReservationDatabaseFailureReportsFailed() throws Exception {
		MySQL table = mock(MySQL.class);
		com.bencodez.simpleapi.sql.mysql.MySQL sql = mock(com.bencodez.simpleapi.sql.mysql.MySQL.class,
				org.mockito.Mockito.RETURNS_DEEP_STUBS);
		when(table.getTableName()).thenReturn("VotingPlugin_Users");
		when(table.getMysql()).thenReturn(sql);
		when(sql.getConnectionManager().getConnection()).thenReturn(null);
		VotingPluginMain plugin = sharedMysqlPlugin(table);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		UUID uuid = UUID.fromString("00000000-0000-0000-0000-000000000001");
		UserDataCache recreatedCache = mock(UserDataCache.class);
		HashMap<String, DataValue> recreatedValues = new HashMap<>();
		recreatedValues.put("Points", mock(DataValue.class));
		recreatedValues.put("VoteShopLimititem", mock(DataValue.class));
		recreatedValues.put("DailyTotal", mock(DataValue.class));
		when(recreatedCache.getCache()).thenReturn(recreatedValues);
		stubSnapshotInvalidation(recreatedCache, recreatedValues);
		when(plugin.getUserManager().getDataManager().getUserDataCache()).thenReturn(
				new java.util.concurrent.ConcurrentHashMap<>(java.util.Map.of(uuid, recreatedCache)));
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		doAnswer(invocation -> {
			invocation.getArgument(1, Runnable.class).run();
			return null;
		}).when(scheduler).runTask(eq(plugin), any(Runnable.class), eq(player));
		VoteShopDefinition definition = mock(VoteShopDefinition.class);
		when(definition.isEnabled()).thenReturn(true);
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getPermission()).thenReturn("");
		when(item.getLimit()).thenReturn(1);
		when(item.getIdentifier()).thenReturn("item");
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();

		new VoteShopPurchaseService(plugin, definition).purchase(player, purchaseUser(), item, result::set);
		ArgumentCaptor<Runnable> databaseWork = ArgumentCaptor.forClass(Runnable.class);
		verify(persistenceExecutor).execute(databaseWork.capture());
		databaseWork.getValue().run();

		assertEquals(VoteShopPurchaseResult.FAILED, result.get());
		assertFalse(recreatedValues.containsKey("Points"));
		assertFalse(recreatedValues.containsKey("VoteShopLimititem"));
		assertTrue(recreatedValues.containsKey("DailyTotal"));
		verify(plugin.getRewardHandler(), never()).giveReward(any(), any(), any(), any());
	}

	@Test
	void legacySharedMysqlPurchaseReportsPendingUntilDebitCompletes() {
		MySQL table = mock(MySQL.class);
		VotingPluginMain plugin = sharedMysqlPlugin(table);
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		VoteShopDefinition definition = mock(VoteShopDefinition.class);
		when(definition.isEnabled()).thenReturn(true);
		VoteShopItem item = mock(VoteShopItem.class);

		VoteShopPurchaseResult result = new VoteShopPurchaseService(plugin, definition)
				.purchase(mock(org.bukkit.entity.Player.class), purchaseUser(), item);

		assertEquals(VoteShopPurchaseResult.PENDING, result);
		verify(persistenceExecutor).execute(any(Runnable.class));
	}

	@Test
	void sharedPurchaseKeepsRewardConfigurationFromBeforeShopReload() throws Exception {
		MySQL table = mock(MySQL.class);
		com.bencodez.simpleapi.sql.mysql.MySQL sql = mock(com.bencodez.simpleapi.sql.mysql.MySQL.class,
				org.mockito.Mockito.RETURNS_DEEP_STUBS);
		Connection schemaConnection = mock(Connection.class);
		Connection pendingConnection = mock(Connection.class);
		Connection compensatingConnection = mock(Connection.class);
		Connection cleanupConnection = mock(Connection.class);
		Connection reserveConnection = mock(Connection.class);
		Connection claimConnection = mock(Connection.class);
		Connection completeConnection = mock(Connection.class);
		PreparedStatement schema = mock(PreparedStatement.class);
		PreparedStatement schemaGeneration = mock(PreparedStatement.class);
		PreparedStatement schemaGenerationExpiry = mock(PreparedStatement.class);
		PreparedStatement schemaIndex = mock(PreparedStatement.class);
		PreparedStatement pending = mock(PreparedStatement.class);
		PreparedStatement compensating = mock(PreparedStatement.class);
		PreparedStatement cleanupSelect = mock(PreparedStatement.class);
		PreparedStatement cleanupDelete = mock(PreparedStatement.class);
		PreparedStatement reserve = mock(PreparedStatement.class);
		PreparedStatement debit = mock(PreparedStatement.class);
		PreparedStatement claim = mock(PreparedStatement.class);
		PreparedStatement completeSelect = mock(PreparedStatement.class);
		PreparedStatement completeUpdate = mock(PreparedStatement.class);
		ResultSet noPendingRows = emptyRows();
		ResultSet noCompensatingRows = emptyRows();
		ResultSet noTerminalRows = emptyRows();
		ResultSet hookStartedPurchase = purchaseRow("HOOK_STARTED", "Points", null, 10);
		when(table.getTableName()).thenReturn("VotingPlugin_Users");
		when(table.qi(anyString())).thenAnswer(invocation -> "`" + invocation.getArgument(0) + "`");
		when(table.getMysql()).thenReturn(sql);
		when(sql.getConnectionManager().getConnection()).thenReturn(schemaConnection, reserveConnection,
				claimConnection, completeConnection);
		when(schemaConnection.prepareStatement(anyString())).thenReturn(schema, schemaGeneration,
				schemaGenerationExpiry, schemaIndex);
		when(pendingConnection.prepareStatement(anyString())).thenReturn(pending);
		when(pending.executeQuery()).thenReturn(noPendingRows);
		when(compensatingConnection.prepareStatement(anyString())).thenReturn(compensating);
		when(compensating.executeQuery()).thenReturn(noCompensatingRows);
		when(cleanupConnection.prepareStatement(anyString())).thenReturn(cleanupSelect, cleanupDelete);
		when(cleanupSelect.executeQuery()).thenReturn(noTerminalRows);
		when(reserveConnection.prepareStatement(anyString())).thenReturn(reserve, debit);
		when(debit.executeUpdate()).thenReturn(1);
		AtomicReference<String> claimThread = new AtomicReference<>();
		when(claimConnection.prepareStatement(anyString())).thenAnswer(invocation -> {
			claimThread.set(Thread.currentThread().getName());
			return claim;
		});
		when(claim.executeUpdate()).thenReturn(1);
		when(completeConnection.prepareStatement(anyString())).thenReturn(completeSelect, completeUpdate);
		when(completeSelect.executeQuery()).thenReturn(hookStartedPurchase);
		when(completeUpdate.executeUpdate()).thenReturn(1);
		VotingPluginMain plugin = sharedMysqlPlugin(table);
		when(plugin.isEnabled()).thenReturn(true);
		RewardHandler rewardHandler = mock(RewardHandler.class);
		when(plugin.getRewardHandler()).thenReturn(rewardHandler);
		when(rewardHandler.giveRewardAsync(any(), any(FileConfiguration.class), anyString(), any()))
				.thenReturn(CompletableFuture.completedFuture(null));
		ScheduledExecutorService persistenceExecutor = mock(ScheduledExecutorService.class);
		when(plugin.getTimer()).thenReturn(persistenceExecutor);
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		com.bencodez.simpleapi.folialib.FoliaLib folia = mock(com.bencodez.simpleapi.folialib.FoliaLib.class);
		com.bencodez.simpleapi.folialib.impl.PlatformScheduler entityScheduler =
				mock(com.bencodez.simpleapi.folialib.impl.PlatformScheduler.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		AtomicReference<Runnable> claimWork = new AtomicReference<>();
		doAnswer(invocation -> {
			claimWork.set(invocation.getArgument(1, Runnable.class));
			return null;
		}).when(scheduler).runTaskAsynchronously(eq(plugin), any(Runnable.class));
		when(scheduler.getFoliaLib()).thenReturn(folia);
		when(folia.getImpl()).thenReturn(entityScheduler);
		when(entityScheduler.runAtEntityWithFallback(any(), any(), any(Runnable.class)))
				.thenReturn(EntityTaskResultTestCompat.success());
		VoteShopDefinition definition = mock(VoteShopDefinition.class);
		when(definition.isEnabled()).thenReturn(true);
		when(definition.getTitle()).thenReturn("Vote Shop");
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getCost()).thenReturn(10);
		when(item.getLimit()).thenReturn(0);
		when(item.getIdentifier()).thenReturn("old-item");
		when(item.getIdentifierName()).thenReturn("Old item");
		when(item.getRewardsPath()).thenReturn("Shop.old-item.Rewards");
		when(item.getPurchaseMessage()).thenReturn("");
		VotingPluginUser user = purchaseUser();
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		doAnswer(invocation -> {
			invocation.getArgument(1, Runnable.class).run();
			return null;
		}).when(scheduler).runTask(eq(plugin), any(Runnable.class), eq(player));
		FileConfiguration oldShopData = mock(FileConfiguration.class);
		FileConfiguration reloadedShopData = mock(FileConfiguration.class);
		when(plugin.getShopFile().getData()).thenReturn(oldShopData, reloadedShopData);
		org.bukkit.plugin.PluginManager pluginManager = mock(org.bukkit.plugin.PluginManager.class);
		AtomicReference<VoteShopPurchaseResult> result = new AtomicReference<>();

		try (org.mockito.MockedStatic<org.bukkit.Bukkit> bukkit = org.mockito.Mockito.mockStatic(org.bukkit.Bukkit.class)) {
			bukkit.when(org.bukkit.Bukkit::getPluginManager).thenReturn(pluginManager);
			new VoteShopPurchaseService(plugin, definition).purchase(player, user, item, result::set);
			ArgumentCaptor<Runnable> work = ArgumentCaptor.forClass(Runnable.class);
			verify(persistenceExecutor).execute(work.capture());
			// Simulate a reload replacing ShopFile's active configuration before the
			// delayed database/entity work gets to the reward executor.
			ExecutorService worker = Executors.newSingleThreadExecutor();
			Future<?> purchase = worker.submit(work.getValue());
			@SuppressWarnings("rawtypes")
			ArgumentCaptor<java.util.function.Consumer> rewardCallback = ArgumentCaptor.forClass(java.util.function.Consumer.class);
			verify(entityScheduler, org.mockito.Mockito.timeout(1000)).runAtEntityWithFallback(any(),
				rewardCallback.capture(), any(Runnable.class));
			// A stopped JVM at this point must leave the durable row PENDING: the
			// scheduler has accepted the reward callback but has not yet run it.
			verify(claimConnection, never()).prepareStatement(anyString());
			rewardCallback.getValue().accept(null);
			assertNotNull(claimWork.get(), "the entity gate must hand JDBC work to the async scheduler");
			verify(claimConnection, never()).prepareStatement(anyString());
			Thread claimWorker = new Thread(claimWork.get(), "vote-shop-claim-worker");
			claimWorker.start();
			claimWorker.join(1000);
			assertFalse(claimWorker.isAlive());
			InOrder callbackBeforeClaim = inOrder(entityScheduler, claimConnection);
			callbackBeforeClaim.verify(entityScheduler).runAtEntityWithFallback(any(), any(), any(Runnable.class));
			callbackBeforeClaim.verify(claimConnection).prepareStatement(anyString());
			verify(completeConnection, never()).prepareStatement(anyString());
			purchase.get(5, TimeUnit.SECONDS);
			@SuppressWarnings("rawtypes")
			ArgumentCaptor<java.util.function.Consumer> entityCallbacks =
					ArgumentCaptor.forClass(java.util.function.Consumer.class);
			verify(entityScheduler, times(2)).runAtEntityWithFallback(any(), entityCallbacks.capture(), any(Runnable.class));
			entityCallbacks.getAllValues().get(1).accept(null);
			verify(entityScheduler, times(3)).runAtEntityWithFallback(any(), entityCallbacks.capture(), any(Runnable.class));
			entityCallbacks.getValue().accept(null);
			ArgumentCaptor<Runnable> scheduledWork = ArgumentCaptor.forClass(Runnable.class);
			verify(persistenceExecutor, times(2)).execute(scheduledWork.capture());
			scheduledWork.getAllValues().get(1).run();
			worker.shutdownNow();
		}

		assertEquals(VoteShopPurchaseResult.SUCCESS, result.get());
		assertEquals("vote-shop-claim-worker", claimThread.get(), "the entity callback must not perform JDBC");
		verify(rewardHandler).giveRewardAsync(eq(user), eq(oldShopData), eq("Shop.old-item.Rewards"), any());
		verify(rewardHandler, never()).giveRewardAsync(eq(user), eq(reloadedShopData), anyString(), any());
	}

	@Test
	void sharedMysqlConditionAllowsOnlyOneBackendDebit() throws Exception {
		AtomicInteger sharedBalance = new AtomicInteger(10);
		CountDownLatch bothBackendsInsideUpdate = new CountDownLatch(2);
		MySQL table = mock(MySQL.class);
		com.bencodez.simpleapi.sql.mysql.MySQL sql = mock(com.bencodez.simpleapi.sql.mysql.MySQL.class,
				org.mockito.Mockito.RETURNS_DEEP_STUBS);
		when(table.getTableName()).thenReturn("VotingPlugin_Users");
		when(table.qi(anyString())).thenAnswer(invocation -> "`" + invocation.getArgument(0) + "`");
		when(table.getMysql()).thenReturn(sql);

		Connection firstConnection = mock(Connection.class);
		Connection secondConnection = mock(Connection.class);
		PreparedStatement firstStatement = conditionalDebitStatement(sharedBalance, bothBackendsInsideUpdate);
		PreparedStatement secondStatement = conditionalDebitStatement(sharedBalance, bothBackendsInsideUpdate);
		when(firstConnection.prepareStatement(anyString())).thenReturn(firstStatement);
		when(secondConnection.prepareStatement(anyString())).thenReturn(secondStatement);
		when(sql.getConnectionManager().getConnection()).thenReturn(firstConnection, secondConnection);

		VoteShopPurchaseService first = new VoteShopPurchaseService(sharedMysqlPlugin(table), null);
		VoteShopPurchaseService second = new VoteShopPurchaseService(sharedMysqlPlugin(table), null);
		VotingPluginUser firstUser = purchaseUser();
		VotingPluginUser secondUser = purchaseUser();
		VoteShopItem item = mock(VoteShopItem.class);
		when(item.getCost()).thenReturn(10);
		when(item.getLimit()).thenReturn(0);

		ExecutorService executor = Executors.newFixedThreadPool(2);
		try {
			Future<VoteShopPurchaseResult> firstResult = executor.submit(() -> VoteShopPurchaseServiceAccess.debitSharedMysql(first, firstUser, item));
			Future<VoteShopPurchaseResult> secondResult = executor.submit(() -> VoteShopPurchaseServiceAccess.debitSharedMysql(second, secondUser, item));
			VoteShopPurchaseResult one = firstResult.get(5, TimeUnit.SECONDS);
			VoteShopPurchaseResult two = secondResult.get(5, TimeUnit.SECONDS);
			assertTrue((one == VoteShopPurchaseResult.SUCCESS && two == VoteShopPurchaseResult.NOT_ENOUGH_POINTS)
					|| (two == VoteShopPurchaseResult.SUCCESS && one == VoteShopPurchaseResult.NOT_ENOUGH_POINTS));
			assertEquals(0, sharedBalance.get());
		} finally {
			executor.shutdownNow();
		}
	}

	private static PreparedStatement conditionalDebitStatement(AtomicInteger balance, CountDownLatch entered)
			throws Exception {
		PreparedStatement statement = mock(PreparedStatement.class);
		when(statement.executeUpdate()).thenAnswer(invocation -> {
			entered.countDown();
			entered.await(5, TimeUnit.SECONDS);
			return balance.compareAndSet(10, 0) ? 1 : 0;
		});
		return statement;
	}

	private static ResultSet emptyRows() throws Exception {
		ResultSet rows = mock(ResultSet.class);
		when(rows.next()).thenReturn(false);
		return rows;
	}

	private static ResultSet purchaseRow(String state, String pointsColumn, String limitColumn, int cost)
			throws Exception {
		ResultSet row = mock(ResultSet.class);
		when(row.next()).thenReturn(true);
		when(row.getString(1)).thenReturn(state);
		when(row.getString(2)).thenReturn("00000000-0000-0000-0000-000000000001");
		when(row.getString(3)).thenReturn(pointsColumn);
		when(row.getString(4)).thenReturn(limitColumn);
		when(row.getInt(5)).thenReturn(cost);
		return row;
	}

	private static VotingPluginMain sharedMysqlPlugin(MySQL table) {
		VotingPluginMain plugin = mock(VotingPluginMain.class, org.mockito.Mockito.RETURNS_DEEP_STUBS);
		when(plugin.getStorageType()).thenReturn(UserStorage.MYSQL);
		when(plugin.getBungeeSettings().isPerServerPoints()).thenReturn(false);
		when(plugin.getMysql()).thenReturn(table);
		return plugin;
	}

	private static VotingPluginUser purchaseUser() {
		VotingPluginUser user = mock(VotingPluginUser.class);
		when(user.getUUID()).thenReturn("00000000-0000-0000-0000-000000000001");
		when(user.getPointsPath()).thenReturn("Points");
		return user;
	}

	@Test
	void wrappersForSamePlayerShareLockAcrossServiceReloads() {
		VoteShopPurchaseService firstService = new VoteShopPurchaseService(null, null);
		VoteShopPurchaseService reloadedService = new VoteShopPurchaseService(null, null);
		String uuid = "00000000-0000-0000-0000-000000000001";
		assertSame(VoteShopPurchaseServiceAccess.purchaseLock(firstService, uuid), VoteShopPurchaseServiceAccess.purchaseLock(reloadedService, uuid));
	}

	@Test
	void debitUsesAsynchronousPersistence() {
		VoteShopPurchaseService service = new VoteShopPurchaseService(null, null);
		VotingPluginUser user = mock(VotingPluginUser.class);
		VoteShopItem item = mock(VoteShopItem.class);
		when(user.getUUID()).thenReturn("00000000-0000-0000-0000-000000000001");
		when(item.getCost()).thenReturn(10);
		when(item.getLimit()).thenReturn(0);
		when(user.removePoints(10, true)).thenReturn(true);

		assertEquals(VoteShopPurchaseResult.SUCCESS, VoteShopPurchaseServiceAccess.debitForPurchase(service, user, item));
		verify(user).removePoints(10, true);
	}

	@Test
	void concurrentWrappersCannotDebitSamePlayerTogether() throws Exception {
		VoteShopPurchaseService first = new VoteShopPurchaseService(null, null);
		VoteShopPurchaseService second = new VoteShopPurchaseService(null, null);
		VotingPluginUser user = mock(VotingPluginUser.class);
		VoteShopItem item = mock(VoteShopItem.class);
		when(user.getUUID()).thenReturn("00000000-0000-0000-0000-000000000001");
		when(item.getCost()).thenReturn(10);
		when(item.getLimit()).thenReturn(0);
		CountDownLatch firstInsideDebit = new CountDownLatch(1);
		CountDownLatch releaseFirst = new CountDownLatch(1);
		AtomicInteger calls = new AtomicInteger();
		when(user.removePoints(10, true)).thenAnswer(invocation -> {
			if (calls.incrementAndGet() == 1) {
				firstInsideDebit.countDown();
				releaseFirst.await(5, TimeUnit.SECONDS);
				return true;
			}
			return false;
		});
		ExecutorService executor = Executors.newFixedThreadPool(2);
		try {
			Future<VoteShopPurchaseResult> one = executor.submit(() -> VoteShopPurchaseServiceAccess.debitForPurchase(first, user, item));
			assertEquals(true, firstInsideDebit.await(5, TimeUnit.SECONDS));
			AtomicReference<Thread> secondThread = new AtomicReference<>();
			Future<VoteShopPurchaseResult> two = executor.submit(() -> {
				secondThread.set(Thread.currentThread());
				return VoteShopPurchaseServiceAccess.debitForPurchase(second, user, item);
			});
			long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(5);
			while (System.nanoTime() < deadline
					&& (secondThread.get() == null || secondThread.get().getState() != Thread.State.BLOCKED)
					&& !two.isDone()) {
				Thread.onSpinWait();
			}
			assertTrue(secondThread.get() != null && secondThread.get().getState() == Thread.State.BLOCKED,
					"the second debit did not block on the shared purchase lock");
			assertEquals(1, calls.get());
			releaseFirst.countDown();
			assertEquals(VoteShopPurchaseResult.SUCCESS, one.get(5, TimeUnit.SECONDS));
			assertEquals(VoteShopPurchaseResult.NOT_ENOUGH_POINTS, two.get(5, TimeUnit.SECONDS));
			verify(user, times(2)).removePoints(10, true);
		} finally {
			releaseFirst.countDown();
			executor.shutdownNow();
		}
	}
}
