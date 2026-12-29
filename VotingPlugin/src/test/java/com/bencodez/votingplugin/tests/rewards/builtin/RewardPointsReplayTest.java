package com.bencodez.votingplugin.tests.rewards.builtin;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.RETURNS_DEEP_STUBS;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.io.File;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.concurrent.CompletionStage;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Consumer;
import java.util.logging.Level;
import java.util.logging.Logger;

import org.bukkit.Bukkit;
import org.bukkit.GameMode;
import org.bukkit.Server;
import org.bukkit.configuration.ConfigurationSection;
import org.bukkit.configuration.file.YamlConfiguration;
import org.bukkit.entity.Player;
import org.bukkit.event.Event;
import org.bukkit.metadata.MetadataValue;
import org.bukkit.plugin.PluginManager;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;

import com.bencodez.advancedcore.AdvancedCoreConfigOptions;
import com.bencodez.advancedcore.AdvancedCorePlugin;
import com.bencodez.advancedcore.api.misc.MiscUtils;
import com.bencodez.advancedcore.api.rewards.Reward;
import com.bencodez.advancedcore.api.rewards.RewardFileData;
import com.bencodez.advancedcore.api.rewards.RewardHandler;
import com.bencodez.advancedcore.api.rewards.RewardOptions;
import com.bencodez.advancedcore.api.rewards.builtin.requirements.RequirementChance;
import com.bencodez.advancedcore.api.rewards.injected.RewardInject;
import com.bencodez.advancedcore.api.user.AdvancedCoreUser;
import com.bencodez.advancedcore.api.user.UserData;
import com.bencodez.advancedcore.api.user.UserDataFetchMode;
import com.bencodez.advancedcore.api.user.UserStorage;
import com.bencodez.simpleapi.array.ArrayUtils;
import com.bencodez.simpleapi.scheduler.BukkitScheduler;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.events.PlayerReceivePointsEvent;
import com.bencodez.votingplugin.rewards.builtin.RewardPoints;
import com.bencodez.votingplugin.tests.support.ReflectiveAccess;
import com.bencodez.votingplugin.user.VotingPluginUser;

/**
 * Drives the real AdvancedCore reward chain and stored queues with the real
 * Points reward. The plugin manager enforces Bukkit's rule that an event's
 * async flag must match the calling thread, as Spigot, Paper and Folia do.
 */
class RewardPointsReplayTest {
	@TempDir
	File directory;

	@Test
	void everySiteRewardGivesPointsAndTheEffectsAfterThem() throws Exception {
		try (Fixture fixture = new Fixture()) {
			fixture.config.set("EverySiteReward.Points", 5);
			fixture.config.set("EverySiteReward.Chance", 50);

			await(fixture.handler.giveRewardAsync(fixture.user, fixture.config, "EverySiteReward",
					new RewardOptions().setOnline(true).setCheckTimed(false)));

			fixture.assertDeliveredOnce();
		}
	}

	@Test
	void sqlitePointsWaitForOrderedStorageAfterOfflineClaimRetiresCache() throws Exception {
		try (Fixture fixture = new Fixture()) {
			var work = new java.util.ArrayDeque<Runnable>();
			var timer = fixture.plugin.getUserManager().getDataManager().getTimer();
			doAnswer(call -> work.add(call.getArgument(0))).when(timer).execute(any());
			// An earlier mutation has been admitted, but there is no usable owner-thread snapshot.
			work.add(() -> fixture.points.set(7));
			fixture.serverThread = true;
			fixture.receiveHook = event -> assertTrue(fixture.serverThread);
			var result = fixture.user.addPointsStorageAwareAsync(5).toCompletableFuture();
			assertFalse(result.isDone());
			assertEquals(0, fixture.points.get());
			fixture.run(work.remove(), false);
			assertFalse(result.isDone());
			fixture.run(work.remove(), false);
			assertEquals(12, result.join());
			assertEquals(12, fixture.points.get());
			assertTrue(work.isEmpty());
		}
	}

	@Test
	void cancelledSqlitePointsReadOnlyOnWorkerAndRejectedWorkerCannotCredit() {
		try (Fixture fixture = new Fixture()) {
			fixture.serverThread = true;
			fixture.points.set(9);
			fixture.receiveHook = event -> event.setCancelled(true);
			assertEquals(9, fixture.user.addPointsStorageAwareAsync(5).toCompletableFuture().join());
			fixture.receiveHook = event -> {};
			var timer = fixture.plugin.getUserManager().getDataManager().getTimer();
			org.mockito.Mockito.doThrow(new java.util.concurrent.RejectedExecutionException())
					.when(timer).execute(any());
			assertTrue(fixture.user.addPointsStorageAwareAsync(5).toCompletableFuture().isCompletedExceptionally());
			assertEquals(9, fixture.points.get());
		}
	}

	@Test
	void offlineQueueGivesPointsOnce() throws Exception {
		try (Fixture fixture = new Fixture()) {
			fixture.queueOffline();
			await(fixture.user.checkOfflineRewardsAsync());
			fixture.assertDeliveredOnce();

			await(fixture.user.checkOfflineRewardsAsync());
			fixture.assertDeliveredOnce();
		}
	}

	@Test
	void timedQueueGivesPointsOnce() {
		try (Fixture fixture = new Fixture()) {
			fixture.queueTimed();
			fixture.user.checkDelayedTimedRewards();
			fixture.assertDeliveredOnce();

			fixture.user.checkDelayedTimedRewards();
			fixture.assertDeliveredOnce();
		}
	}

	@Test
	void nestedRewardGivesPointsOnce() throws Exception {
		try (Fixture fixture = new Fixture()) {
			Reward child = fixture.reward("NestedPoints");
			child.getConfig().getConfigData().set("Points", 5);
			Reward parent = fixture.reward("Parent");
			fixture.nest(parent, child);
			fixture.user.addOfflineRewards(parent, new HashMap<>(), new RewardOptions().setCheckTimed(false));

			await(fixture.user.checkOfflineRewardsAsync());

			assertEquals(5, fixture.points.get());
			assertEquals(2, fixture.before.get(), "once for the parent, once for the child");
			assertEquals(2, fixture.after.get(), "once for the parent, once for the child");
			assertTrue(fixture.stored("OfflineRewards").isEmpty());
		}
	}

	@Test
	void offlineFailureKeepsTheRewardAndOnlyTheRemainderIsRetried() throws Exception {
		failThenRecover(false, false);
	}

	@Test
	void offlineRewardKeptByAFailedAttemptIsFinishedAfterARestart() throws Exception {
		failThenRecover(false, true);
	}

	@Test
	void timedFailureKeepsTheRewardAndOnlyTheRemainderIsRetried() throws Exception {
		failThenRecover(true, false);
	}

	@Test
	void timedRewardKeptByAFailedAttemptIsFinishedAfterARestart() throws Exception {
		failThenRecover(true, true);
	}

	/** The first attempt stops at Points exactly where the thread mismatch used to stop it. */
	private void failThenRecover(boolean timed, boolean restart) throws Exception {
		try (Fixture fixture = new Fixture()) {
			// AdvancedCore owns and tests keeping a won chance across a failed attempt.
			fixture.reward.getConfig().getConfigData().set("Chance", null);
			fixture.rolls.set(1);
			IllegalStateException original = new IllegalStateException("receive hook failed");
			fixture.receiveHook = event -> { throw original; };
			if (timed) {
				fixture.queueTimed();
				fixture.user.checkDelayedTimedRewards();
			} else {
				fixture.queueOffline();
				await(fixture.user.checkOfflineRewardsAsync());
			}
			ArgumentCaptor<Throwable> logged = ArgumentCaptor.forClass(Throwable.class);
			verify(fixture.logger, atLeastOnce()).log(any(Level.class), anyString(), logged.capture());
			assertSame(original, rootCause(logged.getValue()), "the original exception must be logged");
			assertEquals(1, fixture.before.get());
			assertEquals(0, fixture.points.get());
			assertEquals(0, fixture.after.get());
			assertFalse(fixture.stored(timed ? "TimedRewards" : "OfflineRewards").isEmpty(),
					"an unfinished reward must stay queued");

			fixture.receiveHook = event -> { };
			if (restart) fixture.restart();
			if (timed) {
				HashMap<String, Long> due = fixture.user.getTimedRewards(); // Skip the retry delay.
				due.replaceAll((entry, time) -> System.currentTimeMillis() - 1_000);
				fixture.user.setTimedRewards(due);
				fixture.user.checkDelayedTimedRewards();
			} else {
				await(fixture.user.checkOfflineRewardsAsync());
			}

			fixture.assertDeliveredOnce();
		}
	}

	private static void await(CompletionStage<Void> stage) throws Exception {
		stage.toCompletableFuture().get(5, TimeUnit.SECONDS);
	}

	private static Throwable rootCause(Throwable failure) {
		while (failure.getCause() != null) failure = failure.getCause();
		return failure;
	}

	private final class Fixture implements AutoCloseable {
		final VotingPluginMain plugin = mock(VotingPluginMain.class, RETURNS_DEEP_STUBS);
		final Logger logger = mock(Logger.class);
		final UserData data = mock(UserData.class);
		final HashMap<String, ArrayList<String>> persisted = new HashMap<>();
		final YamlConfiguration config = new YamlConfiguration();
		final Player player = mock(Player.class);
		final UUID id = UUID.randomUUID();
		final HashMap<org.bukkit.plugin.Plugin, MetadataValue> login = new HashMap<>();
		final AtomicInteger before = new AtomicInteger(), after = new AtomicInteger(), points = new AtomicInteger();
		final AtomicInteger rolls = new AtomicInteger();
		final MockedStatic<Bukkit> bukkit = mockStatic(Bukkit.class);
		final MockedStatic<MiscUtils> misc = mockStatic(MiscUtils.class, CALLS_REAL_METHODS);
		Consumer<PlayerReceivePointsEvent> receiveHook = event -> { };
		boolean serverThread;
		RewardHandler handler;
		VotingPluginUser user;
		Reward reward;

		Fixture() {
			bukkit.when(Bukkit::getServer).thenReturn(mock(Server.class));
			bukkit.when(Bukkit::isPrimaryThread).thenAnswer(call -> serverThread);
			PluginManager events = mock(PluginManager.class);
			bukkit.when(Bukkit::getPluginManager).thenReturn(events);
			doAnswer(call -> {
				Event event = call.getArgument(0);
				if (event.isAsynchronous() == serverThread) {
					throw new IllegalStateException(event.getEventName() + " cannot be triggered "
							+ (serverThread ? "asynchronously from primary server thread."
									: "synchronously from another thread."));
				}
				if (event instanceof PlayerReceivePointsEvent) receiveHook.accept((PlayerReceivePointsEvent) event);
				return null;
			}).when(events).callEvent(any(Event.class));

			MiscUtils random = mock(MiscUtils.class, CALLS_REAL_METHODS);
			misc.when(MiscUtils::getInstance).thenReturn(random);
			// Only the first roll wins, so a second roll would lose the reward.
			doAnswer(call -> rolls.incrementAndGet() == 1).when(random).checkChance(50, 100);

			when(plugin.isEnabled()).thenReturn(true);
			when(plugin.getDataFolder()).thenReturn(directory);
			when(plugin.getLogger()).thenReturn(logger);
			when(plugin.getStorageType()).thenReturn(UserStorage.SQLITE);
			AdvancedCoreConfigOptions options = mock(AdvancedCoreConfigOptions.class);
			when(options.isProcessRewards()).thenReturn(true);
			when(options.isOnlineMode()).thenReturn(true);
			when(options.getFormatRewardTimeFormat()).thenReturn("yyyy-MM-dd");
			var yaml = mock(com.bencodez.simpleapi.file.YMLConfig.class);
			when(yaml.getData()).thenReturn(new YamlConfiguration());
			when(options.getYmlConfig()).thenReturn(yaml);
			when(plugin.getOptions()).thenReturn(options);
			when(plugin.getUserManager().getOfflineRewardsPath()).thenReturn("OfflineRewards");

			when(data.getStringList(anyString(), eq(UserDataFetchMode.DEFAULT)))
					.thenAnswer(call -> new ArrayList<>(stored(call.getArgument(0))));
			doAnswer(call -> persisted.put(call.getArgument(0), new ArrayList<>(call.getArgument(1))))
					.when(data).setStringList(anyString(), any());
			doAnswer(call -> persisted.put(call.getArgument(0), new ArrayList<>(call.getArgument(1))))
					.when(data).setStringList(anyString(), any(), anyBoolean());

			BukkitScheduler scheduler = mock(BukkitScheduler.class);
			when(plugin.getBukkitScheduler()).thenReturn(scheduler);
			doAnswer(call -> run(call.getArgument(1), true))
					.when(scheduler).executeOrScheduleSync(eq(plugin), any(Runnable.class));
			doAnswer(call -> run(call.getArgument(1), true))
					.when(scheduler).executeOrScheduleSync(eq(plugin), any(Runnable.class), any(Player.class));
			doAnswer(call -> run(call.getArgument(1), true))
					.when(scheduler).runTask(eq(plugin), any(Runnable.class), any(Player.class));
			doAnswer(call -> run(call.getArgument(1), false))
					.when(scheduler).runTaskAsynchronously(eq(plugin), any(Runnable.class));
			ScheduledExecutorService timer = mock(ScheduledExecutorService.class);
			when(plugin.getTimer()).thenReturn(timer);
			when(plugin.getUserManager().getDataManager().getTimer()).thenReturn(timer);
			doAnswer(call -> run(call.getArgument(0), false)).when(timer).execute(any());

			when(player.getUniqueId()).thenReturn(id);
			when(player.isOnline()).thenReturn(true);
			when(player.getGameMode()).thenReturn(GameMode.SURVIVAL);
			when(player.getMetadata(anyString())).thenAnswer(call -> List.copyOf(login.values()));
			doAnswer(call -> login.put(call.<MetadataValue>getArgument(1).getOwningPlugin(), call.getArgument(1)))
					.when(player).setMetadata(anyString(), any(MetadataValue.class));
			doAnswer(call -> login.remove(call.getArgument(1))).when(player).removeMetadata(anyString(), any());

			AdvancedCorePlugin.setInstance(plugin);
			start();
			reward = reward("QueuedPoints");
			reward.getConfig().getConfigData().set("Points", 5);
			reward.getConfig().getConfigData().set("Chance", 50);
			handler.getRewardEligibility().signalLogin(user, player).toCompletableFuture().join();
		}

		private Object run(Runnable task, boolean onServerThread) {
			boolean previous = serverThread;
			serverThread = onServerThread;
			try {
				task.run();
			} finally {
				serverThread = previous;
			}
			return null;
		}

		/** Builds a fresh handler and user over the same stored data. */
		private void start() {
			handler = new RewardHandler(plugin);
			when(plugin.getRewardHandler()).thenReturn(handler);
			RequirementChance.register(handler, plugin);
			handler.addInjectedReward(counter("Before", before));
			handler.addInjectedReward(new RewardPoints(plugin));
			handler.addInjectedReward(counter("After", after));
			VotingPluginUser created = spy(new VotingPluginUser(plugin,
					new AdvancedCoreUser(plugin, id, "PointsPlayer")));
			created.setData(data);
			doReturn(player).when(created).getPlayer();
			doReturn(true).when(created).isOnline();
			doReturn("Points").when(created).getPointsPath();
			doAnswer(call -> {
				if (serverThread) throw new IllegalStateException("No published point snapshot on owner");
				return points.get();
			}).when(created).getPoints();
			doAnswer(call -> {
				assertFalse(serverThread, "SQLite points must be persisted on the storage worker");
				points.set(call.getArgument(0));
				return null;
			}).when(created).setPoints(anyInt(), anyBoolean());
			when(plugin.getVotingPluginUserManager().getVotingPluginUser(any(AdvancedCoreUser.class)))
					.thenReturn(created);
			user = created;
		}

		void restart() {
			List<Reward> rewards = new ArrayList<>(handler.getRewards());
			stop();
			start();
			handler.getRewards().addAll(rewards);
		}

		private void stop() {
			handler.getRewardEligibility().close();
			handler.getDelayedTimer().shutdownNow();
		}

		Reward reward(String name) {
			Reward created = new Reward(name, new YamlConfiguration()).needsRewardFile(false);
			bind(Reward.class, created);
			bind(RewardFileData.class, created.getConfig());
			handler.getRewards().add(created);
			return created;
		}

		private void bind(Class<?> owner, Object target) {
			try {
				var field = owner.getDeclaredField("plugin");
				field.setAccessible(true);
				ReflectiveAccess.set(field, target, plugin);
			} catch (ReflectiveOperationException failure) {
				throw new AssertionError(failure);
			}
		}

		void nest(Reward parent, Reward child) {
			RewardInject nested = new RewardInject("Nested") {
				@Override
				public boolean supportsAsyncRequest() {
					return true;
				}

				@Override
				public Object onRewardRequest(Reward current, AdvancedCoreUser target, ConfigurationSection section,
						HashMap<String, String> placeholders) {
					throw new AssertionError("the asynchronous chain must be used");
				}

				@Override
				public CompletionStage<Object> onRewardRequestAsync(Reward current, AdvancedCoreUser target,
						ConfigurationSection section, HashMap<String, String> placeholders) {
					if (current != parent) return java.util.concurrent.CompletableFuture.completedFuture(null);
					return child.giveRewardAsync(target, Reward.withReplayState(
							new RewardOptions().setCheckTimed(false).withPlaceHolder(placeholders),
							Reward.currentReplayState(), Reward.currentReplayKey(), "only",
							Reward.currentReplayOccurrenceId())).thenApply(ignored -> null);
				}
			};
			handler.addInjectedReward(nested.alwaysForceNoData());
		}

		private RewardInject counter(String name, AtomicInteger count) {
			return new RewardInject(name) {
				@Override
				public boolean supportsAsyncRequest() {
					return true;
				}

				@Override
				public Object onRewardRequest(Reward current, AdvancedCoreUser target, ConfigurationSection section,
						HashMap<String, String> placeholders) {
					count.incrementAndGet();
					return null;
				}
			}.alwaysForceNoData();
		}

		ArrayList<String> stored(String path) {
			return persisted.getOrDefault(path, new ArrayList<>());
		}

		void queueOffline() {
			user.addOfflineRewards(reward, new HashMap<>(), new RewardOptions().setCheckTimed(false));
		}

		void queueTimed() {
			HashMap<String, String> placeholders = new HashMap<>();
			placeholders.put("payload", "retained");
			user.setTimedRewards(new HashMap<>(Map.of(reward.getRewardName() + "%placeholders%"
					+ ArrayUtils.makeString(placeholders), System.currentTimeMillis() - 1_000)));
		}

		void assertDeliveredOnce() {
			assertEquals(1, before.get(), "completed effects must not run again");
			assertEquals(5, points.get());
			assertEquals(1, after.get(), "effects after Points must run");
			assertEquals(1, rolls.get(), "the chance must not be rolled again");
			assertTrue(stored("OfflineRewards").isEmpty());
			assertTrue(stored("TimedRewards").isEmpty());
		}

		@Override
		public void close() {
			stop();
			AdvancedCorePlugin.setInstance(null);
			misc.close();
			bukkit.close();
		}
	}
}
