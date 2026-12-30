package com.bencodez.votingplugin.tests.user;

import com.bencodez.votingplugin.user.OfflineVoteOwnerHandoffs;
import com.bencodez.votingplugin.user.OfflineVoteRewardRecoveryService;
import com.bencodez.votingplugin.user.VotingPluginUser;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.eq;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.UUID;

import com.bencodez.advancedcore.api.user.UserStorage;
import com.bencodez.advancedcore.core.user.storage.SqlUserStorage;
import com.bencodez.advancedcore.core.user.storage.sql.SqliteUserBackend;
import com.bencodez.advancedcore.core.user.storage.sql.SqlUserSchema;
import com.bencodez.advancedcore.core.user.storage.sql.SqlBackendLogger;
import com.bencodez.simpleapi.sql.Column;
import com.bencodez.simpleapi.sql.DataType;
import com.bencodez.simpleapi.sql.data.DataValueString;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionException;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.atomic.AtomicReference;

import org.junit.jupiter.api.Test;
import org.bukkit.configuration.file.YamlConfiguration;

import com.bencodez.advancedcore.api.user.AdvancedCoreUser;
import com.bencodez.advancedcore.api.user.UserData;
import com.bencodez.simpleapi.sql.data.DataValue;
import com.bencodez.advancedcore.api.rewards.RewardHandler;
import com.bencodez.advancedcore.api.rewards.RewardOptions;
import com.bencodez.votingplugin.config.SpecialRewardsConfig;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.votesites.VoteSite;
import com.bencodez.votingplugin.votesites.VoteSiteManager;

class VotingPluginUserOfflineVoteReplayTest {
	@Test
	void deniedAnySiteCompletesWithoutChangingSiteRewardSelectionOrDefaultOptions() {
		AsyncReplayFixture fixture = asyncFixture();
		org.mockito.ArgumentCaptor<RewardOptions> options = org.mockito.ArgumentCaptor.forClass(RewardOptions.class);
		CompletableFuture<Void> result = fixture.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
		verify(fixture.plugin.getRewardHandler()).giveRewardAsync(eq(fixture.user),
				org.mockito.ArgumentMatchers.any(YamlConfiguration.class), eq("AnySiteRewards"), options.capture());
		assertFalse(options.getValue().isOnline());
		assertFalse(options.getValue().isForceOffline());
		assertFalse(options.getValue().isIgnoreRequirements());
		// AdvancedCore represents a denied/cancelled reward as normal completion.
		// No command effect is fabricated here: the caller continues the site chain.
		fixture.anySiteRewards.complete(null);
		result.join();
		verify(fixture.site).giveSiteRewardsAsync(fixture.user, false, false);
		assertTrue(fixture.queued.get().isEmpty());
	}

	@Test
	void anySiteOptionsDoNotShareCountBetweenPlayersOrLaterImmediateInvocations() {
		AsyncReplayFixture first = asyncFixture();
		AsyncReplayFixture second = asyncFixture(UUID.randomUUID());
		first.queued.set(new ArrayList<>(List.of("Site1", "Site1")));
		first.user.offVoteWithCapturedTopVoterIgnoreAsync(false);
		org.mockito.ArgumentCaptor<RewardOptions> firstOptions = org.mockito.ArgumentCaptor.forClass(RewardOptions.class);
		verify(first.plugin.getRewardHandler()).giveRewardAsync(eq(first.user),
				org.mockito.ArgumentMatchers.any(YamlConfiguration.class), eq("AnySiteRewards"), firstOptions.capture());
		second.user.offVoteWithCapturedTopVoterIgnoreAsync(false);
		org.mockito.ArgumentCaptor<RewardOptions> secondOptions = org.mockito.ArgumentCaptor.forClass(RewardOptions.class);
		verify(second.plugin.getRewardHandler()).giveRewardAsync(eq(second.user),
				org.mockito.ArgumentMatchers.any(YamlConfiguration.class), eq("AnySiteRewards"), secondOptions.capture());
		assertEquals("2", firstOptions.getValue().getPlaceholders().get("votes"));
		assertEquals("1", secondOptions.getValue().getPlaceholders().get("votes"));
		first.anySiteRewards.complete(null);
		second.anySiteRewards.complete(null);
		first.user.sendVoteEffects(true);
		org.mockito.ArgumentCaptor<RewardOptions> immediate = org.mockito.ArgumentCaptor.forClass(RewardOptions.class);
		verify(first.plugin.getRewardHandler()).giveReward(eq(first.user),
				org.mockito.ArgumentMatchers.any(YamlConfiguration.class), eq("AnySiteRewards"), immediate.capture());
		assertEquals("1", immediate.getValue().getPlaceholders().get("votes"));
		assertEquals("2", firstOptions.getValue().getPlaceholders().get("votes"));
	}

	@Test
	void capturedCountExpandsOneAnySiteCommandAndWaitsBeforeCommitting149MixedVotes() {
		AsyncReplayFixture fixture = asyncFixture();
		doReturn(true).when(fixture.user).isOnline();
		ArrayList<String> captured = new ArrayList<>();
		for (int i = 0; i < 149; i++) captured.add(i % 2 == 0 ? "Site1" : "Site2");
		fixture.queued.set(captured);
		when(fixture.plugin.getVoteSiteManager().resolveVoteSite("Site2", true)).thenReturn(fixture.site);
		RewardHandler handler = fixture.plugin.getRewardHandler();
		AtomicReference<RewardOptions> options = new AtomicReference<>();
		ArrayList<String> dispatched = new ArrayList<>();
		doAnswer(call -> {
			options.set(call.getArgument(3));
			dispatched.add(com.bencodez.advancedcore.api.messages.PlaceholderUtils.replacePlaceHolder(
					"crate give %votes%", options.get().getPlaceholders()));
			return fixture.anySiteRewards;
		}).when(handler).giveRewardAsync(eq(fixture.user),
				org.mockito.ArgumentMatchers.any(YamlConfiguration.class), eq("AnySiteRewards"),
				org.mockito.ArgumentMatchers.any(RewardOptions.class));
		CompletableFuture<Void> result = fixture.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
		assertEquals(List.of("crate give 149"), dispatched);
		assertEquals(captured, fixture.pending.get());
		assertFalse(result.isDone());
		verify(fixture.site, never()).giveSiteRewardsAsync(fixture.user, false, false);
		ArrayList<String> withArrival = new ArrayList<>(captured);
		withArrival.add("Site1");
		fixture.queued.set(withArrival);
		assertEquals("149", options.get().getPlaceholders().get("votes"));
		fixture.anySiteRewards.complete(null);
		result.join();
		assertEquals(List.of("Site1"), fixture.queued.get());
		assertTrue(fixture.pending.get().isEmpty());
		verify(fixture.site, org.mockito.Mockito.times(149)).giveSiteRewardsAsync(fixture.user, false, false);
	}

	@Test
	void immediateAnySiteCountIsOneWithoutChangingOnlineFlag() {
		AsyncReplayFixture fixture = asyncFixture();
		fixture.user.sendVoteEffects(true);
		org.mockito.ArgumentCaptor<RewardOptions> options = org.mockito.ArgumentCaptor.forClass(RewardOptions.class);
		verify(fixture.plugin.getRewardHandler()).giveReward(eq(fixture.user),
				org.mockito.ArgumentMatchers.any(YamlConfiguration.class), eq("AnySiteRewards"), options.capture());
		assertEquals("1", options.getValue().getPlaceholders().get("votes"));
		assertTrue(options.getValue().isOnline());
	}

	@Test
	void emptyQueueDoesNotEvaluateAnySite() {
		AsyncReplayFixture fixture = asyncFixture();
		fixture.queued.set(new ArrayList<>());
		fixture.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture().join();
		verify(fixture.plugin.getRewardHandler(), never()).giveRewardAsync(eq(fixture.user),
				org.mockito.ArgumentMatchers.any(YamlConfiguration.class), eq("AnySiteRewards"),
				org.mockito.ArgumentMatchers.any(RewardOptions.class));
	}

	@Test
	void legacyEntryRetainsQueueAndPendingMarkerWhenRewardDeliveryFails() {
		AsyncReplayFixture fixture = asyncFixture();
		fixture.user.offVoteWithCapturedTopVoterIgnore(false);
		assertEquals(List.of("Site1"), fixture.queued.get());
		assertEquals(List.of("Site1"), fixture.pending.get());
		assertTrue(fixture.user.isOfflineVoteRewardReplayActive());
		fixture.anySiteRewards.completeExceptionally(new IllegalStateException("reward failed"));
		assertEquals(List.of("Site1"), fixture.queued.get());
		assertEquals(List.of("Site1"), fixture.pending.get());
		assertFalse(fixture.user.isOfflineVoteRewardReplayActive());
		fixture.user.offVoteWithCapturedTopVoterIgnore(false);
		verify(fixture.user, never()).sendVoteEffects(false);
		verify(fixture.user, never()).playerVote(fixture.site, false, false);
	}
	@Test
	void asyncReplayRetainsOriginalVotesUntilRewardCompletionAndKeepsNewVotes() {
		AsyncReplayFixture fixture = asyncFixture();
		CompletableFuture<Void> confirmed = fixture.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture();

		// The original votes must survive a crash or shutdown before reward completion.
		assertEquals(List.of("Site1"), fixture.pending.get());
		assertEquals(List.of("Site1"), fixture.queued.get());
		assertFalse(confirmed.isDone());
		verify(fixture.user, never()).sendVoteEffects(false);

		// A vote arriving while rewards are in flight must not be erased by commit.
		fixture.queued.set(new ArrayList<>(List.of("Site1", "NewVote")));
		fixture.anySiteRewards.complete(null);
		confirmed.join();
		assertEquals(List.of("NewVote"), fixture.queued.get());
		assertTrue(fixture.pending.get().isEmpty());
		verify(fixture.site).giveSiteRewardsAsync(fixture.user, false, false);
	}

	@Test
	void failedAsyncReplayLeavesOriginalVotesAndBlocksLegacyOrRepeatedGrants() {
		AsyncReplayFixture fixture = asyncFixture();
		CompletableFuture<Void> confirmed = fixture.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture();
		fixture.anySiteRewards.completeExceptionally(new IllegalStateException("partial reward effects"));

		assertThrows(CompletionException.class, confirmed::join);
		assertEquals(List.of("Site1"), fixture.queued.get());
		assertEquals(List.of("Site1"), fixture.pending.get());
		assertThrows(CompletionException.class, () ->
				fixture.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture().join());

		// The legacy background and join paths must not replay this batch either.
		fixture.user.offVoteWithCapturedTopVoterIgnore(false);
		verify(fixture.user, never()).sendVoteEffects(false);
		verify(fixture.user, never()).playerVote(fixture.site, false, false);
		assertEquals(List.of("Site1"), fixture.queued.get());
	}

	@Test
	void changedOriginalQueueNeverClearsPendingRecoveryRecord() {
		AsyncReplayFixture fixture = asyncFixture();
		CompletableFuture<Void> confirmed = fixture.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture();
		fixture.queued.set(new ArrayList<>(List.of("Unexpected")));
		fixture.anySiteRewards.complete(null);

		assertThrows(CompletionException.class, confirmed::join);
		assertEquals(List.of("Unexpected"), fixture.queued.get());
		assertEquals(List.of("Site1"), fixture.pending.get());
	}

	@Test
	void confirmedDeliveredRecoveryRemovesOnlyReviewedPrefixAndUnblocksNewVotes() {
		AsyncReplayFixture fixture = asyncFixture();
		fixture.pending.set(new ArrayList<>(List.of("Site1")));
		fixture.queued.set(new ArrayList<>(List.of("Site1", "NewVote")));

		fixture.user.reconcileOfflineVoteRewardBatch(List.of("Site1"),
				List.of("Site1", "NewVote"), "delivered");

		assertTrue(fixture.pending.get().isEmpty());
		assertEquals(List.of("NewVote"), fixture.queued.get());
	}

	@Test
	void reviewedSafeRetryPreservesOriginalVotesWhileClearingPending() {
		AsyncReplayFixture fixture = asyncFixture();
		fixture.pending.set(new ArrayList<>(List.of("Site1")));
		fixture.user.reconcileOfflineVoteRewardBatch(List.of("Site1"), List.of("Site1"), "retry");
		assertTrue(fixture.pending.get().isEmpty());
		assertEquals(List.of("Site1"), fixture.queued.get());
	}

	@Test
	void alreadyClearedRecoveryUnblocksWithoutDiscardingNewVotes() {
		AsyncReplayFixture fixture = asyncFixture();
		fixture.pending.set(new ArrayList<>(List.of("Site1")));
		fixture.queued.set(new ArrayList<>(List.of("NewVote")));
		fixture.user.reconcileOfflineVoteRewardBatch(List.of("Site1"),
				List.of("NewVote"), "already-cleared");
		assertTrue(fixture.pending.get().isEmpty());
		assertEquals(List.of("NewVote"), fixture.queued.get());
	}

	@Test
	void recoveryRejectsStalePreviewAndActiveDelivery() {
		AsyncReplayFixture fixture = asyncFixture();
		fixture.pending.set(new ArrayList<>(List.of("Site1")));
		fixture.queued.set(new ArrayList<>(List.of("Site1", "NewVote")));
		assertThrows(IllegalStateException.class, () ->
				fixture.user.reconcileOfflineVoteRewardBatch(List.of("Site1"), List.of("Site1"), "delivered"));
		assertEquals(List.of("Site1"), fixture.pending.get());

		fixture.pending.set(new ArrayList<>());
		fixture.queued.set(new ArrayList<>(List.of("Site1")));
		CompletableFuture<Void> delivery = fixture.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture();
		assertTrue(fixture.user.isOfflineVoteRewardReplayActive());
		assertThrows(IllegalStateException.class, () -> fixture.user.reconcileOfflineVoteRewardBatch(
				List.of("Site1"), List.of("Site1"), "retry"));
		fixture.anySiteRewards.completeExceptionally(new IllegalStateException("partial effects"));
		assertThrows(CompletionException.class, delivery::join);
		assertFalse(fixture.user.isOfflineVoteRewardReplayActive());
	}


	@Test
	void deliveredBatchCommitCannotLeaveAnOldPendingMarkerForIdenticalNewVotes() {
		AsyncReplayFixture fixture = asyncFixture();
		fixture.pending.set(new ArrayList<>(List.of("Site1")));
		fixture.user.reconcileOfflineVoteRewardBatch(List.of("Site1"), List.of("Site1"), "delivered");
		assertTrue(fixture.pending.get().isEmpty());
		assertTrue(fixture.queued.get().isEmpty());
		verify(fixture.user.getUserData()).setValues(
				org.mockito.ArgumentMatchers.any(HashMap.class));

		// This later same-site vote is new, not the completed old batch.
		fixture.queued.set(new ArrayList<>(List.of("Site1")));
		assertTrue(fixture.pending.get().isEmpty());
		assertEquals(List.of("Site1"), fixture.queued.get());
	}

	@Test
	void transactionalBatchFailureDoesNotClearQueueOrPendingRecoveryState() {
		AsyncReplayFixture fixture = asyncFixture();
		// Evaluate the spy getter before starting Mockito's doThrow stubbing.
		UserData persistedUserData = fixture.user.getUserData();
		doThrow(new IllegalStateException("database write failed")).when(persistedUserData)
				.setValues(org.mockito.ArgumentMatchers.any(HashMap.class));
		fixture.pending.set(new ArrayList<>(List.of("Site1")));
		assertThrows(IllegalStateException.class, () ->
				fixture.user.reconcileOfflineVoteRewardBatch(List.of("Site1"), List.of("Site1"), "delivered"));
		assertEquals(List.of("Site1"), fixture.pending.get());
		assertEquals(List.of("Site1"), fixture.queued.get());
	}

	@Test
	void clearingUnresolvedBatchPreservesQueueAndRecoveryEvidence() {
		AsyncReplayFixture fixture = asyncFixture();
		fixture.pending.set(new ArrayList<>(List.of("Site1")));
		assertThrows(IllegalStateException.class, fixture.user::clearOfflineVotes);
		assertThrows(IllegalStateException.class,
				() -> fixture.user.setOfflineVotes(new ArrayList<>(List.of("OtherSite"))));
		assertEquals(List.of("Site1"), fixture.queued.get());
		assertEquals(List.of("Site1"), fixture.pending.get());
		verify(fixture.user.getUserData(), never()).setStringList(eq("OfflineVotes"), org.mockito.ArgumentMatchers.any());
		verify(fixture.user, never()).setOfflineRewards(org.mockito.ArgumentMatchers.any(ArrayList.class));
	}

	@Test
	void appendDuringOwnerHandoffRestoresSnapshotAndRetainsTail() {
		var f = asyncFixture();
		var manager = f.plugin.getUserManager().getDataManager();
		var id = UUID.fromString(f.user.getUUID());
		var caches = manager.getUserDataCache();
		var cache = caches.get(id);
		var replay = f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
		doAnswer(call -> {
			caches.put(id, cache);
			return null;
		}).when(manager).cacheUser(id);
		// Model the shared runtime retiring its generation at each queue commit.
		caches.clear();
		f.user.addOfflineVote("Later");
		boolean afterAppend = caches.get(id) == cache;
		caches.clear();
		f.user.setOfflineVotes(new ArrayList<>(List.of("Site1", "Later", "Last")));
		boolean afterReplace = caches.get(id) == cache;
		f.anySiteRewards.complete(null);
		assertTrue(afterAppend && afterReplace);
		replay.join();
		verify(f.site).giveSiteRewardsAsync(f.user, false, false);
		assertEquals(List.of("Later", "Last"), f.queued.get());
	}

	@Test
	void failedRefreshAfterAppendCannotReportWriteFailureOrRetryDispatchedRewards() {
		var f = asyncFixture();
		var manager = f.plugin.getUserManager().getDataManager();
		var id = UUID.fromString(f.user.getUUID());
		var replay = f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
		doThrow(new IllegalStateException("private snapshot failure")).when(manager).cacheUser(id);
		f.user.addOfflineVote("Later");
		f.anySiteRewards.completeExceptionally(new IllegalStateException("snapshot retired during handoff"));
		assertThrows(CompletionException.class, replay::join);
		assertTrue(f.journal.get().contains("UNKNOWN"));
		assertThrows(CompletionException.class, () -> f.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture().join());
		assertEquals(List.of("Site1", "Later"), f.queued.get());
		assertEquals(List.of("Site1"), f.pending.get());
		verify(f.plugin.getRewardHandler()).giveRewardAsync(org.mockito.ArgumentMatchers.any(),
				org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any());
		diagnostic(f, "Queue saved");
	}

	@Test
	void pendingBatchStillAllowsNewVotesToBeAppended() {
		AsyncReplayFixture fixture = asyncFixture();
		fixture.pending.set(new ArrayList<>(List.of("Site1")));
		fixture.user.setOfflineVotes(new ArrayList<>(List.of("Site1", "NewVote")));
		assertEquals(List.of("Site1", "NewVote"), fixture.queued.get());
		assertEquals(List.of("Site1"), fixture.pending.get());
	}

	@Test
	void ordinaryClearStillWorksWithoutUnresolvedRewards() {
		AsyncReplayFixture fixture = asyncFixture();
		fixture.user.clearOfflineVotes();
		assertTrue(fixture.queued.get().isEmpty());
	}

	/** Mock persistence boundaries but exercise the real async user method. */
	private static AsyncReplayFixture asyncFixture() {
		return asyncFixture(new UUID(0, 1));
	}

	private static AsyncReplayFixture asyncFixture(UUID cacheId) {
		VotingPluginMain plugin = mock(VotingPluginMain.class, org.mockito.Mockito.RETURNS_DEEP_STUBS);
		when(plugin.getOptions().isProcessRewards()).thenReturn(true);
		AdvancedCoreUser base = mock(AdvancedCoreUser.class);
		UserData data = mock(UserData.class);
		when(base.getUserData()).thenReturn(data);
		when(base.getUUID()).thenReturn(cacheId.toString());
		when(base.getPlayerName()).thenReturn("Player");
		VotingPluginUser user = spy(new VotingPluginUser(plugin, base));
		// The spy must own the mocked UserData; the base-user mock alone does not
		// override AdvancedCoreUser.getUserData() on the wrapper instance.
		doReturn(data).when(user).getUserData();
		doReturn(false).when(user).isTopVoterIgnore();
		doNothing().when(user).cache();
		// AdvancedCore owns generic queued rewards; this fixture tests the vote queue.
		doNothing().when(user).setOfflineRewards(org.mockito.ArgumentMatchers.any(ArrayList.class));

		AtomicReference<ArrayList<String>> queued = new AtomicReference<>(
				new ArrayList<>(List.of("Site1")));
		AtomicReference<ArrayList<String>> pending = new AtomicReference<>(new ArrayList<>());
		doAnswer(call -> new ArrayList<>(queued.get())).when(user).getOfflineVotes();
		doAnswer(call -> new ArrayList<>(pending.get())).when(data).getStringList("OfflineVotesRewardPending");
		doAnswer(call -> {
			queued.set(new ArrayList<>(call.getArgument(1)));
			return null;
		}).when(data).setStringList(eq("OfflineVotes"), org.mockito.ArgumentMatchers.any(ArrayList.class), eq(false));
		doAnswer(call -> {
			pending.set(new ArrayList<>(call.getArgument(1)));
			return null;
		}).when(data).setStringList(eq("OfflineVotesRewardPending"),
				org.mockito.ArgumentMatchers.any(ArrayList.class), eq(false));
		AtomicReference<String> journal = new AtomicReference<>("");
		when(plugin.getStorageType()).thenReturn(UserStorage.SQLITE);
		var manager = plugin.getUserManager().getDataManager();
		var cache = mock(com.bencodez.advancedcore.api.user.usercache.UserDataCache.class);
		when(cache.hasPublishedStorageSnapshot()).thenReturn(true);
		when(manager.getUserDataCache()).thenReturn(new java.util.concurrent.ConcurrentHashMap<>(
				Map.of(cacheId, cache)));
		doAnswer(call -> {
			SqlUserStorage.TransactionWork<?> work = call.getArgument(3);
			var scope = mock(SqlUserStorage.TransactionScope.class);
			doReturn(List.of(
					new Column("OfflineVotes", new DataValueString(String.join("%line%", user.getOfflineVotes()))),
					new Column("OfflineVotesRewardPending", new DataValueString(String.join("%line%", pending.get())
							+ (pending.get().isEmpty() || journal.get().isEmpty() ? "" : "%line%"))),
					new Column("OfflineVoteJournal", new DataValueString(journal.get())))).when(scope).readRow();
			doAnswer(write -> {
				data.setValues(new HashMap<>(write.<Map<String, DataValue>>getArgument(0)));
				return null;
			}).when(scope).writeValues(org.mockito.ArgumentMatchers.anyMap());
			return work.run(scope);
		}).when(manager).withAtomicUserTransaction(org.mockito.ArgumentMatchers.any(), eq(UserStorage.SQLITE),
				org.mockito.ArgumentMatchers.anyMap(), org.mockito.ArgumentMatchers.any());
		doAnswer(call -> {
			HashMap<String, DataValue> values = call.getArgument(0);
			if (values.containsKey("OfflineVotes")) {
				String value = values.get("OfflineVotes").getString();
				queued.set(value.isEmpty() ? new ArrayList<>() : new ArrayList<>(List.of(value.split("%line%"))));
			}
			if (values.containsKey("OfflineVotesRewardPending")) {
				String value = values.get("OfflineVotesRewardPending").getString();
				if (value.isEmpty()) pending.set(new ArrayList<>());
				else data.setStringList("OfflineVotesRewardPending", new ArrayList<>(List.of(value.split("%line%"))), false);
			}
			if (values.containsKey("OfflineVoteJournal")) journal.set(values.get("OfflineVoteJournal").getString());
			return null;
		}).when(data).setValues(org.mockito.ArgumentMatchers.any(HashMap.class));

		ScheduledExecutorService timer = mock(ScheduledExecutorService.class);
		when(plugin.getUserManager().getDataManager().getTimer()).thenReturn(timer);
		// Drain FIFO like the single storage worker, including completed inline reward futures.
		var tasks = new java.util.ArrayDeque<Runnable>();
		doAnswer(call -> {
			tasks.add(call.getArgument(0));
			if (tasks.size() == 1) {
				while (!tasks.isEmpty()) {
					tasks.element().run();
					tasks.remove();
				}
			}
			return null;
		}).when(timer).execute(org.mockito.ArgumentMatchers.any(Runnable.class));

		RewardHandler handler = mock(RewardHandler.class);
		when(plugin.getRewardHandler()).thenReturn(handler);
		SpecialRewardsConfig config = mock(SpecialRewardsConfig.class);
		YamlConfiguration yaml = new YamlConfiguration();
		when(plugin.getSpecialRewardsConfig()).thenReturn(config);
		when(config.getData()).thenReturn(yaml);
		when(config.getAnySiteRewardsPath()).thenReturn("AnySiteRewards");
		CompletableFuture<Void> anySiteRewards = new CompletableFuture<>();
		when(handler.giveRewardAsync(eq(user), eq(yaml), eq("AnySiteRewards"),
				org.mockito.ArgumentMatchers.any(RewardOptions.class))).thenReturn(anySiteRewards);

		VoteSiteManager sites = mock(VoteSiteManager.class);
		VoteSite site = mock(VoteSite.class);
		when(plugin.getVoteSiteManager()).thenReturn(sites);
		when(sites.resolveVoteSite("Site1", true)).thenReturn(site);
		when(site.giveEverySiteRewardsAsync(user, false, false)).thenReturn(CompletableFuture.completedFuture(null));
		when(site.giveSiteRewardsAsync(user, false, false)).thenReturn(CompletableFuture.completedFuture(null));
		return new AsyncReplayFixture(plugin, user, site, queued, pending, anySiteRewards, journal);
	}

	@Test
	void synchronousReplayCannotEnterBeforeAsyncPendingMarkerIsPublished() {
		AsyncReplayFixture fixture = asyncFixture();
		UserData data = fixture.user.getUserData();
		doAnswer(call -> {
			assertTrue(fixture.user.isOfflineVoteRewardReplayActive());
			assertTrue(fixture.pending.get().isEmpty());
			fixture.user.offVoteWithCapturedTopVoterIgnore(false);
			fixture.pending.set(new ArrayList<>(call.getArgument(1)));
			return null;
		}).when(data).setStringList(eq("OfflineVotesRewardPending"),
				org.mockito.ArgumentMatchers.any(ArrayList.class), eq(false));
		CompletableFuture<Void> delivery = fixture.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture();
		verify(fixture.user, never()).sendVoteEffects(false);
		verify(fixture.user, never()).playerVote(fixture.site, false, false);
		fixture.anySiteRewards.complete(null);
		delivery.join();
		assertFalse(fixture.user.isOfflineVoteRewardReplayActive());
	}

	@Test
	void asyncReplayCannotEnterWhileSynchronousOwnerReadsTheQueue() {
		AsyncReplayFixture fixture = asyncFixture();
		doAnswer(call -> {
			assertTrue(fixture.user.isOfflineVoteRewardReplayActive());
			assertThrows(CompletionException.class, () -> fixture.user
					.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture().join());
			return new ArrayList<String>();
		}).when(fixture.user).getOfflineVotes();
		fixture.user.offVoteWithCapturedTopVoterIgnore(false);
		assertFalse(fixture.user.isOfflineVoteRewardReplayActive());
		verify(fixture.user, never()).sendVoteEffects(false);
	}

	@Test
	void bulkClearExcludesBothReplayAdmissionsWithoutSpendingRewardEffects() {
		AsyncReplayFixture fixture = asyncFixture();
		VotingPluginUserAccess.beginOfflineVoteBulkClear();
		try {
			fixture.user.offVoteWithCapturedTopVoterIgnore(false);
			assertThrows(CompletionException.class, () -> fixture.user
					.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture().join());
			verify(fixture.user, never()).getOfflineVotes();
			verify(fixture.user, never()).sendVoteEffects(false);
		} finally {
			VotingPluginUserAccess.endOfflineVoteBulkClear();
		}
		CompletableFuture<Void> delivery = fixture.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture();
		assertThrows(IllegalStateException.class, VotingPluginUserAccess::beginOfflineVoteBulkClear);
		fixture.anySiteRewards.complete(null);
		delivery.join();
	}

	@Test
	void legacyEntryDefersAllStorageAndRewardsUntilWorkerRuns() {
		AsyncReplayFixture fixture = asyncFixture();
		ScheduledExecutorService worker = fixture.plugin.getUserManager().getDataManager().getTimer();
		AtomicReference<Runnable> admitted = new AtomicReference<>();
		doAnswer(call -> { admitted.set(call.getArgument(0)); return null; })
				.when(worker).execute(org.mockito.ArgumentMatchers.any(Runnable.class));
		fixture.user.offVoteWithCapturedTopVoterIgnore(false);
		verify(fixture.user, never()).cache();
		verify(fixture.user, never()).getOfflineVotes();
		assertTrue(fixture.pending.get().isEmpty());
		admitted.get().run();
		assertEquals(List.of("Site1"), fixture.pending.get());
		fixture.anySiteRewards.complete(null);
		admitted.get().run();
		admitted.get().run();
		admitted.get().run();
		assertTrue(fixture.queued.get().isEmpty());
		assertFalse(fixture.user.isOfflineVoteRewardReplayActive());
	}

	@Test
	void legacyContinuationWaitsForDurableReplayCompletion() {
		AsyncReplayFixture fixture = asyncFixture();
		AtomicReference<Boolean> continued = new AtomicReference<>(false);

		fixture.user.offVoteWithCapturedTopVoterIgnoreAndThen(false, () -> continued.set(true));
		assertFalse(continued.get(), "generic offline rewards must not overtake replay delivery");

		fixture.anySiteRewards.complete(null);
		assertTrue(continued.get(), "continuation must run after the queue/pending commit");
		assertTrue(fixture.queued.get().isEmpty());
		assertTrue(fixture.pending.get().isEmpty());
	}

	@Test
	void failedLegacyReplaySkipsContinuationAndReleasesReplayFence() {
		AsyncReplayFixture fixture = asyncFixture();
		AtomicReference<Boolean> continued = new AtomicReference<>(false);

		fixture.user.offVoteWithCapturedTopVoterIgnoreAndThen(false, () -> continued.set(true));
		fixture.anySiteRewards.completeExceptionally(new IllegalStateException("delivery failed"));

		assertFalse(continued.get(), "generic offline rewards must not run after failed replay");
		assertFalse(fixture.user.isOfflineVoteRewardReplayActive());
		assertEquals(List.of("Site1"), fixture.queued.get());
		assertEquals(List.of("Site1"), fixture.pending.get());
	}

	private org.bukkit.entity.Player installReplayOwner(AsyncReplayFixture fixture) {
		org.bukkit.entity.Player player = mock(org.bukkit.entity.Player.class);
		when(player.isOnline()).thenReturn(true);
		when(fixture.plugin.getOfflineVoteOwnerHandoffs()).thenReturn(new OfflineVoteOwnerHandoffs());
		com.bencodez.simpleapi.scheduler.BukkitScheduler scheduler =
				mock(com.bencodez.simpleapi.scheduler.BukkitScheduler.class);
		when(fixture.plugin.getBukkitScheduler()).thenReturn(scheduler);
		doAnswer(call -> { call.getArgument(1, Runnable.class).run(); return null; })
				.when(scheduler).runTask(eq(fixture.plugin), org.mockito.ArgumentMatchers.any(Runnable.class), eq(player));
		return player;
	}

	@Test
	void loginRewardFacadeAwaitsAsyncEffectsWithoutCallingSynchronousSend() {
		AsyncReplayFixture fixture = asyncFixture();
		when(fixture.plugin.getRewardHandler().hasRewards(fixture.plugin.getSpecialRewardsConfig().getData(),
				"LoginRewards")).thenReturn(true);
		CompletableFuture<Void> effects = new CompletableFuture<>();
		try (var builders = org.mockito.Mockito.mockConstruction(
				com.bencodez.advancedcore.api.rewards.RewardBuilder.class,
				(builder, context) -> when(builder.sendAsync(fixture.user)).thenReturn(effects))) {
			var completion = fixture.user.loginRewardsAsync().toCompletableFuture();
			assertFalse(completion.isDone());
			verify(builders.constructed().getFirst()).sendAsync(fixture.user);
			verify(builders.constructed().getFirst(), never()).send(fixture.user);
			effects.complete(null);
			completion.join();
		}
	}

	@Test
	void absentLoginRewardsAreACompletedNoOp() {
		AsyncReplayFixture fixture = asyncFixture();
		try (var builders = org.mockito.Mockito.mockConstruction(com.bencodez.advancedcore.api.rewards.RewardBuilder.class)) {
			fixture.user.loginRewardsAsync().toCompletableFuture().join();
			assertTrue(builders.constructed().isEmpty());
		}
	}

	@Test
	void reloadRetriesCanceledOwnerAdmissionWithoutDuplicateRewardDelivery() {
		AsyncReplayFixture fixture = asyncFixture();
		org.bukkit.entity.Player player = installReplayOwner(fixture);
		java.util.ArrayList<Runnable> callbacks = new java.util.ArrayList<>();
		var scheduler = fixture.plugin.getBukkitScheduler();
		doAnswer(call -> { callbacks.add(call.getArgument(1, Runnable.class)); return null; })
				.when(scheduler).runTask(eq(fixture.plugin), org.mockito.ArgumentMatchers.any(Runnable.class), eq(player));
		CompletableFuture<Void> replay = fixture.user.offVoteAsync(player).toCompletableFuture();
		assertFalse(replay.isDone());
		OfflineVoteOwnerHandoffs handoffs = fixture.plugin.getOfflineVoteOwnerHandoffs();
		handoffs.pause(); handoffs.resume();
		assertEquals(2, callbacks.size());
		callbacks.getFirst().run(); // Even if the canceled old callback eventually runs, it is inert.
		assertTrue(fixture.pending.get().isEmpty());
		callbacks.getLast().run();
		assertEquals(List.of("Site1"), fixture.pending.get());
		fixture.anySiteRewards.complete(null);
		replay.join();
		verify(fixture.plugin.getRewardHandler(), org.mockito.Mockito.times(1)).giveRewardAsync(
				org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any(),
				org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any());
		assertTrue(fixture.queued.get().isEmpty());
	}

	@Test
	void shutdownCompletesCanceledOwnerAdmissionWithoutTouchingOfflineQueue() {
		AsyncReplayFixture fixture = asyncFixture();
		org.bukkit.entity.Player player = installReplayOwner(fixture);
		var scheduler = fixture.plugin.getBukkitScheduler();
		doAnswer(call -> null).when(scheduler).runTask(eq(fixture.plugin),
				org.mockito.ArgumentMatchers.any(Runnable.class), eq(player));
		CompletableFuture<Void> replay = fixture.user.offVoteAsync(player).toCompletableFuture();
		fixture.plugin.getOfflineVoteOwnerHandoffs().close();
		assertTrue(replay.isCompletedExceptionally());
		assertEquals(List.of("Site1"), fixture.queued.get());
		assertTrue(fixture.pending.get().isEmpty());
	}

	@Test
	void loginRewardsSeeFreshSnapshotAfterEmptyAndAcknowledgedReplay() {
		for (boolean empty : List.of(true, false)) {
			var f = asyncFixture();
			if (empty) f.queued.get().clear();
			var player = installReplayOwner(f);
			var storageId = UUID.fromString(f.user.getUUID());
			var manager = f.plugin.getUserManager().getDataManager();
			var ready = new java.util.concurrent.atomic.AtomicBoolean();
			doAnswer(call -> {
				ready.set(f.queued.get().isEmpty() && f.pending.get().isEmpty());
				return null;
			}).when(manager).cacheUser(storageId);
			var dispatched = new java.util.concurrent.atomic.AtomicBoolean();
			doAnswer(call -> {
				dispatched.set(ready.get());
				return CompletableFuture.completedFuture(null);
			}).when(f.user).loginRewardsAsync();
			f.user.offVoteAndThen(player, f.user::loginRewardsAsync);
			f.anySiteRewards.complete(null);
			assertTrue(dispatched.get(), "LoginRewards require a post-transaction snapshot");
		}
	}

	@Test
	void failedLoginSnapshotDoesNotReopenAcknowledgedRewards() {
		var f = asyncFixture();
		var player = installReplayOwner(f);
		var storageId = UUID.fromString(f.user.getUUID());
		var manager = f.plugin.getUserManager().getDataManager();
		doAnswer(call -> {
			if (f.queued.get().isEmpty()) throw new IllegalStateException("private refresh details");
			return null;
		}).when(manager).cacheUser(storageId);
		f.user.offVoteAndThen(player, f.user::loginRewardsAsync);
		f.anySiteRewards.complete(null);
		verify(f.user, never()).loginRewardsAsync();
		assertTrue(f.queued.get().isEmpty());
		assertTrue(f.journal.get().contains("CLOSED"));
		f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture().join();
		verify(f.site).giveSiteRewardsAsync(f.user, false, false);
	}

	@Test
	void ownerReplayContinuationWaitsForBothDurableDeliveryAndStorageWorker() {
		AsyncReplayFixture fixture = asyncFixture();
		org.bukkit.entity.Player player = installReplayOwner(fixture);
		java.util.ArrayDeque<Runnable> worker = new java.util.ArrayDeque<>();
		ScheduledExecutorService storageTimer = fixture.plugin.getUserManager().getDataManager().getTimer();
		doAnswer(call -> { worker.add(call.getArgument(0, Runnable.class)); return null; })
				.when(storageTimer)
				.execute(org.mockito.ArgumentMatchers.any(Runnable.class));
		java.util.concurrent.atomic.AtomicBoolean continued = new java.util.concurrent.atomic.AtomicBoolean();
		fixture.user.offVoteAndThen(player, () -> continued.set(true));
		assertFalse(continued.get());
		assertTrue(fixture.pending.get().isEmpty());
		worker.remove().run(); // prepare replay
		fixture.anySiteRewards.complete(null);
		assertFalse(continued.get());
		worker.remove().run(); // AnySite completion and EverySite dispatch
		worker.remove().run(); // EverySite completion and site dispatch
		worker.remove().run(); // durable confirmation
		assertTrue(fixture.queued.get().isEmpty());
		assertFalse(continued.get());
		worker.remove().run(); // dependent work on storage owner
		assertTrue(continued.get());
		assertTrue(worker.isEmpty());
	}

	@Test
	void ownerReplayFailureDoesNotRunDependentWork() {
		AsyncReplayFixture fixture = asyncFixture();
		org.bukkit.entity.Player player = installReplayOwner(fixture);
		java.util.concurrent.atomic.AtomicBoolean continued = new java.util.concurrent.atomic.AtomicBoolean();
		fixture.user.offVoteAndThen(player, () -> continued.set(true));
		fixture.anySiteRewards.completeExceptionally(new IllegalStateException("partial reward"));
		assertFalse(continued.get());
		assertEquals(List.of("Site1"), fixture.pending.get());
	}

	@Test
	void disabledReplayStillSchedulesDependentWorkWithoutDeliveringRewards() {
		AsyncReplayFixture fixture = asyncFixture();
		when(fixture.plugin.getOptions().isProcessRewards()).thenReturn(false);
		java.util.ArrayDeque<Runnable> worker = new java.util.ArrayDeque<>();
		ScheduledExecutorService storageTimer = fixture.plugin.getUserManager().getDataManager().getTimer();
		doAnswer(call -> { worker.add(call.getArgument(0, Runnable.class)); return null; })
				.when(storageTimer)
				.execute(org.mockito.ArgumentMatchers.any(Runnable.class));
		java.util.concurrent.atomic.AtomicBoolean continued = new java.util.concurrent.atomic.AtomicBoolean();
		fixture.user.offVoteAndThen(mock(org.bukkit.entity.Player.class), () -> continued.set(true));
		assertFalse(continued.get());
		worker.remove().run();
		assertTrue(continued.get());
		verify(fixture.plugin.getRewardHandler(), never()).giveRewardAsync(
				org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any(),
				org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any());
	}

	@Test
	void capturedPermissionReplayDisabledStillRunsDependentStorageWork() {
		AsyncReplayFixture fixture = asyncFixture();
		when(fixture.plugin.getOptions().isProcessRewards()).thenReturn(false);
		java.util.ArrayDeque<Runnable> worker = new java.util.ArrayDeque<>();
		ScheduledExecutorService storageTimer = fixture.plugin.getUserManager().getDataManager().getTimer();
		doAnswer(call -> { worker.add(call.getArgument(0, Runnable.class)); return null; })
				.when(storageTimer).execute(org.mockito.ArgumentMatchers.any(Runnable.class));
		java.util.concurrent.atomic.AtomicBoolean continued = new java.util.concurrent.atomic.AtomicBoolean();
		fixture.user.offVoteWithCapturedTopVoterIgnoreAndThen(false, () -> continued.set(true));
		assertFalse(continued.get());
		worker.remove().run();
		assertTrue(continued.get());
		assertTrue(fixture.pending.get().isEmpty());
		assertEquals(List.of("Site1"), fixture.queued.get());
	}

	@Test
	void ownerDependentWaitsForAlreadyActiveReplayWithoutGrantingAgain() {
		AsyncReplayFixture fixture = asyncFixture();
		org.bukkit.entity.Player player = installReplayOwner(fixture);
		CompletableFuture<Void> first = fixture.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture();
		java.util.concurrent.atomic.AtomicBoolean continued = new java.util.concurrent.atomic.AtomicBoolean();
		fixture.user.offVoteAndThen(player, () -> continued.set(true));
		assertFalse(continued.get());
		assertFalse(first.isDone());
		verify(fixture.plugin.getRewardHandler(), org.mockito.Mockito.times(1)).giveRewardAsync(
				org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any(),
				org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any());
		fixture.anySiteRewards.complete(null);
		first.join();
		assertTrue(continued.get());
		verify(fixture.site, org.mockito.Mockito.times(1)).giveSiteRewardsAsync(fixture.user, false, false);
		assertTrue(fixture.queued.get().isEmpty());
	}

	@Test
	void failedAlreadyActiveReplayStillSuppressesJoinedDependent() {
		AsyncReplayFixture fixture = asyncFixture();
		org.bukkit.entity.Player player = installReplayOwner(fixture);
		fixture.user.offVoteWithCapturedTopVoterIgnoreAsync(false);
		java.util.concurrent.atomic.AtomicBoolean continued = new java.util.concurrent.atomic.AtomicBoolean();
		fixture.user.offVoteAndThen(player, () -> continued.set(true));
		fixture.anySiteRewards.completeExceptionally(new IllegalStateException("partial earlier delivery"));
		assertFalse(continued.get());
		assertEquals(List.of("Site1"), fixture.pending.get());
		assertFalse(fixture.user.isOfflineVoteRewardReplayActive());
	}

	@Test
	void legacy36Of144IsQuarantinedUntilReviewedAndPreserves108LaterVotes() {
		var f = asyncFixture();
		f.pending.set(new ArrayList<>(java.util.Collections.nCopies(36, "Site1")));
		f.queued.set(new ArrayList<>(java.util.Collections.nCopies(144, "Site1")));
		assertThrows(CompletionException.class, () -> f.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture().join());
		f.user.reconcileOfflineVoteRewardBatch(f.pending.get(), f.queued.get(), "partial");
		assertEquals(144, f.queued.get().size());
		assertEquals(36, f.pending.get().size());
		assertTrue(f.journal.get().contains("partial"));
		f.user.reconcileOfflineVoteRewardBatch(f.pending.get(), f.queued.get(), "delivered");
		assertEquals(108, f.queued.get().size());
		assertTrue(f.journal.get().contains("delivered"));
		assertTrue(f.journal.get().contains("partial"));
		verify(f.plugin.getRewardHandler(), never()).giveRewardAsync(org.mockito.ArgumentMatchers.any(),
				org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any());
	}

	private static String diagnostic(AsyncReplayFixture f, String reason) {
		var warnings = org.mockito.Mockito.mockingDetails(f.plugin.getLogger()).getInvocations().stream()
				.filter(call -> call.getMethod().getName().equals("warning"))
				.map(call -> call.<String>getArgument(0)).filter(text -> text.contains(reason)).toList();
		assertEquals(1, warnings.size(), "Expected one rate-limited diagnostic for " + reason);
		String warning = warnings.getFirst();
		assertFalse(warning.contains(f.user.getUUID()));
		assertFalse(warning.contains("sensitive"));
		assertFalse(warning.contains("password"));
		assertFalse(warning.contains("Player"));
		return warning;
	}

	private static void correlated(AsyncReplayFixture f, String journal, String reason) {
		String warning = diagnostic(f, reason);
		String ref = warning.split("ref=")[1].split(" ")[0];
		assertTrue(ref.matches("[a-f0-9-]{36}/[a-zA-Z0-9#]+"));
		assertTrue(journal.contains(ref));
		assertTrue(journal.contains(reason));
		assertFalse(journal.contains("sensitive"));
		assertFalse(journal.contains("password"));
	}

	@Test
	void repeatedMissingSiteReportsOneActionableReasonAcrossRetries() {
		var f = asyncFixture();
		when(f.plugin.getVoteSiteManager().resolveVoteSite("Site1", true)).thenReturn(null);
		f.anySiteRewards.complete(null);
		for (int i = 0; i < 18; i++) {
			assertThrows(CompletionException.class, () -> f.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
					.toCompletableFuture().join());
		}
		correlated(f, f.journal.get(), "Site missing or disabled");
		assertEquals(12, f.journal.get().split("MissingSiteException", -1).length - 1);
		assertEquals(List.of("Site1"), f.pending.get());
	}

	@Test
	void failedCheckpointWriteRecordsCauseWithoutRepeatingCompletedEffect(
			@org.junit.jupiter.api.io.TempDir java.nio.file.Path dir) {
		var f = asyncFixture();
		UUID id = UUID.fromString(f.user.getUUID());
		try (var backend = new SqliteUserBackend(dir, "Users", "Users", offlineSchema(), SqlBackendLogger.NO_OP)) {
			var row = backend.user(id);
			row.write(UserStorage.SQLITE, "OfflineVotes", new DataValueString("Site1"));
			var manager = f.plugin.getUserManager().getDataManager();
			var rollback = new java.util.concurrent.atomic.AtomicBoolean();
			doAnswer(call -> {
				SqlUserStorage.TransactionWork<?> work = call.getArgument(3);
				return row.transaction(UserStorage.SQLITE, scope -> {
					Object result = work.run(scope);
					if (rollback.getAndSet(false)) throw new java.sql.SQLException("password=sensitive");
					return result;
				});
			}).when(manager).withAtomicUserTransaction(org.mockito.ArgumentMatchers.any(), eq(UserStorage.SQLITE),
					org.mockito.ArgumentMatchers.anyMap(), org.mockito.ArgumentMatchers.any());
			var replay = f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
			rollback.set(true);
			f.anySiteRewards.complete(null);
			assertThrows(CompletionException.class, replay::join);
			correlated(f, storedJournal(row), "Completion checkpoint failed");
			assertThrows(CompletionException.class, () -> f.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
					.toCompletableFuture().join());
			verify(f.site, never()).giveEverySiteRewardsAsync(f.user, false, false);
		}
	}

	@Test
	void admissionRejectionWarnsOnceAndLeavesQueueUntouched() {
		var f = asyncFixture(UUID.randomUUID());
		var worker = f.plugin.getUserManager().getDataManager().getTimer();
		doThrow(new java.util.concurrent.RejectedExecutionException("password=sensitive")).when(worker)
				.execute(org.mockito.ArgumentMatchers.any());
		for (int i = 0; i < 2; i++) {
			assertThrows(IllegalStateException.class, () -> f.user.offVoteWithCapturedTopVoterIgnore(false));
		}
		diagnostic(f, "Offline replay admission failed");
		assertTrue(f.pending.get().isEmpty());
		assertEquals(List.of("Site1"), f.queued.get());
	}

	@Test
	void partialEverySiteCommandFailureCannotRepeatGrantsOnLoginOrRestart() {
		var first = asyncFixture();
		var grants = new java.util.concurrent.atomic.AtomicInteger();
		when(first.site.giveEverySiteRewardsAsync(first.user, false, false)).thenAnswer(call -> {
			// One command already took effect before Paper rejected the next line.
			grants.incrementAndGet();
			return CompletableFuture.failedFuture(new CompletionException(new ArrayIndexOutOfBoundsException(0)));
		});
		var attempt = first.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
		first.anySiteRewards.complete(null);
		assertThrows(CompletionException.class, attempt::join);
		assertThrows(CompletionException.class, () -> first.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture().join());
		assertEquals(1, grants.get());
		verify(first.site, never()).giveSiteRewardsAsync(first.user, false, false);

		var fresh = asyncFixture();
		fresh.queued.set(new ArrayList<>(List.of("Site1", "Later")));
		fresh.pending.set(first.pending.get());
		fresh.journal.set(first.journal.get());
		fresh.anySiteRewards.complete(null);
		assertThrows(CompletionException.class, () -> fresh.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture().join());
		assertThrows(IllegalStateException.class, () -> fresh.user.reconcileOfflineVoteRewardBatch(
				fresh.pending.get(), fresh.queued.get(), "retry"));
		verify(fresh.site, never()).giveEverySiteRewardsAsync(fresh.user, false, false);
		verify(fresh.site, never()).giveSiteRewardsAsync(fresh.user, false, false);
		assertEquals(List.of("Site1"), fresh.pending.get());
		assertEquals(List.of("Site1", "Later"), fresh.queued.get());
	}

	@Test
	void failedSitePersistsRedactedCauseChainAndNeverRepeatsCompletedAnySite() {
		var f = asyncFixture();
		when(f.site.giveSiteRewardsAsync(f.user, false, false)).thenReturn(CompletableFuture.failedFuture(
				new IllegalArgumentException("secret /pay Player sensitive", new java.io.IOException("password"))));
		var replay = f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
		f.anySiteRewards.complete(null);
		assertThrows(CompletionException.class, replay::join);
		verify(f.site).giveEverySiteRewardsAsync(f.user, false, false);
		assertTrue(f.journal.get().contains("/site#1"));
		assertTrue(f.journal.get().contains("IllegalArgumentException"));
		assertTrue(f.journal.get().contains("IOException"));
		correlated(f, f.journal.get(), "Reward execution failed during I/O");
		assertFalse(replay.handle((ignored, failure) -> failure.toString()).join().contains("sensitive"));
		assertFalse(f.journal.get().contains("secret"));
		assertFalse(f.journal.get().contains("password"));
		assertThrows(CompletionException.class, () -> f.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture().join());
		assertThrows(IllegalStateException.class, () -> f.user.reconcileOfflineVoteRewardBatch(
				f.pending.get(), f.queued.get(), "retry"));
		verify(f.site).giveSiteRewardsAsync(f.user, false, false);
	}

	@Test
	void cancelledObserverAndRejectedCheckpointCannotUnlockOrRepeatDispatch() {
		var f = asyncFixture();
		var replay = f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
		replay.cancel(false);
		assertTrue(f.user.isOfflineVoteRewardReplayActive());
		var worker = f.plugin.getUserManager().getDataManager().getTimer();
		doThrow(new java.util.concurrent.RejectedExecutionException("password=sensitive")).when(worker)
				.execute(org.mockito.ArgumentMatchers.any());
		f.anySiteRewards.complete(null);
		String warning = diagnostic(f, "Checkpoint scheduling rejected");
		assertTrue(warning.contains(com.google.gson.JsonParser.parseString(f.journal.get())
				.getAsJsonObject().get("batch").getAsString() + "/AnySite"));
		assertTrue(f.journal.get().contains("Completion unconfirmed"));
		assertFalse(f.user.isOfflineVoteRewardReplayActive());
		assertThrows(CompletionException.class, () -> f.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture().join());
		assertEquals(List.of("Site1"), f.pending.get());
		verify(f.site, never()).giveSiteRewardsAsync(f.user, false, false);
	}

	@Test
	void restartAfterPreflightFailureResumesOnlyUnstartedOccurrence() {
		var first = asyncFixture();
		first.queued.set(new ArrayList<>(List.of("Site1", "Site2")));
		when(first.plugin.getVoteSiteManager().resolveVoteSite("Site2", true))
				.thenThrow(new IllegalStateException("transient"));
		var replay = first.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
		first.anySiteRewards.complete(null);
		assertThrows(CompletionException.class, replay::join);
		verify(first.site).giveSiteRewardsAsync(first.user, false, false);
		assertTrue(first.journal.get().contains("not-started"));
		var fresh = asyncFixture();
		fresh.queued.set(new ArrayList<>(List.of("Site1", "Site2", "Later")));
		fresh.pending.set(first.pending.get());
		fresh.journal.set(first.journal.get());
		when(fresh.plugin.getVoteSiteManager().resolveVoteSite("Site2", true)).thenReturn(fresh.site);
		fresh.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture().join();
		assertEquals(List.of("Later"), fresh.queued.get());
		verify(fresh.plugin.getVoteSiteManager(), never()).resolveVoteSite("Site1", true);
		verify(fresh.site).giveSiteRewardsAsync(fresh.user, false, false);
	}

	@Test
	void retiredSnapshotAfterRefreshNeverDispatchesOrConsumesAnAttemptTwice() {
		var f = asyncFixture();
		var caches = f.plugin.getUserManager().getDataManager().getUserDataCache();
		var id = UUID.fromString(f.user.getUUID());
		var cache = caches.remove(id);
		var first = f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
		assertTrue(first.isCompletedExceptionally());
		assertTrue(f.journal.get().contains("READY"));
		caches.put(id, cache);
		when(cache.hasPublishedStorageSnapshot()).thenReturn(false, true);
		var second = f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
		assertTrue(second.isCompletedExceptionally());
		assertTrue(f.journal.get().contains("READY"));
		assertEquals(2, com.google.gson.JsonParser.parseString(f.journal.get()).getAsJsonObject().get("attempts").getAsInt());
		verify(f.plugin.getRewardHandler(), never()).giveRewardAsync(org.mockito.ArgumentMatchers.any(),
				org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any());
		var resumed = f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
		f.anySiteRewards.complete(null);
		resumed.join();
		verify(f.site).giveSiteRewardsAsync(f.user, false, false);
		assertTrue(f.queued.get().isEmpty());
	}

	@Test
	void claimsRefreshOwnerPlaceholderSnapshotBeforeDispatchAndRetryOnlyFailedRefresh() {
		var f = asyncFixture();
		var manager = f.plugin.getUserManager().getDataManager();
		var refreshes = new java.util.concurrent.atomic.AtomicInteger();
		UUID storageId = UUID.fromString(f.user.getUUID());
		doAnswer(call -> {
			assertTrue(f.journal.get().contains("STARTED"));
			if (refreshes.incrementAndGet() == 3) throw new IllegalStateException("sensitive storage failure");
			return null;
		}).when(manager).cacheUser(storageId);
		var replay = f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
		assertEquals(1, refreshes.get(), "AnySite must have a published snapshot");
		f.anySiteRewards.complete(null);
		assertThrows(CompletionException.class, replay::join);
		assertTrue(f.journal.get().contains("READY"));
		correlated(f, f.journal.get(), "Snapshot refresh failed before dispatch");
		assertEquals(3, com.google.gson.JsonParser.parseString(f.journal.get()).getAsJsonObject().get("attempts").getAsInt());
		verify(f.site, never()).giveSiteRewardsAsync(f.user, false, false);
		f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture().join();
		assertEquals(4, refreshes.get());
		assertEquals(4, com.google.gson.JsonParser.parseString(f.journal.get()).getAsJsonObject().get("attempts").getAsInt());
		verify(f.site).giveEverySiteRewardsAsync(f.user, false, false);
		verify(f.site).giveSiteRewardsAsync(f.user, false, false);
		assertTrue(f.queued.get().isEmpty());
	}

	@Test
	void removedSiteBetweenPhasesCannotConsumeVotesOrRepeatEverySite() {
		var f = asyncFixture();
		when(f.plugin.getVoteSiteManager().resolveVoteSite("Site1", true)).thenReturn(f.site, null, f.site);
		var replay = f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
		f.anySiteRewards.complete(null);
		assertThrows(CompletionException.class, replay::join);
		assertEquals(List.of("Site1"), f.queued.get());
		assertTrue(f.journal.get().contains("/site#1"));
		f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture().join();
		verify(f.site).giveEverySiteRewardsAsync(f.user, false, false);
		verify(f.site).giveSiteRewardsAsync(f.user, false, false);
		assertTrue(f.queued.get().isEmpty());
	}

	@Test
	void failedInitialStorageClaimNeverStartsAnyReward() {
		var f = asyncFixture();
		var manager = f.plugin.getUserManager().getDataManager();
		doThrow(new IllegalStateException("unavailable")).when(manager).withAtomicUserTransaction(
				org.mockito.ArgumentMatchers.any(), eq(UserStorage.SQLITE),
				org.mockito.ArgumentMatchers.anyMap(), org.mockito.ArgumentMatchers.any());
		assertThrows(CompletionException.class, () -> f.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture().join());
		assertThrows(CompletionException.class, () -> f.user.offVoteWithCapturedTopVoterIgnoreAsync(false)
				.toCompletableFuture().join());
		diagnostic(f, "Cannot load or prepare offline batch");
		assertEquals(List.of("Site1"), f.queued.get());
		assertFalse(f.user.isOfflineVoteRewardReplayActive());
		verify(f.plugin.getRewardHandler(), never()).giveRewardAsync(org.mockito.ArgumentMatchers.any(),
				org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any());
	}

	@Test
	void sqliteSecondBackendCannotDispatchAfterLosingClaim(@org.junit.jupiter.api.io.TempDir java.nio.file.Path dir) {
		var first = asyncFixture();
		var second = asyncFixture(UUID.randomUUID());
		var schema = offlineSchema();
		UUID id = UUID.fromString(first.user.getUUID());
		// Separate local admission keys simulate independent JVM fences against one physical row.
		try (var one = new SqliteUserBackend(dir, "Users", "Users", schema, SqlBackendLogger.NO_OP);
				var two = new SqliteUserBackend(dir, "Users", "Users", schema, SqlBackendLogger.NO_OP)) {
			var row = one.user(id);
			row.write(UserStorage.SQLITE, "OfflineVotes", new DataValueString("Site1"));
			bind(first, row, false);
			bind(second, two.user(id), false);
			second.anySiteRewards.complete(null);
			var lost = first.user.offVoteWithCapturedTopVoterIgnoreAsync(false, () ->
					second.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture().join());
			assertThrows(CompletionException.class, () -> lost.toCompletableFuture().join());
			verify(first.plugin.getRewardHandler(), never()).giveRewardAsync(org.mockito.ArgumentMatchers.any(),
					org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any());
			verify(second.site).giveSiteRewardsAsync(second.user, false, false);
			assertThrows(IllegalStateException.class, () -> second.user.reconcileOfflineVoteRewardBatch(
					List.of("Site1"), List.of("Site1"), "delivered"));
		}
	}

	private static SqlUserSchema offlineSchema() {
		return SqlUserSchema.builder().column("OfflineVotes", "TEXT", DataType.STRING)
				.column("OfflineVotesRewardPending", "TEXT", DataType.STRING)
				.column("OfflineVoteJournal", "TEXT", DataType.STRING).build();
	}

	@Test
	void readyPreviewAndRawMarkerChangeAtCommit(@org.junit.jupiter.api.io.TempDir java.nio.file.Path dir) {
		var f = asyncFixture();
		UUID id = UUID.fromString(f.user.getUUID());
		try (var backend = new SqliteUserBackend(dir, "Users", "Users", offlineSchema(), SqlBackendLogger.NO_OP)) {
			var row = backend.user(id);
			row.write(UserStorage.SQLITE, "OfflineVotes", new DataValueString("Site1"));
			bind(f, row, false);
			when(f.plugin.getVoteSiteManager().resolveVoteSite("Site1", true)).thenReturn(null);
			var replay = f.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
			f.anySiteRewards.complete(null);
			assertThrows(CompletionException.class, replay::join);
			var manager = f.plugin.getUserManager().getDataManager();
			when(f.plugin.getVotingPluginUserManager().getVotingPluginUser(id, false)).thenReturn(f.user);
			var swap = new java.util.concurrent.atomic.AtomicBoolean();
			doAnswer(call -> {
				var read = call.<java.util.function.BiFunction<UserStorage, SqlUserStorage, ?>>getArgument(1);
				Object snapshot = read.apply(UserStorage.SQLITE, row);
				if (swap.get()) row.write(UserStorage.SQLITE, "OfflineVotesRewardPending", new DataValueString("Site1"));
				return snapshot;
			}).when(manager).withSharedSqlBackend(eq(id), org.mockito.ArgumentMatchers.any());
			var service = new OfflineVoteRewardRecoveryService(f.plugin);
			var result = new AtomicReference<String>();
			service.handle("Console", id.toString(), "status", "", result::set);
			assertTrue(result.get().contains("Automatic resume"));
			assertFalse(result.get().contains("Quarantined"));
			swap.set(true);
			service.handle("Console", id.toString(), "retry", "", result::set);
			assertTrue(result.get().contains("failed"));
			assertTrue(row.readRow(UserStorage.SQLITE).stream().anyMatch(c ->
					c.getName().equalsIgnoreCase("OfflineVotesRewardPending") && "Site1".equals(c.getValue().getString())));
		}
	}

	@Test
	void sqliteRestartAfterFinalAckFailureOnlyCommitsPrefix(@org.junit.jupiter.api.io.TempDir java.nio.file.Path dir) {
		var schema = offlineSchema();
		var first = asyncFixture();
		UUID id = UUID.fromString(first.user.getUUID());
		try (var backend = new SqliteUserBackend(dir, "Users", "Users", schema, SqlBackendLogger.NO_OP)) {
			var row = backend.user(id);
			row.write(UserStorage.SQLITE, "OfflineVotes", new DataValueString("Site1"));
			bind(first, row, true);
			var replay = first.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
			first.user.addOfflineVote("Later");
			first.anySiteRewards.complete(null);
			assertThrows(CompletionException.class, replay::join);
			correlated(first, storedJournal(row), "Queue acknowledgment failed");
			verify(first.site).giveSiteRewardsAsync(first.user, false, false);
		}
		try (var backend = new SqliteUserBackend(dir, "Users", "Users", schema, SqlBackendLogger.NO_OP)) {
			var fresh = asyncFixture();
			var row = backend.user(id);
			bind(fresh, row, false);
			fresh.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture().join();
			verify(fresh.site, never()).giveSiteRewardsAsync(fresh.user, false, false);
			verify(fresh.plugin.getRewardHandler(), never()).giveRewardAsync(org.mockito.ArgumentMatchers.any(),
					org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any());
			assertEquals("Later", row.readRow(UserStorage.SQLITE).stream()
					.filter(c -> c.getName().equalsIgnoreCase("OfflineVotes")).findFirst().orElseThrow().getValue().getString());
		}
	}

	private static String storedJournal(SqlUserStorage row) {
		return row.readRow(UserStorage.SQLITE).stream()
				.filter(c -> c.getName().equalsIgnoreCase("OfflineVoteJournal"))
				.findFirst().orElseThrow().getValue().getString();
	}

	@Test
	void lostResponseAfterCommittedAckNeverReplays(@org.junit.jupiter.api.io.TempDir java.nio.file.Path dir) {
		var first = asyncFixture();
		UUID id = UUID.fromString(first.user.getUUID());
		try (var backend = new SqliteUserBackend(dir, "Users", "Users", offlineSchema(), SqlBackendLogger.NO_OP)) {
			var row = backend.user(id);
			row.write(UserStorage.SQLITE, "OfflineVotes", new DataValueString("Site1"));
			var manager = first.plugin.getUserManager().getDataManager();
			doAnswer(call -> {
				SqlUserStorage.TransactionWork<?> work = call.getArgument(3);
				Object result = row.transaction(UserStorage.SQLITE, work);
				if (storedJournal(row).contains("CLOSED")) throw new IllegalStateException("sensitive response lost");
				return result;
			}).when(manager).withAtomicUserTransaction(org.mockito.ArgumentMatchers.any(), eq(UserStorage.SQLITE),
					org.mockito.ArgumentMatchers.anyMap(), org.mockito.ArgumentMatchers.any());
			var replay = first.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture();
			first.anySiteRewards.complete(null);
			assertThrows(CompletionException.class, replay::join);
			String warning = diagnostic(first, "Queue acknowledgment failed");
			assertTrue(warning.contains("/ack"));
			assertTrue(storedJournal(row).contains("completed"));
			var next = asyncFixture();
			bind(next, row, false);
			next.user.offVoteWithCapturedTopVoterIgnoreAsync(false).toCompletableFuture().join();
			verify(next.plugin.getRewardHandler(), never()).giveRewardAsync(org.mockito.ArgumentMatchers.any(),
					org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any());
			verify(first.site).giveSiteRewardsAsync(first.user, false, false);
		}
	}

	private static void bind(AsyncReplayFixture f, SqlUserStorage row, boolean failAck) {
		var manager = f.plugin.getUserManager().getDataManager();
		doAnswer(call -> {
			SqlUserStorage.TransactionWork<?> work = call.getArgument(3);
			return row.transaction(UserStorage.SQLITE, scope -> {
				Object result = work.run(scope);
				if (failAck && scope.readRow().stream().anyMatch(c -> c.getName().equalsIgnoreCase("OfflineVotes")
						&& "Later".equals(c.getValue().getString()))) throw new java.sql.SQLException("ack unavailable");
				return result;
			});
		}).when(manager).withAtomicUserTransaction(org.mockito.ArgumentMatchers.any(), eq(UserStorage.SQLITE),
				org.mockito.ArgumentMatchers.anyMap(), org.mockito.ArgumentMatchers.any());
	}

	private record AsyncReplayFixture(VotingPluginMain plugin, VotingPluginUser user, VoteSite site,
			AtomicReference<ArrayList<String>> queued,
			AtomicReference<ArrayList<String>> pending,
			CompletableFuture<Void> anySiteRewards, AtomicReference<String> journal) { }

}
