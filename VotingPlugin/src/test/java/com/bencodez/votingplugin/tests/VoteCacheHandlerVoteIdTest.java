package com.bencodez.votingplugin.tests;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.same;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.spy;

import java.util.Collections;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.atomic.AtomicReference;
import java.nio.file.Files;
import java.nio.file.Path;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.google.gson.JsonObject;

import com.bencodez.votingplugin.proxy.OfflineBungeeVote;
import com.bencodez.votingplugin.proxy.bungee.BungeeJsonVoteCache;
import com.bencodez.votingplugin.proxy.bungee.VotingPluginBungee;
import com.bencodez.votingplugin.proxy.cache.DataNode;
import com.bencodez.votingplugin.proxy.cache.IVoteCache;
import com.bencodez.votingplugin.proxy.cache.GsonDataNode;
import com.bencodez.votingplugin.proxy.cache.ProxyOnlineVoteCacheTable;
import com.bencodez.votingplugin.proxy.cache.ProxyTimedVoteCacheTable;
import com.bencodez.votingplugin.proxy.cache.ProxyVoteCacheTable;
import com.bencodez.votingplugin.proxy.cache.VoteCacheHandler;
import com.bencodez.votingplugin.proxy.velocity.VelocityJsonVoteCache;
import com.bencodez.votingplugin.timequeue.VoteTimeQueue;

/**
 * Regression tests for proxy vote identity across caches and delayed processing.
 */
public class VoteCacheHandlerVoteIdTest {
	@Test
	public void sqlImportsCannotLaunderAdmissionProofThroughPrivateFallback() throws Exception {
		assertSqlImportsCannotLaunderAdmissionProof(0);
	}

	@Test
	public void legacyWrappedSqlImportsCannotLaunderAdmissionProofThroughPrivateFallback() throws Exception {
		assertSqlImportsCannotLaunderAdmissionProof(1);
		assertSqlImportsCannotLaunderAdmissionProof(2);
		assertSqlImportsCannotLaunderAdmissionProof(8);
	}

	private void assertSqlImportsCannotLaunderAdmissionProof(int wrappers) throws Exception {
		Path caseDirectory = tempDir.resolve("wrappers-" + wrappers);
		Files.createDirectories(caseDirectory);
		var platform = mock(VotingPluginBungee.class);
		when(platform.getDataFolder()).thenReturn(caseDirectory.toFile());
		var realStorage = new BungeeJsonVoteCache(platform);
		var sqlOwner = newMysqlEnabledLoadHandler(realStorage);
		var totals = new com.bencodez.votingplugin.proxy.VoteTotalsSnapshot(4, 5, 6, 7, 8, 9, 10, 11);
		String numeric = totals.toStorageString();
		totals.setLocalProxyOrigin(true); totals.setLocalOriginProof("independently-synthetic-admission");
		String untrusted = totals.toStorageString();
		for (int i = 0; i < wrappers; i++) {
			numeric = legacyForwardedTotals(numeric, i % 2 == 0);
			untrusted = legacyForwardedTotals(untrusted, i % 2 == 0);
		}
		var serverId = UUID.randomUUID(); var onlineId = UUID.randomUUID(); var timedId = UUID.randomUUID();
		var serverRow = new ProxyVoteCacheTable.VoteRow(1, serverId.toString(), "player-uuid", "Player",
				"Service", 100L, true, false, false, untrusted, false, false, "", "", false, "", "", "server");
		var onlineRow = new ProxyOnlineVoteCacheTable.VoteRow(2, onlineId.toString(), "player-uuid", "Player",
				"Service", 100L, true, false, false, untrusted, false, false, "", "", false, "", "");
		var timedRow = new ProxyTimedVoteCacheTable.TimedVoteRow(3, "Player", "Service", 100L, timedId,
				"player-uuid", false, "", "", untrusted, false, false, false, false, true, "", false,
				"", "", "", "", false, false);
		var serverTable = mock(ProxyVoteCacheTable.class);
		var onlineTable = mock(ProxyOnlineVoteCacheTable.class);
		var timedTable = mock(ProxyTimedVoteCacheTable.class);
		when(serverTable.getAllVotesChecked()).thenReturn(List.of(serverRow));
		when(onlineTable.getAllVotesChecked()).thenReturn(List.of(onlineRow));
		when(timedTable.getAllVotesChecked()).thenReturn(List.of(timedRow));
		setPrivateField(sqlOwner, "voteCacheTable", serverTable);
		setPrivateField(sqlOwner, "onlineVoteCacheTable", onlineTable);
		setPrivateField(sqlOwner, "timedVoteCacheTable", timedTable);
		sqlOwner.load();
		var server = sqlOwner.getVotes("server").get(0);
		var online = sqlOwner.getOnlineVotes("player-uuid").get(0);
		var timed = sqlOwner.getTimeChangeQueue().element();
		assertEquals(numeric, server.getText()); assertEquals(numeric, online.getText());
		assertEquals(numeric, timed.getTotals());
		assertEquals(serverId, server.getVoteId()); assertEquals(onlineId, online.getVoteId());
		assertEquals(timedId, timed.getVoteId()); assertEquals(untrusted, serverRow.getText());
		assertTrue(sqlOwner.prepareCachedVoteBatch("server", false, List.of(server), 1));
		assertTrue(sqlOwner.prepareCachedVoteBatch("player-uuid", true, List.of(online), 1));
		assertFalse(sqlOwner.updateTimeVote(timed)); // An unconfirmed SQL update retains its existing owner.
		assertTrue(sqlOwner.getTimeChangeQueue().contains(timed));
		var privateOwner = newHandler(realStorage); privateOwner.load();
		assertEquals(numeric, privateOwner.getVotes("server").get(0).getText());
		assertEquals(numeric, privateOwner.getOnlineVotes("player-uuid").get(0).getText());
		assertTrue(privateOwner.addTimeVoteToCache(timed)); // A later private-owner handoff is not re-attestation.
		var reloadedPrivateOwner = newHandler(realStorage); reloadedPrivateOwner.load();
		assertEquals(numeric, reloadedPrivateOwner.getTimeChangeQueue().element().getTotals());
	}

	@Test
	public void legacyTwinMatchesOnlyEquivalentNormalizedPayload() throws Exception {
		var owner = newHandler(mock(BungeeJsonVoteCache.class));
		var totals = new com.bencodez.votingplugin.proxy.VoteTotalsSnapshot(1, 2, 3, 4, 5, 6, 7, 8);
		String plain = totals.toStorageString();
		totals.setLocalProxyOrigin(true);
		var emergency = new OfflineBungeeVote((UUID) null, "Alex", "uuid", "Service", 2000L, true,
				totals.toStorageString() + "//vp-occurrence-time:1234");
		emergency.setCachedBatchSourceRowId(42);
		var match = VoteCacheHandler.class.getDeclaredMethod("matchesSqlBatchTwin",
				OfflineBungeeVote.class, OfflineBungeeVote.class, int.class);
		match.setAccessible(true);
		for (long time : List.of(1234L, 1235L)) {
			var sql = new OfflineBungeeVote((UUID) null, "Alex", "uuid", "Service", 2000L, true,
					plain + "//vp-occurrence-time:" + time);
			assertEquals(time == 1234L, match.invoke(owner, emergency, sql, 42));
			assertEquals(false, match.invoke(owner, emergency, sql, 43));
		}
	}

	@Test
	public void legacySqlProofCannotSurviveActualEmergencyTwinAndRestart() throws Exception {
		for (boolean realVote : List.of(false, true)) {
			Path folder = tempDir.resolve(Boolean.toString(realVote));
			Files.createDirectories(folder);
			com.bencodez.votingplugin.tests.neoforge.NeoForgeProxyOriginFixture.create(folder);
			var proxy = new VotingPluginProxyTestImpl();
			proxy.setDataFolder(folder.toFile());
			when(proxy.getConfig().getSpigotServers()).thenReturn(List.of("backend-test"));
			when(proxy.getConfig().getSpigotServerConfiguration("backend-test"))
					.thenReturn(Map.of("ProxySigningKeyFile", "synthetic-proxy-private.key"));
			when(proxy.getConfig().getProxyServerName()).thenReturn("proxy-test");
			var proxyType = com.bencodez.votingplugin.proxy.VotingPluginProxy.class;
			var signersMethod = proxyType.getDeclaredMethod("createProxyOriginSigners",
					com.bencodez.votingplugin.proxy.BungeeMethod.class);
			signersMethod.setAccessible(true);
			var signers = proxyType.getDeclaredField("proxyOriginSigners");
			signers.setAccessible(true);
			signers.set(proxy, signersMethod.invoke(proxy, com.bencodez.votingplugin.proxy.BungeeMethod.MYSQL));
			var id = UUID.randomUUID();
			var totals = new com.bencodez.votingplugin.proxy.VoteTotalsSnapshot(4, 5, 6, 7, 8, 9, 10, 11);
			String numeric = totals.toStorageString();
			var stamp = proxyType.getDeclaredMethod("stampLocalOriginTotals", UUID.class, String.class,
					String.class, String.class, long.class, boolean.class, boolean.class, boolean.class,
					boolean.class, boolean.class, com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class, boolean.class);
			stamp.setAccessible(true);
			stamp.invoke(proxy, id, "雪😀\r\nPlayer", "player-uuid", "Service", 100L, realVote,
					false, false, false, false, totals, true);
			var original = new VoteTimeQueue(id, "雪😀\r\nPlayer", "Service", 100L, false,
					Set.of(), Set.of(), totals.toStorageString(), false, "player-uuid");
			original.setRealVote(realVote);
			var accepts = proxyType.getDeclaredMethod("hasLocalOriginProof", VoteTimeQueue.class);
			accepts.setAccessible(true);
			assertTrue((boolean) accepts.invoke(proxy, original), "positive control: captured real admission proof");
			String tagged = com.bencodez.votingplugin.proxy.VoteOccurrenceMetadata.store(original.getTotals(), 1234L);
			String wrapped = legacyForwardedTotals(tagged, realVote);
			original.setTotals(wrapped);
			var platform = mock(VotingPluginBungee.class);
			when(platform.getDataFolder()).thenReturn(folder.toFile());
			var disk = new BungeeJsonVoteCache(platform);
			disk.markEmergencyJournalUsed();
			disk.addTimedVote(0, original);
			disk.save();
			var sqlOwner = newMysqlEnabledLoadHandler(disk);
			var table = mock(ProxyTimedVoteCacheTable.class);
			when(table.getAllVotesChecked()).thenReturn(List.of(new ProxyTimedVoteCacheTable.TimedVoteRow(
					3, original.getName(), original.getService(), 100L, id, "player-uuid", false, "", "",
					wrapped, false, false, false, false, realVote, "", false, "", "", "", "", false, false)));
			when(table.updateTimedVote(org.mockito.ArgumentMatchers.any())).thenReturn(true);
			setPrivateField(sqlOwner, "timedVoteCacheTable", table);
			sqlOwner.load();
			var loaded = sqlOwner.getTimeChangeQueue().element();
			assertEquals(1, sqlOwner.getTimeChangeQueue().size());
			assertEquals("0", loaded.getTimedVoteCacheJsonKey());
			assertEquals(3, loaded.getTimedVoteCacheRowId());
			assertTrue(sqlOwner.updateTimeVote(loaded), "confirmed SQL update also persists actual emergency twin");
			var privateOwner = newHandler(new BungeeJsonVoteCache(platform));
			privateOwner.load();
			var recovered = privateOwner.getTimeChangeQueue().element();
			String[] decoded = decodeLegacyForwardedTotals(recovered.getTotals());
			assertEquals(Boolean.toString(realVote), decoded[0]);
			recovered.setTotals(decoded[1]);
			recovered.setRealVote(Boolean.parseBoolean(decoded[0]));
			assertEquals(1234L, recovered.getCanonicalOccurrenceTime());
			assertEquals(com.bencodez.votingplugin.proxy.VoteOccurrenceMetadata.store(numeric, 1234L), recovered.getTotals());
			assertEquals(id, recovered.getVoteId());
			assertFalse((boolean) accepts.invoke(proxy, recovered), "shared bytes must not regain signing authority");
		}
	}

	@Test
	public void privateLegacyWrapperAndMalformedSqlValuesRetainTheirExistingMeaning() throws Exception {
		String plain = "v2//4//5//6//7//8//9//10//11";
		for (String raw : List.of(plain, legacyForwardedTotals(plain, false), legacyForwardedTotals(plain, true),
				"\u0000VP-FWD:2:ignored", "\u0000VP-FWD:1:!bad", "\u0000VP-FWD:1", "雪\r\n" + plain)) {
			var owner = newMysqlEnabledLoadHandler(storage);
			var table = mock(ProxyTimedVoteCacheTable.class);
			when(table.getAllVotesChecked()).thenReturn(List.of(new ProxyTimedVoteCacheTable.TimedVoteRow(
					3, "Player", "Service", 100L, UUID.randomUUID(), "player-uuid", false, "", "", raw,
					false, false, false, false, true, "", false, "", "", "", "", false, false)));
			setPrivateField(owner, "timedVoteCacheTable", table);
			owner.load();
			assertEquals(raw, owner.getTimeChangeQueue().element().getTotals());
		}
		var platform = mock(VotingPluginBungee.class);
		when(platform.getDataFolder()).thenReturn(tempDir.toFile());
		var disk = new BungeeJsonVoteCache(platform);
		var totals = com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.parseStorage(plain);
		totals.setLocalProxyOrigin(true); totals.setLocalOriginProof("independently-synthetic-admission");
		String trusted = legacyForwardedTotals(totals.toStorageString(), false);
		var queued = new VoteTimeQueue(UUID.randomUUID(), "Player", "Service", 100L, false,
				Set.of(), Set.of(), trusted, false, "player-uuid");
		assertTrue(newHandler(disk).addTimeVoteToCache(queued));
		var reloaded = newHandler(new BungeeJsonVoteCache(platform)); reloaded.load();
		assertEquals(trusted, reloaded.getTimeChangeQueue().element().getTotals(), "private ownership is not declassified");
	}

	private static String legacyForwardedTotals(String totals, boolean real) {
		return "\u0000VP-FWD:" + (real ? "1:" : "0:") + java.util.Base64.getUrlEncoder().withoutPadding()
				.encodeToString(totals.getBytes(java.nio.charset.StandardCharsets.UTF_8));
	}

	private static String[] decodeLegacyForwardedTotals(String totals) throws Exception {
		var method = com.bencodez.votingplugin.proxy.VotingPluginProxy.class
				.getDeclaredMethod("decodeForwardedQueueTotals", String.class);
		method.setAccessible(true);
		return (String[]) method.invoke(null, totals);
	}

	@Test
	public void legacySqlRowConstructorsPreserveUnknownDelayValidation() {
		ProxyVoteCacheTable.VoteRow server = new ProxyVoteCacheTable.VoteRow(1, "vote", "uuid", "Player",
				"Service", 100L, true, false, false, "totals", false, false, "", "", false, "", "",
				"server");
		ProxyOnlineVoteCacheTable.VoteRow online = new ProxyOnlineVoteCacheTable.VoteRow(2, "vote", "uuid",
				"Player", "Service", 100L, true, false, false, "totals", false, false, "", "", false, "",
				"");
		ProxyTimedVoteCacheTable.TimedVoteRow timed = new ProxyTimedVoteCacheTable.TimedVoteRow(3, "Player",
				"Service", 100L, UUID.randomUUID(), "uuid", false, "", "", "totals", false, false, false,
				false, true, "", false, "", "", "", "", false, false);

		assertEquals(-1, server.getDelayValidation());
		assertEquals(-1, online.getDelayValidation());
		assertEquals(-1, timed.getDelayValidation());
	}

	@TempDir
	Path tempDir;

	private IVoteCache storage;
	private VoteCacheHandler handler;

	@BeforeEach
	public void setUp() throws Exception {
		storage = mock(IVoteCache.class);
		Files.writeString(tempDir.resolve("vote-cache.json"), "{}");
		when(storage.getStoragePath()).thenReturn(tempDir.resolve("vote-cache.json"));
		when(storage.getServerVotes("server")).thenReturn(Collections.emptyList());
		when(storage.getOnlineVotes("player-uuid")).thenReturn(Collections.emptyList());
		handler = newHandler(storage);
	}

	@Test
	public void serverCacheRejectsDuplicateVoteId() {
		UUID voteId = UUID.randomUUID();

		handler.addServerVote("server", vote(voteId, 100L));
		handler.addServerVote("server", vote(voteId, 101L));

		assertEquals(1, handler.getVotes("server").size());
		assertEquals(100L, handler.getVotes("server").get(0).getTime());
		verify(storage).addVote("server", 0, handler.getVotes("server").get(0));
	}

	@Test
	public void onlineCacheRejectsDuplicateVoteId() {
		UUID voteId = UUID.randomUUID();

		handler.addOnlineVote("player-uuid", vote(voteId, 100L));
		handler.addOnlineVote("player-uuid", vote(voteId, 101L));

		assertEquals(1, handler.getOnlineVotes("player-uuid").size());
		verify(storage).addVoteOnline("player-uuid", 0, handler.getOnlineVotes("player-uuid").get(0));
	}

	@Test
	public void concurrentServerDeliveriesReserveVoteIdAtomically() throws Exception {
		UUID voteId = UUID.randomUUID();

		runConcurrently(() -> handler.addServerVote("server", vote(voteId, 100L)),
				() -> handler.addServerVote("server", vote(voteId, 101L)));

		assertEquals(1, handler.getVotes("server").size());
		verify(storage, times(1)).addVote(org.mockito.ArgumentMatchers.eq("server"),
				org.mockito.ArgumentMatchers.anyInt(), org.mockito.ArgumentMatchers.any(OfflineBungeeVote.class));
	}

	@Test
	public void concurrentOnlineDeliveriesReserveVoteIdAtomically() throws Exception {
		UUID voteId = UUID.randomUUID();

		runConcurrently(() -> handler.addOnlineVote("player-uuid", vote(voteId, 100L)),
				() -> handler.addOnlineVote("player-uuid", vote(voteId, 101L)));

		assertEquals(1, handler.getOnlineVotes("player-uuid").size());
		verify(storage, times(1)).addVoteOnline(org.mockito.ArgumentMatchers.eq("player-uuid"),
				org.mockito.ArgumentMatchers.anyInt(), org.mockito.ArgumentMatchers.any(OfflineBungeeVote.class));
	}

	@Test
	public void multiProxyCompletionSurvivesHandlerRestart() {
		UUID voteId = UUID.randomUUID();

		assertTrue(handler.markMultiProxyVoteCompletedDurably(voteId));
		assertTrue(handler.hasMultiProxyVoteCompletion(voteId));

		VoteCacheHandler restarted = newHandler(storage);
		assertTrue(restarted.hasMultiProxyVoteCompletion(voteId));
	}

	@Test
	public void multiProxyCompletionRetirementIsDurableAndIdempotent() {
		UUID voteId = UUID.randomUUID();
		assertTrue(handler.markMultiProxyVoteCompletedDurably(voteId));

		assertTrue(handler.removeMultiProxyVoteCompletion(voteId));
		assertFalse(handler.hasMultiProxyVoteCompletion(voteId));
		assertTrue(handler.removeMultiProxyVoteCompletion(voteId));
	}

	@Test
	public void failedCompletionPublicationDoesNotEvictAnExistingFence() throws Exception {
		Path completionDirectory = tempDir.resolve("vote-cache.json.completed-multiproxy-votes");
		Files.createDirectories(completionDirectory);
		for (int index = 0; index < 4096; index++) {
			Files.writeString(completionDirectory.resolve(UUID.randomUUID().toString()), "existing-" + index);
		}
		UUID blockedVoteId = UUID.randomUUID();
		// A directory at the target path makes the atomic publication fail after
		// staging, exercising the failure window without changing file permissions.
		Files.createDirectory(completionDirectory.resolve(blockedVoteId.toString()));

		assertFalse(handler.markMultiProxyVoteCompletedDurably(blockedVoteId));
		try (java.util.stream.Stream<Path> files = Files.list(completionDirectory)) {
			assertEquals(4096L, files.filter(Files::isRegularFile).count());
		}
		assertTrue(Files.isDirectory(completionDirectory.resolve(blockedVoteId.toString())));
	}

	@Test
	public void completionFencesRemainWhileSenderOutboxesCanRetryIndefinitely() throws Exception {
		Path completionDirectory = tempDir.resolve("vote-cache.json.completed-multiproxy-votes");
		Files.createDirectories(completionDirectory);
		UUID oldestVoteId = UUID.randomUUID();
		Files.writeString(completionDirectory.resolve(oldestVoteId.toString()), oldestVoteId.toString());
		for (int index = 1; index < 4096; index++) {
			UUID voteId = UUID.randomUUID();
			Files.writeString(completionDirectory.resolve(voteId.toString()), voteId.toString());
		}
		UUID newestVoteId = UUID.randomUUID();

		assertTrue(handler.markMultiProxyVoteCompletedDurably(newestVoteId));
		assertTrue(handler.hasMultiProxyVoteCompletion(oldestVoteId));
		assertTrue(handler.hasMultiProxyVoteCompletion(newestVoteId));
		try (java.util.stream.Stream<Path> files = Files.list(completionDirectory)) {
			assertEquals(4097L, files.filter(Files::isRegularFile).count());
		}
	}

	@Test
	public void distinctVoteIdsAreNotCollapsed() {
		handler.addServerVote("server", vote(UUID.randomUUID(), 100L));
		handler.addServerVote("server", vote(UUID.randomUUID(), 101L));

		assertEquals(2, handler.getVotes("server").size());
	}

	@Test
	public void missingVoteIdsRemainLegacyCompatible() {
		handler.addServerVote("server", vote(null, 100L));
		handler.addServerVote("server", vote(null, 101L));

		assertEquals(2, handler.getVotes("server").size());
	}

	@Test
	public void serverVoteIsNotExposedWhenJsonJournalCannotSave() {
		doThrow(new RuntimeException("save failed")).when(storage).save();

		assertFalse(handler.addServerVoteDurably("server", vote(UUID.randomUUID(), 100L)));
		assertTrue(handler.getVotes("server").isEmpty());
	}

	@Test
	public void onlineVoteIsNotExposedWhenJsonJournalCannotSave() {
		doThrow(new RuntimeException("save failed")).when(storage).save();

		assertFalse(handler.addOnlineVoteDurably("player-uuid", vote(UUID.randomUUID(), 100L)));
		assertTrue(handler.getOnlineVotes("player-uuid").isEmpty());
	}

	@Test
	public void failedServerInsertIsPublishedOnlyAfterPersistenceRetrySucceeds() {
		OfflineBungeeVote pending = vote(UUID.randomUUID(), 100L);
		doThrow(new RuntimeException("save failed")).doNothing().when(storage).save();

		assertFalse(handler.addServerVoteDurably("server", pending));
		assertTrue(handler.retainServerVoteForPersistenceRetry("server", pending));
        assertEquals(1, handler.diagnosticPendingPersistenceVoteCount());
		assertTrue(handler.getVotes("server").isEmpty());

		assertTrue(handler.retryPendingVotePersistence());
		assertEquals(List.of(pending), handler.getVotes("server"));
        assertEquals(0, handler.diagnosticPendingPersistenceVoteCount());
	}

	@Test
	public void failedOnlineInsertIsPublishedOnlyAfterPersistenceRetrySucceeds() {
		OfflineBungeeVote pending = vote(UUID.randomUUID(), 100L);
		doThrow(new RuntimeException("save failed")).doNothing().when(storage).save();

		assertFalse(handler.addOnlineVoteDurably("player-uuid", pending));
		assertTrue(handler.retainOnlineVoteForPersistenceRetry("player-uuid", pending));
		assertTrue(handler.getOnlineVotes("player-uuid").isEmpty());

		assertTrue(handler.retryPendingVotePersistence());
		assertEquals(List.of(pending), handler.getOnlineVotes("player-uuid"));
	}

	@Test
	public void failedPersistenceRetryAdmissionIsBoundedAcrossCacheTypes() {
		OfflineBungeeVote first = vote(UUID.randomUUID(), 0L);
		assertTrue(handler.retainServerVoteForPersistenceRetry("server", first));
		for (int i = 1; i < 1024; i++) {
			assertTrue(handler.retainServerVoteForPersistenceRetry("server", vote(UUID.randomUUID(), i)));
		}

		assertFalse(handler.retainOnlineVoteForPersistenceRetry("another-player", vote(UUID.randomUUID(), 1025L)));
		assertTrue(handler.retainServerVoteForPersistenceRetry("server", first));
        assertEquals(1024, handler.diagnosticPendingPersistenceVoteCount());
	}

	@Test
	public void expiredOnlineVoteRemovalKeepsCollidingVoteId() {
		UUID retainedId = UUID.randomUUID();
		OfflineBungeeVote expired = vote(UUID.randomUUID(), 100L);
		OfflineBungeeVote retained = vote(retainedId, 100L);
		handler.addOnlineVote("player-uuid", expired);
		handler.addOnlineVote("player-uuid", retained);

		handler.removeOnlineVotes(new ArrayList<>(List.of(expired)));

		assertEquals(List.of(retained), handler.getOnlineVotes("player-uuid"));
		verify(storage).removeOnlineVote(same(expired));
	}

	@Test
	public void failedExpiredOnlineVoteRemovalKeepsInMemoryEntries() {
		OfflineBungeeVote expired = vote(UUID.randomUUID(), 100L);
		OfflineBungeeVote retained = vote(UUID.randomUUID(), 101L);
		handler = newHandler(storage, false);
		handler.addOnlineVote("player-uuid", expired);
		handler.addOnlineVote("player-uuid", retained);

		handler.removeOnlineVotes(new ArrayList<>(List.of(expired)));

		assertEquals(List.of(expired, retained), handler.getOnlineVotes("player-uuid"));
	}

	@Test
	public void failedDurableServerSaveRollsBackJsonMutationBeforeRetry() throws Exception {
		Path journal = Files.createTempFile("votingplugin-server-rollback", ".json");
		try {
			Files.writeString(journal, "{}");
			ArrayList<String> keys = new ArrayList<>();
			when(storage.getStoragePath()).thenReturn(journal);
			when(storage.getServerVotes("server")).thenAnswer(invocation -> new ArrayList<>(keys));
			org.mockito.Mockito.doAnswer(invocation -> {
				keys.add(String.valueOf(invocation.getArgument(1, Integer.class)));
				return null;
			}).when(storage).addVote(eq("server"), org.mockito.ArgumentMatchers.anyInt(),
					org.mockito.ArgumentMatchers.any(OfflineBungeeVote.class));
			doThrow(new java.io.IOException("save failed")).when(storage).saveDurably();
			org.mockito.Mockito.doAnswer(invocation -> { keys.clear(); return null; }).when(storage).reload();
			handler = newVerifyingHandler(storage);

			assertFalse(handler.addServerVoteDurably("server", vote(UUID.randomUUID(), 100L)));
			assertFalse(handler.addServerVoteDurably("server", vote(UUID.randomUUID(), 101L)));

			verify(storage, times(2)).addVote(eq("server"), eq(0),
					org.mockito.ArgumentMatchers.any(OfflineBungeeVote.class));
			verify(storage, never()).addVote(eq("server"), eq(1),
					org.mockito.ArgumentMatchers.any(OfflineBungeeVote.class));
			verify(storage, times(2)).reload();
		} finally {
			Files.deleteIfExists(journal);
		}
	}

	@Test
	public void failedDurableOnlineSaveRollsBackJsonMutationBeforeRetry() throws Exception {
		Path journal = Files.createTempFile("votingplugin-online-rollback", ".json");
		try {
			Files.writeString(journal, "{}");
			ArrayList<String> keys = new ArrayList<>();
			when(storage.getStoragePath()).thenReturn(journal);
			when(storage.getOnlineVotes("player-uuid")).thenAnswer(invocation -> new ArrayList<>(keys));
			org.mockito.Mockito.doAnswer(invocation -> {
				keys.add(String.valueOf(invocation.getArgument(1, Integer.class)));
				return null;
			}).when(storage).addVoteOnline(eq("player-uuid"), org.mockito.ArgumentMatchers.anyInt(),
					org.mockito.ArgumentMatchers.any(OfflineBungeeVote.class));
			doThrow(new java.io.IOException("save failed")).when(storage).saveDurably();
			org.mockito.Mockito.doAnswer(invocation -> { keys.clear(); return null; }).when(storage).reload();
			handler = newVerifyingHandler(storage);

			assertFalse(handler.addOnlineVoteDurably("player-uuid", vote(UUID.randomUUID(), 100L)));
			assertFalse(handler.addOnlineVoteDurably("player-uuid", vote(UUID.randomUUID(), 101L)));

			verify(storage, times(2)).addVoteOnline(eq("player-uuid"), eq(0),
					org.mockito.ArgumentMatchers.any(OfflineBungeeVote.class));
			verify(storage, never()).addVoteOnline(eq("player-uuid"), eq(1),
					org.mockito.ArgumentMatchers.any(OfflineBungeeVote.class));
			verify(storage, times(2)).reload();
		} finally {
			Files.deleteIfExists(journal);
		}
	}

	@Test
	public void failedRollbackReloadQuarantinesJsonJournal() throws Exception {
		Path journal = Files.createTempFile("votingplugin-quarantined-journal", ".json");
		try {
			Files.writeString(journal, "{}");
			when(storage.getStoragePath()).thenReturn(journal);
			doThrow(new java.io.IOException("save failed")).when(storage).saveDurably();
			doThrow(new IllegalStateException("reload failed")).when(storage).reload();
			handler = newVerifyingHandler(storage);

			assertFalse(handler.addServerVoteDurably("server", vote(UUID.randomUUID(), 100L)));
			assertFalse(handler.addServerVoteDurably("server", vote(UUID.randomUUID(), 101L)));
			handler.removeVote("server", "player-uuid");
			handler.removeVotes("server");
			handler.removeOnlineVotes("player-uuid");
			handler.saveVoteCache();

			verify(storage, times(1)).addVote(eq("server"), eq(0),
					org.mockito.ArgumentMatchers.any(OfflineBungeeVote.class));
			verify(storage, times(1)).saveDurably();
			verify(storage, never()).removeServerVote("server", "player-uuid");
			verify(storage, never()).removeServerVotes("server");
			verify(storage, never()).removeOnlineVotes("player-uuid");
			verify(storage, never()).save();
		} finally {
			Files.deleteIfExists(journal);
		}
	}

	@Test
	public void serverVoteIsNotExposedWhenJsonSaveDoesNotReachDisk() throws Exception {
		Path journal = Files.createTempFile("votingplugin-empty-journal", ".json");
		try {
			Files.writeString(journal, "{}");
			when(storage.getStoragePath()).thenReturn(journal);
			handler = newVerifyingHandler(storage);

			assertFalse(handler.addServerVoteDurably("server", vote(UUID.randomUUID(), 100L)));
			assertTrue(handler.getVotes("server").isEmpty());
			verify(storage).reload();
		} finally {
			Files.deleteIfExists(journal);
		}
	}

	@Test
	public void serverVoteUpdateIsRejectedWhenJsonSaveDoesNotReachDisk() throws Exception {
		Path journal = Files.createTempFile("votingplugin-empty-update-journal", ".json");
		try {
			Files.writeString(journal, "{}");
			DataNode voteNode = mock(DataNode.class);
			when(voteNode.isObject()).thenReturn(true);
			stubString(voteNode, "UUID", "player-uuid");
			stubString(voteNode, "Service", "Service");
			stubLong(voteNode, "Time", 100L);
			stubString(voteNode, "Name", "Player");
			stubString(voteNode, "Text", "totals");
			stubBoolean(voteNode, "Real", true);
			when(storage.getStoragePath()).thenReturn(journal);
			when(storage.getServerVotes("server")).thenReturn(List.of("4"));
			when(storage.getServerVotes("server", "4")).thenReturn(voteNode, (DataNode) null);
			handler = newVerifyingHandler(storage);
			OfflineBungeeVote updated = vote(null, 100L);

			assertFalse(handler.updateServerVote("server", updated));
			verify(storage).reload();
		} finally {
			Files.deleteIfExists(journal);
		}
	}

	@Test
	public void currentVoteIdKeyLoadsFromJsonCache() {
		UUID voteId = UUID.randomUUID();
		handler = handlerForStoredVote("VoteId", voteId);

		handler.load();

		assertEquals(voteId, handler.getVotes("server").get(0).getVoteId());
	}

	@Test
	public void jsonCachePreservesProxyDelayValidationAcrossRestart() {
		VotingPluginBungee plugin = mock(VotingPluginBungee.class);
		when(plugin.getDataFolder()).thenReturn(tempDir.toFile());
		BungeeJsonVoteCache durableStorage = new BungeeJsonVoteCache(plugin);
		VoteCacheHandler writer = newHandler(durableStorage);
		OfflineBungeeVote serverVote = vote(UUID.randomUUID(), 100L);
		serverVote.setDelayValidated(true);
		OfflineBungeeVote onlineVote = vote(UUID.randomUUID(), 101L);
		onlineVote.setDelayValidated(false);

		assertTrue(writer.addServerVoteDurably("server", serverVote));
		assertTrue(writer.addOnlineVoteDurably("player-uuid", onlineVote));

		VoteCacheHandler restarted = newHandler(new BungeeJsonVoteCache(plugin));
		restarted.load();
		OfflineBungeeVote restoredServer = restarted.getVotes("server").get(0);
		OfflineBungeeVote restoredOnline = restarted.getOnlineVotes("player-uuid").get(0);
		assertTrue(restoredServer.isDelayValidationKnown());
		assertTrue(restoredServer.isDelayValidated());
		assertTrue(restoredServer.isQueueClassificationKnown());
		assertTrue(restoredOnline.isDelayValidationKnown());
		assertFalse(restoredOnline.isDelayValidated());
		assertTrue(restoredOnline.isQueueClassificationKnown());
	}

	@Test
	public void legacyJsonCacheRetainsTimestampCompatibilityClassification() throws Exception {
		VotingPluginBungee plugin = mock(VotingPluginBungee.class);
		when(plugin.getDataFolder()).thenReturn(tempDir.toFile());
		Files.writeString(tempDir.resolve("votecache.json"), """
				{"VoteCache":{"server":{"0":{"Name":"Player","Service":"Service","UUID":"player-uuid","Time":100}}}}
				""");

		VoteCacheHandler restarted = newHandler(new BungeeJsonVoteCache(plugin));
		restarted.load();

		OfflineBungeeVote restored = restarted.getVotes("server").get(0);
		assertFalse(restored.isQueueClassificationKnown());
		assertFalse(restored.isDelayValidationKnown());
	}

	@Test
	public void legacyMySqlEmergencyRowsAreIgnoredWithoutJournalMarker() throws Exception {
		VotingPluginBungee plugin = mock(VotingPluginBungee.class);
		when(plugin.getDataFolder()).thenReturn(tempDir.toFile());
		Path cacheFile = tempDir.resolve("votecache.json");
		Files.writeString(cacheFile, """
				{"VoteCache":{"server":{"0":{"Name":"Player","Service":"Service","UUID":"player-uuid","Time":100}}},
				"OnlineCache":{"player-uuid":{"0":{"Name":"Player","Service":"Service","UUID":"player-uuid","Time":100}}},
				"TimedVoteCache":{"0":{"Name":"Player","Service":"Service","Time":100}}}
				""");
		BungeeJsonVoteCache durableStorage = new BungeeJsonVoteCache(plugin);
		VoteCacheHandler mysqlEnabled = newMysqlEnabledLoadHandler(durableStorage);

		mysqlEnabled.load();

		assertTrue(mysqlEnabled.getVotes("server").isEmpty());
		assertTrue(mysqlEnabled.getOnlineVotes("player-uuid").isEmpty());
		assertTrue(mysqlEnabled.getTimeChangeQueue().isEmpty());
	}

	@Test
	public void markedMySqlEmergencyRowsAreRecoveredFromJournal() throws Exception {
		VotingPluginBungee plugin = mock(VotingPluginBungee.class);
		when(plugin.getDataFolder()).thenReturn(tempDir.toFile());
		Path cacheFile = tempDir.resolve("votecache.json");
		Files.writeString(cacheFile, """
				{"VoteCache":{"server":{"0":{"Name":"Player","Service":"Service","UUID":"player-uuid","Time":100}}},
				"OnlineCache":{"player-uuid":{"0":{"Name":"Player","Service":"Service","UUID":"player-uuid","Time":100}}},
				"TimedVoteCache":{"0":{"Name":"Player","Service":"Service","Time":100}}}
				""");
		BungeeJsonVoteCache durableStorage = new BungeeJsonVoteCache(plugin);
		durableStorage.markEmergencyJournalUsed();
		VoteCacheHandler mysqlEnabled = newMysqlEnabledLoadHandler(durableStorage);

		mysqlEnabled.load();

		assertEquals(1, mysqlEnabled.getVotes("server").size());
		assertEquals(1, mysqlEnabled.getOnlineVotes("player-uuid").size());
		assertEquals(1, mysqlEnabled.getTimeChangeQueue().size());
	}

	@Test
	public void legacyRowsNeverImportAfterMySqlStartsEmergencyJournal() throws Exception {
		VotingPluginBungee plugin = mock(VotingPluginBungee.class);
		when(plugin.getDataFolder()).thenReturn(tempDir.toFile());
		Path cacheFile = tempDir.resolve("votecache.json");
		Files.writeString(cacheFile, """
				{"VoteCache":{"server":{"0":{"Name":"LegacyPlayer","Service":"Service","UUID":"legacy-uuid","Time":100}}},
				"OnlineCache":{"legacy-uuid":{"0":{"Name":"LegacyPlayer","Service":"Service","UUID":"legacy-uuid","Time":100}}},
				"TimedVoteCache":{"0":{"Name":"LegacyPlayer","Service":"Service","Time":100}}}
				""");
		BungeeJsonVoteCache durableStorage = new BungeeJsonVoteCache(plugin);
		VoteCacheHandler writer = newMysqlEnabledLoadHandler(durableStorage);

		assertTrue(writer.addServerVoteDurably("server-new",
				new OfflineBungeeVote(UUID.randomUUID(), "NewPlayer", "new-uuid", "Service", 200L, true, "")));
		assertTrue(writer.addOnlineVoteDurably("new-uuid",
				new OfflineBungeeVote(UUID.randomUUID(), "NewPlayer", "new-uuid", "Service", 200L, true, "")));
		VoteTimeQueue emergencyTimed = new VoteTimeQueue(UUID.randomUUID(), "NewPlayer", "Service", 300L);
		emergencyTimed.setUuid("new-uuid");
		assertTrue(writer.addTimeVoteToCache(emergencyTimed));

		VoteCacheHandler restarted = newMysqlEnabledLoadHandler(durableStorage);
		restarted.load();

		assertEquals(1, restarted.getVotes("server-new").size());
		assertTrue(restarted.getVotes("server").isEmpty());
		assertEquals(1, restarted.getOnlineVotes("new-uuid").size());
		assertTrue(restarted.getOnlineVotes("legacy-uuid").isEmpty());
		assertEquals(1, restarted.getTimeChangeQueue().size());
		assertEquals("new-uuid", restarted.getTimeChangeQueue().element().getUuid());
	}

	@Test
	public void legacyVoteIdKeyLoadsFromJsonCache() {
		UUID voteId = UUID.randomUUID();
		handler = handlerForStoredVote("VoteID", voteId);

		handler.load();

		assertEquals(voteId, handler.getVotes("server").get(0).getVoteId());
	}

	@Test
	public void legacyJsonCacheEntryStillNeedsItsBroadcast() {
		UUID voteId = UUID.randomUUID();
		handler = handlerForStoredVote("VoteId", voteId);

		handler.load();

		assertFalse(handler.getVotes("server").get(0).isBroadcastForwarded());
	}

	@Test
	public void forwardedBroadcastStateLoadsFromJsonCache() {
		UUID voteId = UUID.randomUUID();
		handler = handlerForStoredVote("VoteId", voteId, true);

		handler.load();

		assertTrue(handler.getVotes("server").get(0).isBroadcastForwarded());
	}

	@Test
	public void timedVoteIsPersistedImmediatelyWithItsId() {
		UUID voteId = UUID.randomUUID();
		VoteTimeQueue queued = new VoteTimeQueue(voteId, "Player", "Service", 100L);
		handler.addTimeVoteToCache(queued);

		verify(storage).addTimedVote(eq(0), same(queued));
		verify(storage).save();
		assertEquals(voteId, handler.getTimeChangeQueue().element().getVoteId());
	}

	@Test
	public void legacyTimedVoteIdIsDurableBeforeReliableForwarding() {
		VoteTimeQueue queued = new VoteTimeQueue("Player", "Service", 100L);
		queued.setTimedVoteCacheJsonKey("2");
		JsonObject legacyJson = new JsonObject();
		legacyJson.addProperty("Name", "Player");
		legacyJson.addProperty("Service", "Service");
		legacyJson.addProperty("Time", 100L);
		AtomicReference<DataNode> stored = new AtomicReference<>(new GsonDataNode(legacyJson));
		when(storage.getTimedVoteCache()).thenReturn(List.of("2"));
		when(storage.getTimedVoteCache("2")).thenAnswer(ignored -> stored.get());
		org.mockito.Mockito.doAnswer(invocation -> {
			stored.set(timedVoteNode(invocation.getArgument(1)));
			return null;
		}).when(storage).addTimedVote(eq(2), org.mockito.ArgumentMatchers.any(VoteTimeQueue.class));
		UUID voteId = UUID.randomUUID();

		assertTrue(handler.assignLegacyTimeVoteId(queued, voteId));
		assertEquals(voteId, queued.getVoteId());
		assertEquals(voteId.toString(), stored.get().get("VoteId").asString());
		verify(storage).save();
	}

	@Test
	public void identicalLegacyTimedJsonRowsKeepDistinctIdsAndDeleteIndividually() throws Exception {
		VotingPluginBungee plugin = mock(VotingPluginBungee.class);
		when(plugin.getDataFolder()).thenReturn(tempDir.toFile());
		Files.writeString(tempDir.resolve("votecache.json"), """
				{"TimedVoteCache":{"0":{"Name":"Player","Service":"Service","Time":100,"UUID":"player-uuid"},
				"1":{"Name":"Player","Service":"Service","Time":100,"UUID":"player-uuid"}}}
				""");
		BungeeJsonVoteCache durableStorage = new BungeeJsonVoteCache(plugin);

		VoteCacheHandler durableHandler = newVerifyingHandler(durableStorage);
		durableHandler.load();
		VoteTimeQueue first = durableHandler.getTimeChangeQueue().stream()
				.filter(vote -> "0".equals(vote.getTimedVoteCacheJsonKey())).findFirst().orElseThrow();
		VoteTimeQueue second = durableHandler.getTimeChangeQueue().stream()
				.filter(vote -> "1".equals(vote.getTimedVoteCacheJsonKey())).findFirst().orElseThrow();
		UUID firstId = first.legacyTimedVoteId();
		UUID secondId = second.legacyTimedVoteId();

		assertNotEquals(firstId, secondId);
		assertEquals(firstId, first.legacyTimedVoteId());
		assertTrue(durableHandler.assignLegacyTimeVoteId(first, firstId));
		assertTrue(durableHandler.assignLegacyTimeVoteId(second, secondId));
		assertTrue(durableHandler.removeTimeVote(first));

		assertFalse(durableStorage.getTimedVoteCache().contains("0"));
		assertTrue(durableStorage.getTimedVoteCache().contains("1"));
		assertEquals(secondId.toString(), durableStorage.getTimedVoteCache("1").get("VoteId").asString());
	}

	@Test
	public void legacySqlAndJsonTimedRowsRemainDistinctWithoutVoteIds() throws Exception {
		DataNode jsonVote = mock(DataNode.class);
		when(storage.hasEmergencyJournalMarker()).thenReturn(true);
		when(storage.getTimedVoteCache()).thenReturn(List.of("2"));
		when(storage.getTimedVoteCache("2")).thenReturn(jsonVote);
		when(storage.getServers()).thenReturn(Collections.emptyList());
		when(storage.getPlayers()).thenReturn(Collections.emptyList());
		when(jsonVote.isObject()).thenReturn(true);
		stubString(jsonVote, "Name", "Player");
		stubString(jsonVote, "Service", "Service");
		stubLong(jsonVote, "Time", 100L);

		VoteTimeQueue sqlVote = legacyTimedVote();
		sqlVote.setTimedVoteCacheRowId(41);
		handler.getTimeChangeQueue().add(sqlVote);
		var loadEmergencyVotes = VoteCacheHandler.class.getDeclaredMethod("loadJsonEmergencyVotes", java.util.Set.class, java.util.Set.class);
		loadEmergencyVotes.setAccessible(true);

		loadEmergencyVotes.invoke(handler, java.util.Set.of(), java.util.Set.of());

		assertEquals(2, handler.getTimeChangeQueue().size());
		VoteTimeQueue jsonLoaded = handler.getTimeChangeQueue().stream()
				.filter(vote -> "2".equals(vote.getTimedVoteCacheJsonKey())).findFirst().orElseThrow();
		assertNull(jsonLoaded.getVoteId());
		assertEquals(-1, jsonLoaded.getTimedVoteCacheRowId());
	}

	@Test
	public void identicalLegacyServerJsonRowsKeepDistinctEntryIdentitiesAndDeleteIndividually() throws Exception {
		VotingPluginBungee plugin = mock(VotingPluginBungee.class);
		when(plugin.getDataFolder()).thenReturn(tempDir.toFile());
		Files.writeString(tempDir.resolve("votecache.json"), """
				{"VoteCache":{"server":{"0":{"Name":"Player","Service":"Service","UUID":"player-uuid","Time":100},
				"1":{"Name":"Player","Service":"Service","UUID":"player-uuid","Time":100}}}}
				""");
		BungeeJsonVoteCache durableStorage = new BungeeJsonVoteCache(plugin);
		VoteCacheHandler durableHandler = newVerifyingHandler(durableStorage);

		durableHandler.load();
		OfflineBungeeVote first = durableHandler.getVotes("server").stream()
				.filter(vote -> "0".equals(vote.getServerVoteCacheJsonKey())).findFirst().orElseThrow();
		OfflineBungeeVote second = durableHandler.getVotes("server").stream()
				.filter(vote -> "1".equals(vote.getServerVoteCacheJsonKey())).findFirst().orElseThrow();

		assertEquals(2, durableHandler.getVotes("server").size());
		durableHandler.removeServerVotes("server", new ArrayList<>(List.of(first)));

		assertFalse(durableStorage.getServerVotes("server").contains("0"));
		assertTrue(durableStorage.getServerVotes("server").contains("1"));
		assertEquals("1", second.getServerVoteCacheJsonKey());
	}

	@Test
	public void expirationDoesNotReuseAJsonEntryKeyAcrossServers() throws Exception {
		VotingPluginBungee plugin = mock(VotingPluginBungee.class);
		when(plugin.getDataFolder()).thenReturn(tempDir.toFile());
		long expired = System.currentTimeMillis() - java.util.concurrent.TimeUnit.DAYS.toMillis(2);
		long current = System.currentTimeMillis();
		Files.writeString(tempDir.resolve("votecache.json"), """
				{"VoteCache":{"server-a":{"0":{"Name":"A","Service":"Service","UUID":"player-a","Time":%d}},
				"server-b":{"0":{"Name":"B","Service":"Service","UUID":"player-b","Time":%d}}}}
				""".formatted(expired, current));
		BungeeJsonVoteCache durableStorage = new BungeeJsonVoteCache(plugin);
		VoteCacheHandler durableHandler = newVerifyingHandler(durableStorage);
		durableHandler.load();

		durableHandler.checkVoteCacheTime(1);

		assertTrue(durableStorage.getServerVotes("server-a") == null
				|| durableStorage.getServerVotes("server-a").isEmpty());
		assertTrue(durableStorage.getServerVotes("server-b").contains("0"));
		assertEquals(1, durableHandler.getVotes("server-b").size());
	}

	@Test
	public void identicalLegacyOnlineJsonRowsKeepDistinctEntryIdentitiesAndDeleteIndividually() throws Exception {
		VotingPluginBungee plugin = mock(VotingPluginBungee.class);
		when(plugin.getDataFolder()).thenReturn(tempDir.toFile());
		Files.writeString(tempDir.resolve("votecache.json"), """
				{"OnlineCache":{"player-uuid":{"0":{"Name":"Player","Service":"Service","UUID":"player-uuid","Time":100},
				"1":{"Name":"Player","Service":"Service","UUID":"player-uuid","Time":100}}}}
				""");
		BungeeJsonVoteCache durableStorage = new BungeeJsonVoteCache(plugin);
		VoteCacheHandler durableHandler = newVerifyingHandler(durableStorage);

		durableHandler.load();
		OfflineBungeeVote first = durableHandler.getOnlineVotes("player-uuid").stream()
				.filter(vote -> "0".equals(vote.getOnlineVoteCacheJsonKey())).findFirst().orElseThrow();
		OfflineBungeeVote second = durableHandler.getOnlineVotes("player-uuid").stream()
				.filter(vote -> "1".equals(vote.getOnlineVoteCacheJsonKey())).findFirst().orElseThrow();

		assertEquals(2, durableHandler.getOnlineVotes("player-uuid").size());
		assertTrue(durableHandler.tryRemoveOnlineVote("player-uuid", first));

		assertFalse(durableStorage.getOnlineVotes("player-uuid").contains("0"));
		assertTrue(durableStorage.getOnlineVotes("player-uuid").contains("1"));
		assertEquals("1", second.getOnlineVoteCacheJsonKey());
	}

	@Test
	public void onlineJsonEntryKeysAreScopedToTheirPlayer() throws Exception {
		VotingPluginBungee plugin = mock(VotingPluginBungee.class);
		when(plugin.getDataFolder()).thenReturn(tempDir.toFile());
		Files.writeString(tempDir.resolve("votecache.json"), """
				{"OnlineCache":{"player-a":{"0":{"Name":"A","Service":"Service","UUID":"player-a","Time":100}},
				"player-b":{"0":{"Name":"B","Service":"Service","UUID":"player-b","Time":100}}}}
				""");
		BungeeJsonVoteCache durableStorage = new BungeeJsonVoteCache(plugin);
		VoteCacheHandler durableHandler = newVerifyingHandler(durableStorage);
		durableHandler.load();
		OfflineBungeeVote playerB = durableHandler.getOnlineVotes("player-b").get(0);

		assertTrue(durableHandler.tryRemoveOnlineVote("player-b", playerB));

		assertTrue(durableStorage.getOnlineVotes("player-a").contains("0"));
		assertFalse(durableStorage.getOnlineVotes("player-b").contains("0"));
	}

	@Test
	public void unpairedLegacyServerSqlRowDoesNotDeleteJsonRows() throws Exception {
		OfflineBungeeVote sqlVote = vote(null, 100L);
		sqlVote.setServerVoteCacheRowId(41);
		cachedVotes(handler, "cachedVotes").put("server", new ArrayList<>(List.of(sqlVote)));
		ProxyVoteCacheTable sql = mock(ProxyVoteCacheTable.class);
		when(sql.tryRemoveVote(same(sqlVote), eq("server"))).thenReturn(true);
		setPrivateField(handler, "useMySQL", true);
		setPrivateField(handler, "voteCacheTable", sql);

		handler.removeServerVotes("server", new ArrayList<>(List.of(sqlVote)));

		verify(storage, never()).removeVote(eq("server"), same(sqlVote));
		assertTrue(handler.getVotes("server").isEmpty());
	}

	@Test
	public void unpairedLegacyOnlineSqlRowDoesNotDeleteJsonRows() throws Exception {
		OfflineBungeeVote sqlVote = vote(null, 100L);
		sqlVote.setOnlineVoteCacheRowId(42);
		cachedVotes(handler, "cachedOnlineVotes").put("player-uuid", new ArrayList<>(List.of(sqlVote)));
		ProxyOnlineVoteCacheTable sql = mock(ProxyOnlineVoteCacheTable.class);
		when(sql.tryRemoveVote(same(sqlVote))).thenReturn(true);
		setPrivateField(handler, "useMySQL", true);
		setPrivateField(handler, "onlineVoteCacheTable", sql);

		assertTrue(handler.tryRemoveOnlineVote("player-uuid", sqlVote));

		verify(storage, never()).removeOnlineVote(same(sqlVote));
		assertTrue(handler.getOnlineVotes("player-uuid").isEmpty());
	}

	@Test
	public void identicalLegacyTimedSqlRowsUsePrimaryKeysForDistinctStableIds() {
		VoteTimeQueue first = legacyTimedVote();
		VoteTimeQueue second = legacyTimedVote();
		first.setTimedVoteCacheRowId(41);
		second.setTimedVoteCacheRowId(42);

		assertNotEquals(first.legacyTimedVoteId(), second.legacyTimedVoteId());
		assertEquals(first.legacyTimedVoteId(), first.legacyTimedVoteId());
	}

	@Test
	public void timedVoteDeliveryStateIsUpdatedByVoteId() {
		UUID voteId = UUID.randomUUID();
		DataNode stored = mock(DataNode.class);
		when(stored.isObject()).thenReturn(true);
		stubString(stored, "VoteId", voteId.toString());
		when(storage.getTimedVoteCache()).thenReturn(List.of("2"));
		when(storage.getTimedVoteCache("2")).thenReturn(stored);
		VoteTimeQueue queued = new VoteTimeQueue(voteId, "Player", "Service", 100L, true,
				Set.of("Server1"), Set.of("Server1"));

		handler.updateTimeVote(queued);

		verify(storage).addTimedVote(2, queued);
		verify(storage).save();
	}

	@Test
	public void timedVoteSqlTwinRejectsJsonOnlyDeliveryUpdate() throws Exception {
		UUID voteId = UUID.randomUUID();
		VoteTimeQueue queued = new VoteTimeQueue(voteId, "Player", "Service", 100L);
		queued.setTimedVoteCacheRowId(42);
		queued.setTimedVoteCacheJsonKey("2");
		DataNode stored = mock(DataNode.class);
		when(stored.isObject()).thenReturn(true);
		stubString(stored, "VoteId", voteId.toString());
		when(storage.getTimedVoteCache()).thenReturn(List.of("2"));
		when(storage.getTimedVoteCache("2")).thenReturn(stored);
		ProxyTimedVoteCacheTable sql = mock(ProxyTimedVoteCacheTable.class);
		when(sql.updateTimedVote(queued)).thenReturn(false);
		setPrivateField(handler, "useMySQL", true);
		setPrivateField(handler, "timedVoteCacheTable", sql);

		assertFalse(handler.updateTimeVote(queued));

		verify(sql).updateTimedVote(queued);
		verify(storage, never()).addTimedVote(org.mockito.ArgumentMatchers.anyInt(), same(queued));
	}

	@Test
	public void rejectedSqlTimedRowRecoversEmergencyDecisionAndCompletionAfterRestart() throws Exception {
		VotingPluginBungee plugin = mock(VotingPluginBungee.class);
		when(plugin.getDataFolder()).thenReturn(tempDir.toFile());
		BungeeJsonVoteCache durableStorage = new BungeeJsonVoteCache(plugin);
		UUID id = UUID.randomUUID();
		String uuid = UUID.randomUUID().toString();
		VoteTimeQueue queued = new VoteTimeQueue(id, "Player", "Service", 100L);
		queued.setUuid(uuid);
		queued.setTimedVoteCacheRowId(42);
		queued.setHttpBroadcastDeliveryId("backend-a", UUID.randomUUID().toString());
		String metadata = com.bencodez.votingplugin.proxy.VotingPluginWire.REWARD_ROUTING_MODE_KEY + ":single";
		queued.setHttpBroadcastDeliveryId(metadata, id.toString());
		queued.markDelayRejected();
		assertFalse(queued.hasPendingHttpBroadcastDeliveryIds());
		assertEquals(id.toString(), queued.getHttpBroadcastDeliveryId(metadata));
		queued.setProcessed(true);

		VoteCacheHandler first = newVerifyingHandler(durableStorage);
		ProxyTimedVoteCacheTable sql = mock(ProxyTimedVoteCacheTable.class);
		when(sql.updateTimedVote(queued)).thenReturn(false);
		setPrivateField(first, "useMySQL", true);
		setPrivateField(first, "timedVoteCacheTable", sql);
		assertTrue(first.updateTimeVote(queued));

		VoteCacheHandler restarted = newMysqlEnabledLoadHandler(new BungeeJsonVoteCache(plugin));
		ProxyTimedVoteCacheTable staleSql = mock(ProxyTimedVoteCacheTable.class);
		when(staleSql.getAllVotesChecked()).thenReturn(List.of(new ProxyTimedVoteCacheTable.TimedVoteRow(42,
				"Player", "Service", 100L, id, uuid, false, "", "", "", false)));
		setPrivateField(restarted, "timedVoteCacheTable", staleSql);
		restarted.load();
		assertEquals(1, restarted.getTimeChangeQueue().size());
		VoteTimeQueue recovered = restarted.getTimeChangeQueue().element();
		assertEquals(42, recovered.getTimedVoteCacheRowId());
		assertTrue(recovered.isDelayRejected());
		assertTrue(recovered.isProcessed());
		assertTrue(recovered.isDeliveryStateDirty());
	}

	@Test
	public void timedVoteSqlTwinRejectsJsonOnlyRemoval() throws Exception {
		UUID voteId = UUID.randomUUID();
		VoteTimeQueue queued = new VoteTimeQueue(voteId, "Player", "Service", 100L);
		queued.setTimedVoteCacheRowId(42);
		queued.setTimedVoteCacheJsonKey("2");
		handler.getTimeChangeQueue().add(queued);
		DataNode stored = mock(DataNode.class);
		when(stored.isObject()).thenReturn(true);
		stubString(stored, "VoteId", voteId.toString());
		when(storage.getTimedVoteCache()).thenReturn(List.of("2"));
		when(storage.getTimedVoteCache("2")).thenReturn(stored);
		ProxyTimedVoteCacheTable sql = mock(ProxyTimedVoteCacheTable.class);
		when(sql.removeVote(queued)).thenReturn(false);
		setPrivateField(handler, "useMySQL", true);
		setPrivateField(handler, "timedVoteCacheTable", sql);

		assertFalse(handler.removeTimeVote(queued));

		assertTrue(handler.getTimeChangeQueue().contains(queued));
		verify(sql).removeVote(queued);
		verify(storage, never()).removeTimedVotes();
	}

	@Test
	public void serverVoteSqlTwinRejectsJsonOnlyDeliveryUpdate() throws Exception {
		OfflineBungeeVote vote = vote(UUID.randomUUID(), 100L);
		vote.setServerVoteCacheRowId(41);
		vote.setServerVoteCacheJsonKey("4");
		DataNode stored = mock(DataNode.class);
		when(stored.isObject()).thenReturn(true);
		when(storage.getServerVotes("server")).thenReturn(List.of("4"));
		when(storage.getServerVotes("server", "4")).thenReturn(stored);
		ProxyVoteCacheTable sql = mock(ProxyVoteCacheTable.class);
		when(sql.updateProxyBroadcastState(vote, "server")).thenReturn(false);
		setPrivateField(handler, "useMySQL", true);
		setPrivateField(handler, "voteCacheTable", sql);

		assertFalse(handler.updateServerVote("server", vote));

		verify(sql).updateProxyBroadcastState(vote, "server");
		verify(storage, never()).addVote(eq("server"), org.mockito.ArgumentMatchers.anyInt(), same(vote));
	}

	@Test
	public void onlineVoteSqlTwinRejectsJsonOnlyDeliveryUpdate() throws Exception {
		OfflineBungeeVote vote = vote(UUID.randomUUID(), 100L);
		vote.setOnlineVoteCacheRowId(42);
		vote.setOnlineVoteCacheJsonKey("3");
		DataNode stored = mock(DataNode.class);
		when(stored.isObject()).thenReturn(true);
		when(storage.getOnlineVotes("player-uuid")).thenReturn(List.of("3"));
		when(storage.getOnlineVotes("player-uuid", "3")).thenReturn(stored);
		ProxyOnlineVoteCacheTable sql = mock(ProxyOnlineVoteCacheTable.class);
		when(sql.updateProxyBroadcastState(vote)).thenReturn(false);
		setPrivateField(handler, "useMySQL", true);
		setPrivateField(handler, "onlineVoteCacheTable", sql);

		assertFalse(handler.updateOnlineVote("player-uuid", vote));

		verify(sql).updateProxyBroadcastState(vote);
		verify(storage, never()).addVoteOnline(eq("player-uuid"), org.mockito.ArgumentMatchers.anyInt(), same(vote));
	}

	@Test
	public void timedVoteAcknowledgementOutboxSurvivesHandlerRestart() {
		UUID voteId = UUID.randomUUID();
		VoteTimeQueue queued = new VoteTimeQueue(voteId, "Player", "Service", 100L, true,
				Set.of("backend-1"), Set.of("backend-1"), "totals", false, false, "player-uuid",
				Map.of("backend-1", "00000000-0000-0000-0000-000000000181"));
		queued.requireMultiProxyAcknowledgements("origin-proxy", Set.of("backend-1"));
		queued.setMultiProxyLegacyPendingRecipients(Set.of("legacy-proxy"));
		queued.acknowledgeMultiProxyRecipient("backend-1");
		queued.acknowledgeMultiProxyRetirement("backend-1");
		handler.addTimeVoteToCache(queued);

		when(storage.getTimedVoteCache()).thenReturn(List.of("0"));
		when(storage.getTimedVoteCache("0")).thenReturn(timedVoteNode(queued));
		VoteCacheHandler restarted = newHandler(storage);
		restarted.load();

		VoteTimeQueue recovered = restarted.getTimeChangeQueue().element();
		assertEquals(voteId, recovered.getVoteId());
		assertTrue(recovered.isMultiProxyForwardingRequired());
		assertEquals(Set.of("backend-1"), recovered.getMultiProxyRecipients());
		assertEquals(Set.of("legacy-proxy"), recovered.getMultiProxyLegacyPendingRecipients());
		assertTrue(recovered.hasCompletedMultiProxyRetirements());
		assertEquals("00000000-0000-0000-0000-000000000181",
				recovered.getHttpBroadcastDeliveryId("backend-1"));
	}

	@Test
	public void timedVoteIsRemovedFromMemoryOnlyAfterJsonSaveSucceeds() throws Exception {
		VoteTimeQueue queued = new VoteTimeQueue(UUID.randomUUID(), "Player", "Service", 100L);
		assertTrue(handler.addTimeVoteToCache(queued));

		assertTrue(handler.removeTimeVote(queued));

		assertTrue(handler.getTimeChangeQueue().isEmpty());
		verify(storage).saveDurably();
	}

	@Test
	public void timedVoteRemainsQueuedWhenJsonDeleteCannotBeSaved() throws Exception {
		VoteTimeQueue queued = new VoteTimeQueue(UUID.randomUUID(), "Player", "Service", 100L);
		assertTrue(handler.addTimeVoteToCache(queued));
		doThrow(new java.io.IOException("save failed")).when(storage).saveDurably();

		assertFalse(handler.removeTimeVote(queued));

		assertTrue(handler.getTimeChangeQueue().contains(queued));
	}

	@Test
	public void timedVoteCompletionTombstoneSurvivesIndependentCacheFailure() {
		VoteTimeQueue queued = new VoteTimeQueue(UUID.randomUUID(), "Player", "Service", 100L, false,
				Set.of(), Set.of(), "totals", false, "player-uuid");

		assertTrue(handler.markTimeVoteCompletedDurably(queued));
		assertTrue(handler.hasTimeVoteCompletion(queued));

		handler.clearTimeVoteCompletion(queued);
		assertFalse(handler.hasTimeVoteCompletion(queued));
	}

	@Test
	public void legacyTimedVoteConstructorHasNoId() {
		VoteTimeQueue vote = new VoteTimeQueue("Player", "Service", 100L);

		assertNull(vote.getVoteId());
		assertFalse(vote.isProxyBroadcastHandled());
		assertTrue(vote.getBroadcastTargets().isEmpty());
		assertTrue(vote.getBroadcastForwardedServers().isEmpty());
	}

	@Test
	public void timedVoteBroadcastStateRoundTripsThroughStorageEncoding() {
		Set<String> targets = new LinkedHashSet<>(List.of("Server1", "Server,Two", "Server Three"));
		Set<String> forwarded = Set.of("Server1");
		VoteTimeQueue vote = new VoteTimeQueue(UUID.randomUUID(), "Player", "Service", 100L, true, targets,
				forwarded);

		assertEquals(targets, VoteTimeQueue.decodeBroadcastForwardedServers(vote.encodeBroadcastTargets()));
		assertEquals(forwarded,
				VoteTimeQueue.decodeBroadcastForwardedServers(vote.encodeBroadcastForwardedServers()));
	}

	@Test
	public void timedVoteHttpBroadcastDeliveryIdsRoundTripThroughStorageEncoding() {
		String deliveryId = "00000000-0000-0000-0000-000000000164";
		VoteTimeQueue vote = new VoteTimeQueue(UUID.randomUUID(), "Player", "Service", 100L, true,
				Set.of("Server1"), Set.of(), "totals", false, "uuid",
				Map.of("Server1", deliveryId));

		assertEquals(deliveryId, vote.getHttpBroadcastDeliveryId("server1"));
		assertEquals(deliveryId,
				VoteTimeQueue.decodeHttpBroadcastDeliveryIds(vote.encodeHttpBroadcastDeliveryIds())
						.get("server1"));
	}

	@Test
	public void cachedBroadcastStateSuppressesNonTargetsAndDeliveredTargets() {
		OfflineBungeeVote vote = new OfflineBungeeVote(UUID.randomUUID(), "Player", "player-uuid", "Service", 100L,
				true, "totals", false, true, Set.of("Lobby", "Survival"), Set.of("Lobby"), false);

		assertFalse(vote.needsBroadcastOn("Lobby"));
		assertTrue(vote.needsBroadcastOn("Survival"));
		assertFalse(vote.needsBroadcastOn("Creative"));
		assertFalse(vote.isProxyBroadcastComplete());
	}

	@Test
	public void updatedServerBroadcastStateIsPersistedInPlace() {
		DataNode voteNode = mock(DataNode.class);
		when(storage.getServerVotes("server")).thenReturn(List.of("4"));
		when(storage.getServerVotes("server", "4")).thenReturn(voteNode);
		when(voteNode.isObject()).thenReturn(true);
		stubString(voteNode, "UUID", "player-uuid");
		stubString(voteNode, "Service", "Service");
		stubLong(voteNode, "Time", 100L);

		OfflineBungeeVote vote = new OfflineBungeeVote(UUID.randomUUID(), "Player", "player-uuid", "Service", 100L,
				true, "totals", true, true, Set.of("Server1"), Set.of("Server1"), false);
		stubString(voteNode, "VoteId", vote.getVoteId().toString());
		handler.updateServerVote("server", vote);

		verify(storage).addVote("server", 4, vote);
		verify(storage).save();
	}

	@Test
	public void updatedOnlineBroadcastStateIsPersistedInPlace() {
		DataNode voteNode = mock(DataNode.class);
		when(storage.getOnlineVotes("player-uuid")).thenReturn(List.of("3"));
		when(storage.getOnlineVotes("player-uuid", "3")).thenReturn(voteNode);
		when(voteNode.isObject()).thenReturn(true);
		stubString(voteNode, "UUID", "player-uuid");
		stubString(voteNode, "Service", "Service");
		stubLong(voteNode, "Time", 100L);

		OfflineBungeeVote vote = new OfflineBungeeVote(UUID.randomUUID(), "Player", "player-uuid", "Service", 100L,
				true, "totals", true, true, Set.of("Server1"), Set.of("Server1"), false);
		stubString(voteNode, "VoteId", vote.getVoteId().toString());
		handler.updateOnlineVote("player-uuid", vote);

		verify(storage).addVoteOnline("player-uuid", 3, vote);
		verify(storage).save();
	}

	@Test
	public void serverBroadcastStateUpdateUsesVoteIdWhenTimestampsCollide() {
		UUID voteId = UUID.randomUUID();
		DataNode matching = storedVoteNode(voteId, 100L);
		DataNode other = storedVoteNode(UUID.randomUUID(), 100L);
		when(storage.getServerVotes("server")).thenReturn(List.of("4", "5"));
		when(storage.getServerVotes("server", "4")).thenReturn(other);
		when(storage.getServerVotes("server", "5")).thenReturn(matching);

		OfflineBungeeVote vote = new OfflineBungeeVote(voteId, "Player", "player-uuid", "Service", 100L, true,
				"totals", true, true, Set.of("Server1"), Set.of("Server1"), false);
		handler.updateServerVote("server", vote);

		verify(storage, never()).addVote("server", 4, vote);
		verify(storage).addVote("server", 5, vote);
	}

	@Test
	public void onlineBroadcastStateUpdateUsesVoteIdWhenTimestampsCollide() {
		UUID voteId = UUID.randomUUID();
		DataNode matching = storedVoteNode(voteId, 100L);
		DataNode other = storedVoteNode(UUID.randomUUID(), 100L);
		when(storage.getOnlineVotes("player-uuid")).thenReturn(List.of("3", "7"));
		when(storage.getOnlineVotes("player-uuid", "3")).thenReturn(other);
		when(storage.getOnlineVotes("player-uuid", "7")).thenReturn(matching);

		OfflineBungeeVote vote = new OfflineBungeeVote(voteId, "Player", "player-uuid", "Service", 100L, true,
				"totals", true, true, Set.of("Server1"), Set.of("Server1"), false);
		handler.updateOnlineVote("player-uuid", vote);

		verify(storage, never()).addVoteOnline("player-uuid", 3, vote);
		verify(storage).addVoteOnline("player-uuid", 7, vote);
	}

	@Test
	public void globalRewardClearRetainsOnlyIncompleteForwardBroadcasts() {
		VoteCacheHandler guarded = spy(handler);
		OfflineBungeeVote pending = new OfflineBungeeVote(UUID.randomUUID(), "Player", "player-uuid", "Service",
				100L, true, "totals", false, true, Set.of("Lobby", "Survival"), Set.of("Lobby"), false);
		OfflineBungeeVote complete = new OfflineBungeeVote(UUID.randomUUID(), "Player", "player-uuid", "Service",
				101L, true, "totals", true, true, Set.of("Lobby"), Set.of("Lobby"), false);
		guarded.addOnlineVote("player-uuid", pending);
		guarded.addOnlineVote("player-uuid", complete);
		doReturn(true).when(guarded).updateOnlineVote(eq("player-uuid"), org.mockito.ArgumentMatchers.any());

		guarded.clearOnlineVoteRewards("player-uuid");

		assertEquals(List.of(pending), guarded.getOnlineVotes("player-uuid"));
		assertTrue(pending.isRewardDelivered());
		assertTrue(pending.needsBroadcastOn("Survival"));
	}

	@Test
	public void failedGlobalRewardClearCannotLeaveRetainedVoteEligible() {
		VoteCacheHandler guarded = spy(handler);
		OfflineBungeeVote vote = vote(UUID.randomUUID(), 100L);
		guarded.addOnlineVote("player-uuid", vote);
		doReturn(false, true).when(guarded).updateOnlineVote("player-uuid", vote);
		doReturn(false).when(guarded).tryRemoveOnlineVote("player-uuid", vote);

		guarded.clearOnlineVoteRewards("player-uuid");

		assertTrue(vote.isRewardDelivered());
		assertTrue(vote.isDeliveryStateDirty());
		assertEquals(List.of(vote), guarded.getOnlineVotes("player-uuid"));
		verify(guarded, never()).tryRemoveOnlineVote("player-uuid", vote);

		guarded.clearOnlineVoteRewards("player-uuid");

		assertFalse(vote.isDeliveryStateDirty());
		assertEquals(List.of(vote), guarded.getOnlineVotes("player-uuid"));
		verify(guarded).tryRemoveOnlineVote("player-uuid", vote);
	}

	@Test
	public void completedOnlineVoteRemovalKeepsCollidingVoteId() {
		UUID removedId = UUID.randomUUID();
		OfflineBungeeVote removed = vote(removedId, 100L);
		OfflineBungeeVote retained = vote(UUID.randomUUID(), 100L);
		handler.addOnlineVote("player-uuid", removed);
		handler.addOnlineVote("player-uuid", retained);

		handler.removeOnlineVote("player-uuid", removed);

		assertEquals(List.of(retained), handler.getOnlineVotes("player-uuid"));
	}

	@Test
	public void completedServerVoteRemovalKeepsCollidingVoteId() {
		OfflineBungeeVote removed = vote(UUID.randomUUID(), 100L);
		OfflineBungeeVote retained = vote(UUID.randomUUID(), 100L);
		handler.addServerVote("server", removed);
		handler.addServerVote("server", retained);

		handler.removeServerVotes("server", new ArrayList<>(List.of(removed)));

		assertEquals(List.of(retained), handler.getVotes("server"));
	}

	@Test
	public void timedVoteBroadcastStateLoadsFromJsonCache() {
		IVoteCache stored = mock(IVoteCache.class);
		DataNode timedNode = mock(DataNode.class);
		when(stored.getTimedVoteCache()).thenReturn(List.of("0"));
		when(stored.getTimedVoteCache("0")).thenReturn(timedNode);
		when(stored.getServers()).thenReturn(Collections.emptyList());
		when(stored.getPlayers()).thenReturn(Collections.emptyList());
		when(timedNode.isObject()).thenReturn(true);

		UUID voteId = UUID.randomUUID();
		stubString(timedNode, "Name", "Player");
		stubString(timedNode, "Service", "Service");
		stubLong(timedNode, "Time", 100L);
		stubString(timedNode, "VoteId", voteId.toString());
		stubBoolean(timedNode, "ProxyBroadcastHandled", true);
		stubString(timedNode, "BroadcastTargets",
				VoteTimeQueue.encodeBroadcastServers(Set.of("Server1", "Server2")));
		stubString(timedNode, "BroadcastForwardedServers",
				new VoteTimeQueue(voteId, "Player", "Service", 100L, true, Set.of("Server1"))
						.encodeBroadcastForwardedServers());
		String totals = new com.bencodez.votingplugin.proxy.VoteTotalsSnapshot(10, 2, 2, 1, 4, 0, 20, 2)
				.toStorageString();
		stubString(timedNode, "Totals", totals);
		stubBoolean(timedNode, "Processed", true);
		stubBoolean(timedNode, "DelayValidated", true);
		stubBoolean(timedNode, "DelayValidationKnown", true);

		handler = newHandler(stored);
		handler.load();

		VoteTimeQueue loaded = handler.getTimeChangeQueue().element();
		assertEquals(voteId, loaded.getVoteId());
		assertTrue(loaded.isProxyBroadcastHandled());
		assertEquals(Set.of("Server1", "Server2"), loaded.getBroadcastTargets());
		assertEquals(Set.of("Server1"), loaded.getBroadcastForwardedServers());
		assertEquals(totals, loaded.getTotals());
		assertTrue(loaded.isProcessed());
		assertTrue(loaded.isDelayValidationKnown());
		assertTrue(loaded.isDelayValidated());
	}

	@Test
	public void timedVoteHttpBroadcastDeliveryIdLoadsFromJsonCache() {
		IVoteCache stored = mock(IVoteCache.class);
		DataNode timedNode = mock(DataNode.class);
		when(stored.getTimedVoteCache()).thenReturn(List.of("0"));
		when(stored.getTimedVoteCache("0")).thenReturn(timedNode);
		when(stored.getServers()).thenReturn(Collections.emptyList());
		when(stored.getPlayers()).thenReturn(Collections.emptyList());
		when(timedNode.isObject()).thenReturn(true);
		String deliveryId = "00000000-0000-0000-0000-000000000165";
		UUID voteId = UUID.randomUUID();
		stubString(timedNode, "Name", "Player");
		stubString(timedNode, "Service", "Service");
		stubLong(timedNode, "Time", 100L);
		stubString(timedNode, "VoteId", voteId.toString());
		stubString(timedNode, "UUID", "uuid");
		stubBoolean(timedNode, "ProxyBroadcastHandled", true);
		stubBoolean(timedNode, "MultiProxyForwardingHandled", true);
		stubString(timedNode, "BroadcastTargets", VoteTimeQueue.encodeBroadcastServers(Set.of("Server1")));
		stubString(timedNode, "BroadcastForwardedServers", "");
		stubString(timedNode, "HttpBroadcastDeliveryIds", new VoteTimeQueue(voteId, "Player", "Service", 100L,
				true, Set.of("Server1"), Set.of(), "", false, "uuid", Map.of("Server1", deliveryId))
					.encodeHttpBroadcastDeliveryIds());

		handler = newHandler(stored);
		handler.load();

		assertEquals(deliveryId, handler.getTimeChangeQueue().element().getHttpBroadcastDeliveryId("SERVER1"));
		assertTrue(handler.getTimeChangeQueue().element().isMultiProxyForwardingHandled());
	}

	@Test
	public void legacyTimedVoteDefaultsMultiProxyForwardingFenceToFalse() {
		VoteTimeQueue vote = new VoteTimeQueue(UUID.randomUUID(), "Player", "Service", 100L);

		assertFalse(vote.isMultiProxyForwardingHandled());
		vote.setMultiProxyForwardingHandled(true);
		assertTrue(vote.isMultiProxyForwardingHandled());
	}

	@Test
	public void onlineVoteBroadcastTargetsAndRewardStateLoadFromJsonCache() {
		IVoteCache stored = mock(IVoteCache.class);
		DataNode voteNode = mock(DataNode.class);
		when(stored.getTimedVoteCache()).thenReturn(Collections.emptyList());
		when(stored.getServers()).thenReturn(Collections.emptyList());
		when(stored.getPlayers()).thenReturn(List.of("player-uuid"));
		when(stored.getOnlineVotes("player-uuid")).thenReturn(List.of("0"));
		when(stored.getOnlineVotes("player-uuid", "0")).thenReturn(voteNode);
		when(voteNode.isObject()).thenReturn(true);

		UUID voteId = UUID.randomUUID();
		stubString(voteNode, "Name", "Player");
		stubString(voteNode, "UUID", "player-uuid");
		stubString(voteNode, "Service", "Service");
		stubLong(voteNode, "Time", 100L);
		stubBoolean(voteNode, "Real", true);
		stubString(voteNode, "Text", "totals");
		stubString(voteNode, "VoteId", voteId.toString());
		stubBoolean(voteNode, "ProxyBroadcastHandled", true);
		stubString(voteNode, "BroadcastTargets", VoteTimeQueue.encodeBroadcastServers(Set.of("Lobby", "Survival")));
		stubString(voteNode, "BroadcastForwardedServers", VoteTimeQueue.encodeBroadcastServers(Set.of("Lobby")));
		stubBoolean(voteNode, "RewardDelivered", true);

		handler = newHandler(stored);
		handler.load();

		OfflineBungeeVote loaded = handler.getOnlineVotes("player-uuid").get(0);
		assertTrue(loaded.isProxyBroadcastHandled());
		assertEquals(Set.of("Lobby", "Survival"), loaded.getBroadcastTargets());
		assertEquals(Set.of("Lobby"), loaded.getBroadcastForwardedServers());
		assertTrue(loaded.isRewardDelivered());
		assertTrue(loaded.needsBroadcastOn("Survival"));
	}

	private VoteCacheHandler handlerForStoredVote(String idKey, UUID voteId) {
		return handlerForStoredVote(idKey, voteId, null);
	}

	private VoteCacheHandler handlerForStoredVote(String idKey, UUID voteId, Boolean broadcastForwarded) {
		IVoteCache stored = mock(IVoteCache.class);
		DataNode voteNode = mock(DataNode.class);
		when(stored.getTimedVoteCache()).thenReturn(Collections.emptyList());
		when(stored.getServers()).thenReturn(List.of("server"));
		when(stored.getServerVotes("server")).thenReturn(List.of("0"));
		when(stored.getServerVotes("server", "0")).thenReturn(voteNode);
		when(stored.getPlayers()).thenReturn(Collections.emptyList());
		when(voteNode.isObject()).thenReturn(true);

		stubString(voteNode, "Name", "Player");
		stubString(voteNode, "UUID", "player-uuid");
		stubString(voteNode, "Service", "Service");
		stubLong(voteNode, "Time", 100L);
		stubBoolean(voteNode, "Real", true);
		stubString(voteNode, "Text", "totals");
		stubString(voteNode, idKey, voteId.toString());
		if (broadcastForwarded != null) {
			stubBoolean(voteNode, "BroadcastForwarded", broadcastForwarded.booleanValue());
		}
		if ("VoteID".equals(idKey)) {
			when(voteNode.has("VoteId")).thenReturn(false);
		}

		return newHandler(stored);
	}

	private static void stubString(DataNode parent, String key, String value) {
		DataNode child = mock(DataNode.class);
		when(parent.has(key)).thenReturn(true);
		when(parent.get(key)).thenReturn(child);
		when(child.asString()).thenReturn(value);
	}

	private static void stubLong(DataNode parent, String key, long value) {
		DataNode child = mock(DataNode.class);
		when(parent.has(key)).thenReturn(true);
		when(parent.get(key)).thenReturn(child);
		when(child.asLong()).thenReturn(value);
	}

	private static void stubBoolean(DataNode parent, String key, boolean value) {
		DataNode child = mock(DataNode.class);
		when(parent.has(key)).thenReturn(true);
		when(parent.get(key)).thenReturn(child);
		when(child.asBoolean()).thenReturn(value);
	}

	private static DataNode storedVoteNode(UUID voteId, long time) {
		DataNode voteNode = mock(DataNode.class);
		when(voteNode.isObject()).thenReturn(true);
		stubString(voteNode, "UUID", "player-uuid");
		stubString(voteNode, "Service", "Service");
		stubLong(voteNode, "Time", time);
		stubString(voteNode, "VoteId", voteId.toString());
		return voteNode;
	}

	private static void runConcurrently(Runnable first, Runnable second) throws Exception {
		ExecutorService executor = Executors.newFixedThreadPool(2);
		CountDownLatch ready = new CountDownLatch(2);
		CountDownLatch start = new CountDownLatch(1);
		try {
			Future<?> firstFuture = executor.submit(() -> {
				ready.countDown();
				await(start);
				first.run();
			});
			Future<?> secondFuture = executor.submit(() -> {
				ready.countDown();
				await(start);
				second.run();
			});
			ready.await();
			start.countDown();
			firstFuture.get();
			secondFuture.get();
		} finally {
			executor.shutdownNow();
		}
	}

	private static void await(CountDownLatch latch) {
		try {
			latch.await();
		} catch (InterruptedException e) {
			Thread.currentThread().interrupt();
			throw new IllegalStateException(e);
		}
	}

	private static OfflineBungeeVote vote(UUID voteId, long time) {
		return new OfflineBungeeVote(voteId, "Player", "player-uuid", "Service", time, true, "totals");
	}

	private static VoteTimeQueue legacyTimedVote() {
		VoteTimeQueue vote = new VoteTimeQueue("Player", "Service", 100L);
		vote.setUuid("player-uuid");
		return vote;
	}

	private static DataNode timedVoteNode(VoteTimeQueue vote) {
		JsonObject data = new JsonObject();
		data.addProperty("Name", vote.getName());
		data.addProperty("Service", vote.getService());
		data.addProperty("Time", vote.getTime());
		data.addProperty("VoteId", vote.getVoteId().toString());
		data.addProperty("UUID", vote.getUuid());
		data.addProperty("ProxyBroadcastHandled", vote.isProxyBroadcastHandled());
		data.addProperty("Totals", vote.getTotals());
		data.addProperty("Processed", vote.isProcessed());
		data.addProperty("MultiProxyForwardingHandled", vote.isMultiProxyForwardingHandled());
		data.addProperty("MultiProxyForwardingRequired", vote.isMultiProxyForwardingRequired());
		data.addProperty("RealVote", vote.isRealVote());
		data.addProperty("MultiProxyOrigin", vote.getMultiProxyOrigin());
		data.addProperty("MultiProxyCompletionPending", vote.isMultiProxyCompletionPending());
		data.addProperty("MultiProxyRecipients", vote.encodeMultiProxyRecipients());
		data.addProperty("MultiProxyAcknowledgedServers", vote.encodeMultiProxyAcknowledgedServers());
		data.addProperty("MultiProxyLegacyPendingRecipients", vote.encodeMultiProxyLegacyPendingRecipients());
		data.addProperty("BroadcastTargets", vote.encodeBroadcastTargets());
		data.addProperty("BroadcastForwardedServers", vote.encodeBroadcastForwardedServers());
		data.addProperty("HttpBroadcastDeliveryIds", vote.encodeHttpBroadcastDeliveryIds());
		return new GsonDataNode(data);
	}

	@Test
	void occurrenceMetadataSurvivesBothJsonAdaptersAndCacheRestart() throws Exception {
		for (boolean bungee : new boolean[] { true, false }) {
			Path folder = tempDir.resolve(bungee ? "bungee" : "velocity");
			Files.createDirectories(folder);
			VotingPluginBungee plugin = mock(VotingPluginBungee.class);
			when(plugin.getDataFolder()).thenReturn(folder.toFile());
			IVoteCache store = bungee ? new BungeeJsonVoteCache(plugin)
					: new VelocityJsonVoteCache(folder.resolve("votecache.json").toFile());
			VoteCacheHandler writer = newHandler(store);
			OfflineBungeeVote server = vote(UUID.randomUUID(), 456L);
			server.setCanonicalOccurrenceTime(123L);
			OfflineBungeeVote online = vote(UUID.randomUUID(), 457L);
			online.setCanonicalOccurrenceTime(123L);
			VoteTimeQueue timed = new VoteTimeQueue(UUID.randomUUID(), "Player", "Service", 458L);
			timed.setUuid("player-uuid"); timed.setCanonicalOccurrenceTime(123L);
			timed.setMultiProxyOrigin("Primary");
			assertTrue(writer.addServerVoteDurably("server", server));
			assertTrue(writer.addOnlineVoteDurably("player-uuid", online));
			assertTrue(writer.addTimeVoteToCache(timed));
			IVoteCache recoveredStore = bungee ? new BungeeJsonVoteCache(plugin)
					: new VelocityJsonVoteCache(folder.resolve("votecache.json").toFile());
			VoteCacheHandler restarted = newHandler(recoveredStore);
			restarted.load();
			assertEquals(456L, restarted.getVotes("server").get(0).getTime());
			assertEquals(123L, restarted.getVotes("server").get(0).getCanonicalOccurrenceTime());
			assertEquals(457L, restarted.getOnlineVotes("player-uuid").get(0).getTime());
			assertEquals(123L, restarted.getOnlineVotes("player-uuid").get(0).getCanonicalOccurrenceTime());
			assertEquals(458L, restarted.getTimeChangeQueue().element().getTime());
			assertEquals(123L, restarted.getTimeChangeQueue().element().getCanonicalOccurrenceTime());
			assertEquals("Primary", restarted.getTimeChangeQueue().element().getMultiProxyOrigin());
		}
	}

	@Test
	void sqlRecoveryDecodesOccurrenceFromAllExistingOpaquePayloadColumns() throws Exception {
		VoteCacheHandler recovered = newHandler(storage);
		ProxyVoteCacheTable serverTable = mock(ProxyVoteCacheTable.class);
		ProxyOnlineVoteCacheTable onlineTable = mock(ProxyOnlineVoteCacheTable.class);
		ProxyTimedVoteCacheTable timedTable = mock(ProxyTimedVoteCacheTable.class);
		String payload = com.bencodez.votingplugin.proxy.VoteOccurrenceMetadata.store("v2//1//2//3//4//5//6//7//8", 123L);
		UUID serverId = UUID.randomUUID(), onlineId = UUID.randomUUID(), timedId = UUID.randomUUID();
		when(serverTable.getAllVotesChecked()).thenReturn(List.of(new ProxyVoteCacheTable.VoteRow(1,
				serverId.toString(), "player-uuid", "Player", "Service", 456L, true, false, false,
				payload, false, false, "", "", false, "", "", "server")));
		when(onlineTable.getAllVotesChecked()).thenReturn(List.of(new ProxyOnlineVoteCacheTable.VoteRow(2,
				onlineId.toString(), "player-uuid", "Player", "Service", 457L, true, false, false,
				payload, false, false, "", "", false, "", "")));
		when(timedTable.getAllVotesChecked()).thenReturn(List.of(new ProxyTimedVoteCacheTable.TimedVoteRow(3,
				"Player", "Service", 458L, timedId, "player-uuid", false, "", "", payload, false)));
		setPrivateField(recovered, "useMySQL", true);
		setPrivateField(recovered, "voteCacheTable", serverTable);
		setPrivateField(recovered, "onlineVoteCacheTable", onlineTable);
		setPrivateField(recovered, "timedVoteCacheTable", timedTable);
		recovered.load();
		assertEquals(456L, recovered.getVotes("server").get(0).getTime());
		assertEquals(123L, recovered.getVotes("server").get(0).getCanonicalOccurrenceTime());
		assertEquals(457L, recovered.getOnlineVotes("player-uuid").get(0).getTime());
		assertEquals(123L, recovered.getOnlineVotes("player-uuid").get(0).getCanonicalOccurrenceTime());
		assertEquals(458L, recovered.getTimeChangeQueue().element().getTime());
		assertEquals(123L, recovered.getTimeChangeQueue().element().getCanonicalOccurrenceTime());
	}

	private static VoteCacheHandler newHandler(IVoteCache storage) {
		return newHandler(storage, true);
	}

	private static VoteCacheHandler newHandler(IVoteCache storage, boolean removalSucceeds) {
		return new VoteCacheHandler(null, false, false, null, false, storage) {
			@Override
			protected boolean verifyJsonServerVote(String server, int index, OfflineBungeeVote vote) {
				storage.save();
				return true;
			}

			@Override
			protected boolean verifyJsonOnlineVote(String uuid, int index, OfflineBungeeVote vote) {
				storage.save();
				return true;
			}

			@Override
			protected boolean verifyJsonTimeVote(int index, VoteTimeQueue vote) {
				storage.save();
				return true;
			}

			@Override
			protected boolean removeJsonOnlineVoteDurably(String uuid, OfflineBungeeVote vote) {
				storage.removeOnlineVote(vote);
				storage.save();
				return removalSucceeds;
			}

			@Override
			protected boolean removeJsonServerVoteDurably(String server, OfflineBungeeVote vote) {
				storage.removeVote(server, vote);
				storage.save();
				return true;
			}

			@Override
			public void logInfo1(String msg) {
			}

			@Override
			public void logSevere1(String msg) {
			}

			@Override
			public void debug1(Exception e) {
			}

			@Override
			public void debug1(Throwable e) {
			}

			@Override
			public void debug1(String msg) {
			}
		};
	}

	private static VoteCacheHandler newMysqlEnabledLoadHandler(IVoteCache storage) throws Exception {
		ProxyVoteCacheTable voteTable = mock(ProxyVoteCacheTable.class);
		ProxyOnlineVoteCacheTable onlineTable = mock(ProxyOnlineVoteCacheTable.class);
		ProxyTimedVoteCacheTable timedTable = mock(ProxyTimedVoteCacheTable.class);
		when(voteTable.getAllVotesChecked()).thenReturn(Collections.emptyList());
		when(onlineTable.getAllVotesChecked()).thenReturn(Collections.emptyList());
		when(timedTable.getAllVotesChecked()).thenReturn(Collections.emptyList());

		VoteCacheHandler mysqlEnabled = newHandler(storage);
		setPrivateField(mysqlEnabled, "useMySQL", true);
		setPrivateField(mysqlEnabled, "voteCacheTable", voteTable);
		setPrivateField(mysqlEnabled, "onlineVoteCacheTable", onlineTable);
		setPrivateField(mysqlEnabled, "timedVoteCacheTable", timedTable);
		return mysqlEnabled;
	}

	@SuppressWarnings("unchecked")
	private static Map<String, ArrayList<OfflineBungeeVote>> cachedVotes(VoteCacheHandler target, String fieldName)
			throws Exception {
		var field = VoteCacheHandler.class.getDeclaredField(fieldName);
		field.setAccessible(true);
		return (Map<String, ArrayList<OfflineBungeeVote>>) field.get(target);
	}

	private static void setPrivateField(VoteCacheHandler target, String fieldName, Object value) throws Exception {
		var field = VoteCacheHandler.class.getDeclaredField(fieldName);
		field.setAccessible(true);
		field.set(target, value);
	}

	private static VoteCacheHandler newVerifyingHandler(IVoteCache storage) {
		return new VoteCacheHandler(null, false, false, null, false, storage) {
			@Override public void logInfo1(String msg) { }
			@Override public void logSevere1(String msg) { }
			@Override public void debug1(Exception e) { }
			@Override public void debug1(Throwable e) { }
			@Override public void debug1(String msg) { }
		};
	}
}
