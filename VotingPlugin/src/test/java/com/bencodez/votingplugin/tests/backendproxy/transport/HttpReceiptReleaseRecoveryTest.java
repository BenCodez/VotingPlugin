package com.bencodez.votingplugin.tests.backendproxy.transport;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.Mockito.*;

import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.UUID;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.logging.Logger;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.bencodez.simpleapi.servercomm.codec.JsonEnvelope;
import com.bencodez.simpleapi.servercomm.http.HttpBackendTransportConnector;
import com.bencodez.simpleapi.servercomm.http.HttpEnrollmentAuthority;
import com.bencodez.simpleapi.servercomm.http.HttpProxyTransportServer;
import com.bencodez.simpleapi.servercomm.http.HttpTlsIdentity;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.backendproxy.BackendProxyHandler;
import com.bencodez.votingplugin.backendproxy.cache.ProcessedVoteCache;
import com.bencodez.votingplugin.backendproxy.messaging.BackendProxyMessageRouter.OrderedVoteOutcome;
import com.bencodez.votingplugin.backendproxy.transport.HttpBackendProxyTransport;
import com.bencodez.votingplugin.backendproxy.voteparty.BackendVotePartySync;
import com.bencodez.votingplugin.backendproxy.messaging.BackendProxyMessageRouter;
import com.bencodez.votingplugin.proxy.VotingPluginWire;
import com.bencodez.votingplugin.tests.proxy.ReliableVoteDeliveryOutboxAccess;
import com.bencodez.votingplugin.user.VotingPluginUser;

class HttpReceiptReleaseRecoveryTest {
	@TempDir Path root;

	// Independent fixture for the deployed v1 wire identity, including phase and destination.
	private static String id(String phase, String server, UUID vote, String channel) {
		return UUID.nameUUIDFromBytes(String.join("\0", "VotingPlugin:reliable-outbox:v1", phase,
				server, channel, vote.toString()).getBytes(StandardCharsets.UTF_8)).toString();
	}

	@Test
	void expiredReleaseIsOnlyEvidenceForTheInterruptedControlMessage() throws Exception {
		var file = root.resolve("BackendProcessedVotes.dat");
		var vote = UUID.randomUUID();
		var compacted = UUID.randomUUID();
		Files.writeString(file, "VP-VOTE-RECEIPTS-1\nR\t" + vote + "\t1\n" + compacted + "\t1\n");
		var cache = new ProcessedVoteCache(file);
		var journal = Files.createDirectories(root.resolve("http-transport-inbound-deliveries"));
		String release = id("release", "alpha", vote, "VoteOnline");
		String rejected = id("release", "alpha", compacted, "VoteDelayRejected");
		String ordinary = id("vote", "alpha", vote, "VoteOnline");
		for (String key : List.of(release, rejected, ordinary)) {
			Files.writeString(journal.resolve(key + ".running"), key);
		}
		HttpBackendProxyTransport.recoverReceipts(root, "Alpha", cache);
		assertFalse(Files.exists(journal.resolve(release + ".running")));
		assertFalse(Files.exists(journal.resolve(rejected + ".running")));
		assertTrue(Files.exists(journal.resolve(ordinary + ".running")));
		assertFalse(cache.hasDurableReceipt(vote), "lookup alone must not renew a tombstone");
		assertTrue(cache.releaseCompletedReceipt(vote));
		assertFalse(new ProcessedVoteCache(file).reserve(vote), "redelivery writes a new tombstone");
		assertTrue(cache.reserve(compacted));
	}

	@Test
	void incompleteEvidenceAndNonRunningStatesRemainFenced() throws Exception {
		var vote = UUID.randomUUID();
		var file = root.resolve("BackendProcessedVotes.dat");
		Files.writeString(file, "VP-VOTE-RECEIPTS-1\nR\t" + vote + "\t1");
		var cache = new ProcessedVoteCache(file);
		var journal = Files.createDirectories(root.resolve("http-transport-inbound-deliveries"));
		String key = id("release", "alpha", vote, "Vote");
		var marker = journal.resolve(key + ".running");
		Files.writeString(marker, key);
		HttpBackendProxyTransport.recoverReceipts(root, "alpha", cache);
		assertTrue(Files.exists(marker));
		assertTrue(cache.complete(vote));
		String reserved = id("release", "alpha", vote, "VoteOnline");
		String completed = id("release", "alpha", vote, "VoteDelayRejected");
		Files.writeString(journal.resolve(reserved + ".reserved"), reserved);
		Files.writeString(journal.resolve(completed + ".completed"), completed);
		Files.writeString(marker, "invalid");
		assertThrows(java.io.IOException.class, () -> HttpBackendProxyTransport.recoverReceipts(root, "alpha", cache));
		assertTrue(Files.exists(marker));
		Files.writeString(marker, key);
		HttpBackendProxyTransport.recoverReceipts(root, "alpha", cache);
		HttpBackendProxyTransport.recoverReceipts(root, "alpha", cache);
		assertFalse(Files.exists(marker));
		assertTrue(Files.exists(journal.resolve(reserved + ".reserved")));
		assertTrue(Files.exists(journal.resolve(completed + ".completed")));
	}

	@Test
	void countedVoteStoppedWhileBeingResentIsAcknowledgedWithoutRunningAgain() throws Exception {
		var identity = HttpTlsIdentity.loadOrCreate(root.resolve("proxy"), "localhost");
		var authority = new HttpEnrollmentAuthority(identity, root.resolve("authority"));
		var credentials = root.resolve("http");
		var receiptFile = root.resolve("BackendProcessedVotes.dat");
		var channels = List.of("Vote", "VoteOnline", "VoteDelayRejected");
		var counted = new java.util.ArrayList<String>();
		UUID uncounted = UUID.randomUUID();
		String unknown = id("vote", "alpha", uncounted, "Vote");
		var stopped = new CountDownLatch(channels.size() + 1);
		int port;
		try (var proxy = new HttpProxyTransportServer(new InetSocketAddress("localhost", 0),
				identity, authority, root.resolve("outgoing"), ignored -> {})) {
			proxy.start();
			port = proxy.port();
			HttpBackendTransportConnector.enroll(authority.createConnectionCode("alpha",
					proxy.endpoint("localhost"), Duration.ofMinutes(5)), "alpha", credentials);
			var receipts = new ProcessedVoteCache(receiptFile);
			for (String channel : channels) {
				UUID vote = UUID.randomUUID();
				assertTrue(receipts.complete(vote));
				String key = id("vote", "alpha", vote, channel);
				counted.add(key);
				assertTrue(proxy.send("alpha", key, JsonEnvelope.builder(channel).put("id", key).build()));
			}
			assertTrue(proxy.send("alpha", unknown, JsonEnvelope.builder("Vote").put("id", unknown).build()));
			// A stopping server cannot schedule the resent vote any more.
			try (var stopping = new HttpBackendTransportConnector(credentials, message -> {
				stopped.countDown();
				throw new IllegalStateException("Could not schedule");
			})) {
				stopping.start();
				assertTrue(stopped.await(10, TimeUnit.SECONDS));
			}
		}
		var journal = credentials.resolve("http-transport-inbound-deliveries");
		for (String key : counted) assertTrue(Files.exists(journal.resolve(key + ".running")));

		HttpBackendProxyTransport.recoverReceipts(credentials, "Alpha", new ProcessedVoteCache(receiptFile));

		var acknowledged = java.util.concurrent.ConcurrentHashMap.<String>newKeySet();
		var acknowledgements = new CountDownLatch(counted.size());
		var repeated = new java.util.concurrent.atomic.AtomicInteger();
		var control = new CountDownLatch(1);
		try (var proxy = new HttpProxyTransportServer(new InetSocketAddress("localhost", port), identity, authority,
				root.resolve("outgoing"), ignored -> {}, (server, key) -> {
					if (acknowledged.add(key) && counted.contains(key)) acknowledgements.countDown();
				}); var restarted = new HttpBackendTransportConnector(credentials, message -> {
					if ("control".equals(message.getSubChannel())) control.countDown();
					else repeated.incrementAndGet();
				})) {
			proxy.start();
			restarted.start();
			assertTrue(acknowledgements.await(12, TimeUnit.SECONDS), "counted votes stay in the proxy queue");
			assertTrue(proxy.send("alpha", UUID.randomUUID().toString(), JsonEnvelope.builder("control").build()));
			assertTrue(control.await(12, TimeUnit.SECONDS));
			assertEquals(0, repeated.get());
			assertFalse(acknowledged.contains(unknown), "a vote without a receipt has an unknown outcome");
			assertTrue(Files.exists(journal.resolve(unknown + ".running")));
		}
	}

	@Test
	void interruptedReleasesResumeBeforeAndAfterTombstoneWithoutRepeatingPoints() throws Exception {
		var plugin = mock(VotingPluginMain.class, RETURNS_DEEP_STUBS);
		when(plugin.getDataFolder()).thenReturn(root.toFile());
		when(plugin.getLogger()).thenReturn(Logger.getAnonymousLogger());
		when(plugin.getBungeeSettings().getServer()).thenReturn("alpha");
		when(plugin.getBungeeSettings().getHttpConnectionCode()).thenReturn("");
		when(plugin.getOptions().getServer()).thenReturn("alpha");
		when(plugin.getBungeeSettings().isPerServerPoints()).thenReturn(true);
		when(plugin.getConfigFile().getPointsOnVote()).thenReturn(3);
		var user = mock(VotingPluginUser.class);
		when(plugin.getVotingPluginUserManager().getVotingPluginUser(any(UUID.class), anyString())).thenReturn(user);
		var receiptFile = root.resolve("BackendProcessedVotes.dat");
		var receipts = new ProcessedVoteCache(receiptFile);
		var initial = new BackendProxyMessageRouter(plugin, null, null,
				mock(BackendVotePartySync.class), receipts);
		var outboxFile = root.resolve("reliable.dat");
		var first = new ReliableVoteDeliveryOutboxAccess(outboxFile);
		var identity = HttpTlsIdentity.loadOrCreate(root.resolve("proxy"), "localhost");
		var authority = new HttpEnrollmentAuthority(identity, root.resolve("authority"));
		var outgoing = root.resolve("outgoing");
		var credentials = root.resolve("http");
		var ids = new UUID[] {UUID.randomUUID(), UUID.randomUUID()};
		var votes = new JsonEnvelope[ids.length];
		var interrupted = new CountDownLatch(ids.length);
		int port;
		try (var proxy = new HttpProxyTransportServer(new InetSocketAddress("localhost", 0),
				identity, authority, outgoing, ignored -> {})) {
			proxy.start();
			port = proxy.port();
			var code = authority.createConnectionCode("alpha", proxy.endpoint("localhost"), Duration.ofMinutes(5));
			HttpBackendTransportConnector.enroll(code, "alpha", credentials);
			for (int i = 0; i < ids.length; i++) {
				UUID vote = ids[i];
				votes[i] = VotingPluginWire.requestVoteDeliveryAcknowledgement(VotingPluginWire.vote(
						"Fixture", UUID.randomUUID().toString(), "site", 10L, true, true, "", vote, false, false, 1, 1));
				assertTrue(first.offer("alpha", votes[i]));
				initial.handleOrderedVote(votes[i], result -> assertEquals(OrderedVoteOutcome.COMPLETE, result));
				verify(user, times(i + 1)).addPoints(3);
				assertTrue(first.acknowledgeCompletion("alpha", vote, "Vote"));
				assertTrue(proxy.send("alpha", id("release", "alpha", vote, "Vote"),
						VotingPluginWire.voteDeliveryReceiptRelease("alpha", vote, "Vote")));
			}
			var retired = new java.util.concurrent.atomic.AtomicBoolean();
			try (var client = new HttpBackendTransportConnector(credentials, message -> {
				if (ids[1].toString().equals(message.getFields().get(VotingPluginWire.K_VOTE_ID)))
					retired.set(receipts.releaseCompletedReceipt(ids[1]));
				interrupted.countDown();
				throw new IllegalStateException("interrupted before acknowledgment");
			})) {
				client.start();
				assertTrue(interrupted.await(10, TimeUnit.SECONDS));
				assertTrue(retired.get());
			}
		}
		var journal = credentials.resolve("http-transport-inbound-deliveries");
		for (UUID vote : ids) assertTrue(Files.exists(journal.resolve(id("release", "alpha", vote, "Vote") + ".running")));
		String counted = id("vote", "alpha", ids[0], "Vote");
		Files.writeString(journal.resolve(counted + ".running"), counted);
		var unrelated = List.of(id("vote", "alpha", UUID.randomUUID(), "Vote"),
				id("release", "beta", ids[0], "Vote"), id("release", "alpha", UUID.randomUUID(), "Vote"));
		for (String key : unrelated) Files.writeString(journal.resolve(key + ".running"), key);

		var restored = new ProcessedVoteCache(receiptFile);
		var pending = new ReliableVoteDeliveryOutboxAccess(outboxFile);
		var firstAcks = new CountDownLatch(ids.length);
		var transportAcks = new CountDownLatch(ids.length * 2);
		var rejected = new CountDownLatch(ids.length);
		var scheduler = plugin.getBukkitScheduler();
		doAnswer(call -> {
			if (rejected.getCount() > 0) {
				rejected.countDown();
				throw new RejectedExecutionException("stopping");
			}
			call.getArgument(1, Runnable.class).run();
			return null;
		}).when(scheduler).runTaskAsynchronously(eq(plugin), any(Runnable.class));
		var applicationAcks = new CountDownLatch(ids.length);
		try (var proxy = new HttpProxyTransportServer(new InetSocketAddress("localhost", port), identity,
				authority, outgoing, received -> {
					var ack = received.envelope();
					if (VotingPluginWire.SUB_VOTE_DELIVERY_RECEIPT_RELEASE_ACK.equals(ack.getSubChannel())
							&& pending.acknowledgeReceiptRelease(received.serverId(),
									UUID.fromString(ack.getFields().get(VotingPluginWire.K_VOTE_ID)),
									ack.getFields().get(VotingPluginWire.K_VOTE_DELIVERY_SUBCHANNEL))) applicationAcks.countDown();
				}, (server, key) -> { firstAcks.countDown(); transportAcks.countDown(); })) {
			proxy.start();
			when(plugin.getBungeeSettings().getBungeeMethod()).thenReturn("HTTP");
			var handler = new BackendProxyHandler(plugin, restored);
			try {
				handler.loadForReplacement();
				handler.validateTransport();
				assertEquals(2, pending.size());
				handler.activatePresenceReporting();
				handler.activateInboundMessages();
				assertTrue(rejected.await(12, TimeUnit.SECONDS));
				assertTrue(firstAcks.await(12, TimeUnit.SECONDS));
				// HTTP completion retires the transport fence, not the reliable outbox.
				// Wait for confirmation before simulating the proxy's next retry tick.
				long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(12);
				for (UUID vote : ids) {
					var marker = journal.resolve(id("release", "alpha", vote, "Vote") + ".completed");
					while (Files.exists(marker) && System.nanoTime() < deadline) Thread.sleep(10);
					assertFalse(Files.exists(marker));
				}
				assertEquals(ids.length, transportAcks.getCount());
				assertEquals(ids.length, new ReliableVoteDeliveryOutboxAccess(outboxFile).size());
				for (var entry : pending.snapshot()) {
					assertTrue(entry.awaitingReceiptRelease());
					var vote = UUID.fromString(entry.envelope().getFields().get(VotingPluginWire.K_VOTE_ID));
					assertTrue(proxy.send("alpha", id("release", "alpha", vote, "Vote"),
							VotingPluginWire.voteDeliveryReceiptRelease("alpha", vote, "Vote")));
				}
				assertTrue(applicationAcks.await(12, TimeUnit.SECONDS), "release acknowledgments missing");
				assertTrue(transportAcks.await(12, TimeUnit.SECONDS), "transport acknowledgments missing");
				assertEquals(0, new ReliableVoteDeliveryOutboxAccess(outboxFile).size());
				var replay = new BackendProxyMessageRouter(plugin, null, null,
						mock(BackendVotePartySync.class), new ProcessedVoteCache(receiptFile));
				for (var vote : votes) replay.handleOrderedVote(vote,
						result -> assertEquals(OrderedVoteOutcome.COMPLETE, result));
				verify(user, times(2)).addPoints(3);
				for (String key : unrelated) assertTrue(Files.exists(journal.resolve(key + ".running")));
				assertFalse(Files.exists(journal.resolve(counted + ".running")), "its receipt proves the vote was counted");
			} finally {
				handler.close();
			}
		}
		assertFalse(HttpProxyTransportServer.hasPersistedDeliveries(outgoing));
	}
}
