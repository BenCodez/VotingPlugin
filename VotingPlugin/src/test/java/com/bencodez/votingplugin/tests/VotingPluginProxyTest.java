
package com.bencodez.votingplugin.tests;

import com.bencodez.simpleapi.sql.Column;
import com.bencodez.simpleapi.sql.data.DataValueInt;
import com.bencodez.votingplugin.tests.support.ReflectiveAccess;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DynamicTest;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.TestFactory;
import org.junit.jupiter.api.io.TempDir;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.Mockito;
import org.mockito.MockitoAnnotations;

import com.bencodez.advancedcore.api.time.TimeType;
import com.bencodez.advancedcore.bungeeapi.globaldata.GlobalDataHandlerProxy;
import com.bencodez.simpleapi.servercomm.codec.JsonEnvelope;
import com.bencodez.simpleapi.servercomm.http.HttpProxyTransportServer;
import com.bencodez.simpleapi.servercomm.mysql.MySqlMessenger;
import com.bencodez.votingplugin.proxy.BungeeMethod;
import com.bencodez.votingplugin.proxy.OfflineBungeeVote;
import com.bencodez.votingplugin.proxy.PendingIncomingVote;
import com.bencodez.votingplugin.proxy.ProxyMysqlUserTable;
import com.bencodez.votingplugin.proxy.VotingPluginProxy;
import com.bencodez.votingplugin.proxy.VotingPluginWire;
import com.bencodez.votingplugin.proxy.broadcast.ProxyBroadcastDecider;
import com.bencodez.votingplugin.proxy.cache.VoteCacheHandler;
import com.bencodez.votingplugin.proxy.multiproxy.MultiProxyHandler;
import com.bencodez.votingplugin.timequeue.VoteTimeQueue;

public class VotingPluginProxyTest {
	@TempDir
	java.nio.file.Path temporaryDirectory;

	@InjectMocks
	private VotingPluginProxyTestImpl votingPluginProxy;

	@Mock
	private ProxyMysqlUserTable proxyMySQL;

	@Mock
	private GlobalDataHandlerProxy globalDataHandler;

	@Mock
	private MultiProxyHandler multiProxyHandler;

	@BeforeEach
	void setUp() throws Exception {
		MockitoAnnotations.openMocks(this);
		votingPluginProxy.setProxyMySQL(proxyMySQL);
		votingPluginProxy.setGlobalDataHandler(globalDataHandler);
		votingPluginProxy.setMultiProxyHandler(multiProxyHandler);
		votingPluginProxy.setDataFolder(temporaryDirectory.toFile());
		com.bencodez.votingplugin.proxy.security.SharedSecretKeyFile
				.ensure(temporaryDirectory.resolve("secretkey.key"));
		Mockito.when(multiProxyHandler.sendMultiProxyEnvelopeAccepted(Mockito.any())).thenReturn(true);
		Mockito.when(multiProxyHandler.sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.any())).thenReturn(true);
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipients()).thenReturn(java.util.Set.of("Replica"));
		java.lang.reflect.Field legacyField = VotingPluginProxy.class.getDeclaredField("legacyVoteDeliveryServers");
		legacyField.setAccessible(true);
		@SuppressWarnings("unchecked")
		java.util.Set<String> legacy = (java.util.Set<String>) legacyField.get(votingPluginProxy);
		legacy.add("server1");
		legacy.add("server2");

	}

	@TestFactory
	java.util.stream.Stream<DynamicTest> backendControlEnrollmentRequiresTransportBoundIdentityOrRouteProof() {
		return java.util.stream.Stream.of("BUNGEECORD", "VELOCITY")
				.flatMap(platform -> java.util.Arrays.stream(BungeeMethod.values())
						.map(method -> DynamicTest.dynamicTest(platform + " " + method, () -> {
							VotingPluginProxyTestImpl proxy = new VotingPluginProxyTestImpl();
							proxy.setProxyPlatform(platform);
							proxy.setMethod(method);
							java.nio.file.Path keyDirectory = java.nio.file.Files.createTempDirectory("vp-enrollment-");
							java.nio.file.Files.writeString(keyDirectory.resolve("secretkey.key"),
									java.util.Base64.getEncoder().encodeToString(new byte[32]));
							proxy.setDataFolder(keyDirectory.toFile());
							com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler messages =
									new com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler() {
								@Override public void sendMessage(String server, int delay, JsonEnvelope envelope) { }
							};
							proxy.registerControlEnrollmentListenerForTest(messages);
							java.util.UUID requestId = java.util.UUID.randomUUID();
							String endpoint = "http://control.example.test:2150";
							com.bencodez.votingplugin.control.ControlEnrollmentAuthenticator signer =
									com.bencodez.votingplugin.control.ControlEnrollmentAuthenticator.load(
											keyDirectory.resolve("secretkey.key"));
							String initialProof = signer.signRequest("Server1", requestId, endpoint, "", "");
							messages.onMessage(VotingPluginWire.controlEnrollmentRequest("Server1", "",
									endpoint, requestId, "", initialProof));
							if (method == BungeeMethod.PLUGINMESSAGING || method == BungeeMethod.HTTP) {
								assertEquals(null, proxy.getControlEnrollmentSource());
								assertEquals(null, proxy.getControlEnrollmentResult());
								return;
							}
							VotingPluginWire.ControlEnrollmentResult challenge =
									VotingPluginWire.readControlEnrollmentResult(proxy.getControlEnrollmentResult());
							assertTrue(challenge.valid);
							assertFalse(challenge.challenge.isEmpty());
							assertTrue(signer.verifiesResult(challenge.authenticator, challenge.nodeId,
									challenge.requestId, challenge.success, challenge.challenge));
							messages.onMessage(VotingPluginWire.controlEnrollmentRequest("Server1", "a".repeat(64),
									endpoint, requestId));
							assertEquals(null, proxy.getControlEnrollmentSource());
							String responseProof = signer.signRequest("Server1", requestId, endpoint, "a".repeat(64),
									challenge.challenge);
							JsonEnvelope proved = VotingPluginWire.controlEnrollmentRequest("Server1", "a".repeat(64),
									endpoint, requestId, challenge.challenge, responseProof);
							messages.onMessage(proved);
							assertEquals("Server1", proxy.getControlEnrollmentSource());
							assertEquals(1, proxy.getControlEnrollmentInstallCount());
							messages.onMessage(proved);
							assertEquals(1, proxy.getControlEnrollmentInstallCount());
						})));
	}

	@Test
	void httpControlEnrollmentUsesAuthenticatedBackendIdentity() {
		VotingPluginProxyTestImpl proxy = new VotingPluginProxyTestImpl();
		proxy.setMethod(BungeeMethod.HTTP);
		java.util.UUID requestId = java.util.UUID.randomUUID();
		JsonEnvelope request = VotingPluginWire.controlEnrollmentRequest("Server1", "",
				"http://control.example.test:2150", requestId);

		proxy.handleAuthenticatedHttpEnvelopeForTest(new HttpProxyTransportServer.ReceivedEnvelope(
				"Server1", "message-1", request));

		assertEquals("Server1", proxy.getControlEnrollmentSource());
	}

	@Test
	void decodedHttpEnvelopeKeepsAuthenticatedTlsSourceForRouting() throws Exception {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		var handler = Mockito.mock(com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler.class);
		votingPluginProxy.setGlobalMessageProxyHandlerForTest(handler);
		JsonEnvelope status = VotingPluginWire.status("Server1");

		votingPluginProxy.handleHttpTransportEnvelopeForTest(new HttpProxyTransportServer.ReceivedEnvelope(
				"Server1", "message-1", status));
		votingPluginProxy.handleHttpTransportEnvelopeForTest(new HttpProxyTransportServer.ReceivedEnvelope(
				"Server2", "message-2", status));

		org.mockito.ArgumentCaptor<JsonEnvelope> delivered = org.mockito.ArgumentCaptor.forClass(JsonEnvelope.class);
		verify(handler).onMessage(delivered.capture());
		assertEquals(status.getSubChannel(), delivered.getValue().getSubChannel());
		assertEquals(status.getFields(), delivered.getValue().getFields());
		Mockito.verifyNoMoreInteractions(handler);

		JsonEnvelope enrollment = VotingPluginWire.controlEnrollmentRequest("Server1", "",
				"http://control.example.test:2150", java.util.UUID.randomUUID());
		votingPluginProxy.handleHttpTransportEnvelopeForTest(new HttpProxyTransportServer.ReceivedEnvelope(
				"Server1", "message-3", enrollment));
		assertEquals("Server1", votingPluginProxy.getControlEnrollmentSource());
	}

	@Test
	void durableHttpQueueReceivesSemanticEnvelopeBeforeWireEncoding() throws Exception {
		HttpProxyTransportServer transport = Mockito.mock(HttpProxyTransportServer.class);
		setProxyField(votingPluginProxy, "httpTransportServer", transport);
		JsonEnvelope semantic = VotingPluginWire.status("Server1");
		Mockito.when(transport.send(Mockito.eq("Server1"), Mockito.eq("delivery-1"),
				Mockito.any(JsonEnvelope.class))).thenReturn(true);

		assertTrue(votingPluginProxy.sendDurableHttpEnvelopeThroughTransportForTest(
				"Server1", "delivery-1", semantic));

		org.mockito.ArgumentCaptor<JsonEnvelope> persisted = org.mockito.ArgumentCaptor.forClass(JsonEnvelope.class);
		verify(transport).send(Mockito.eq("Server1"), Mockito.eq("delivery-1"), persisted.capture());
		assertEquals(semantic.getSubChannel(), persisted.getValue().getSubChannel());
		assertEquals(semantic.getFields(), persisted.getValue().getFields());
	}

	@Test
	void multiProxyHandlerKeepsItsAuthenticatorGenerationDuringReload() throws Exception {
		var oldAuthenticator = com.bencodez.votingplugin.proxy.security.SharedTransportEnvelopeAuthenticator.load(
				temporaryDirectory.resolve("secretkey.key"),
				com.bencodez.votingplugin.proxy.security.SharedTransportEnvelopeAuthenticator.Mode.COMPATIBILITY);
		setProxyField(votingPluginProxy, "sharedTransportAuthenticator", oldAuthenticator);
		votingPluginProxy.loadMultiProxySupport();
		MultiProxyHandler installed = votingPluginProxy.getMultiProxyHandler();

		byte[] replacementKey = new byte[32];
		java.util.Arrays.fill(replacementKey, (byte) 1);
		java.nio.file.Files.writeString(temporaryDirectory.resolve("secretkey.key"),
				java.util.Base64.getEncoder().encodeToString(replacementKey));
		var replacementAuthenticator = com.bencodez.votingplugin.proxy.security.SharedTransportEnvelopeAuthenticator.load(
				temporaryDirectory.resolve("secretkey.key"),
				com.bencodez.votingplugin.proxy.security.SharedTransportEnvelopeAuthenticator.Mode.REQUIRED);
		setProxyField(votingPluginProxy, "sharedTransportAuthenticator", replacementAuthenticator);

		assertSame(oldAuthenticator, installed.getSharedTransportAuthenticator());
		assertSame(replacementAuthenticator, getProxyField(votingPluginProxy, "sharedTransportAuthenticator"));
	}

	@Test
	void controlReloadRefreshesMultiProxySecurityWithoutReplacingItsListeners() throws Exception {
		Mockito.when(votingPluginProxy.getConfig().getMultiProxySupport()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getMultiProxyMethod()).thenReturn("REDIS");
		Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("PLUGINMESSAGING");
		Mockito.when(votingPluginProxy.getConfig().getSharedTransportAuthentication()).thenReturn("REQUIRED");

		votingPluginProxy.reloadFromControl();

		assertSame(multiProxyHandler, votingPluginProxy.getMultiProxyHandler());
		verify(multiProxyHandler).refreshTransportSecurity(
				(com.bencodez.votingplugin.proxy.security.SharedTransportEnvelopeAuthenticator) getProxyField(
						votingPluginProxy, "sharedTransportAuthenticator"));
		verify(multiProxyHandler, never()).close();
	}

	@Test
	void encryptedPluginEnrollmentUsesConnectionSourceValidation() throws Exception {
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		votingPluginProxy.setValidateControlEnrollmentRequest(true);
		java.nio.file.Files.writeString(temporaryDirectory.resolve("secretkey.key"),
				java.util.Base64.getEncoder().encodeToString(new byte[32]));
		JsonEnvelope enrollment = communicationEncryption().encrypt(VotingPluginWire.controlEnrollmentRequest(
				"Server1", "a".repeat(64), "http://control.example.test:2150", java.util.UUID.randomUUID()));
		byte[] packet = pluginMessagePacket(enrollment);

		votingPluginProxy.onPluginMessageReceived(new java.io.DataInputStream(
				new java.io.ByteArrayInputStream(packet)), "Server2");
		assertEquals(0, votingPluginProxy.getControlEnrollmentInstallCount());
		votingPluginProxy.onPluginMessageReceived(new java.io.DataInputStream(
				new java.io.ByteArrayInputStream(packet)), "Server1");
		assertEquals(1, votingPluginProxy.getControlEnrollmentInstallCount());
		assertEquals("Server1", votingPluginProxy.getControlEnrollmentSource());
	}

	private com.bencodez.votingplugin.proxy.security.TransportEnvelopeEncryption communicationEncryption()
			throws Exception {
		java.nio.file.Path keyFile = temporaryDirectory.resolve("secretkey.key");
		java.nio.file.Files.writeString(keyFile, java.util.Base64.getEncoder().encodeToString(new byte[32]));
		var encryption = com.bencodez.votingplugin.proxy.security.TransportEnvelopeEncryption.load(keyFile,
				com.bencodez.votingplugin.proxy.security.TransportEnvelopeEncryption.Domain.PROXY_BACKEND, true);
		var field = VotingPluginProxy.class.getDeclaredField("communicationEncryption");
		field.setAccessible(true);
		ReflectiveAccess.set(field, votingPluginProxy, encryption);
		return encryption;
	}

	private static byte[] pluginMessagePacket(JsonEnvelope envelope) throws Exception {
		String payload = com.bencodez.simpleapi.servercomm.codec.JsonEnvelopeCodec.encode(envelope);
		var bytes = new java.io.ByteArrayOutputStream();
		try (var output = new java.io.DataOutputStream(bytes)) {
			output.writeUTF(envelope.getSubChannel());
			output.writeInt(payload.getBytes(java.nio.charset.StandardCharsets.UTF_8).length);
			output.writeUTF(payload);
		}
		return bytes.toByteArray();
	}

	@Test
	void backendControlEnrollmentRejectsMismatchedTransportIdentity() {
		VotingPluginProxyTestImpl proxy = new VotingPluginProxyTestImpl();
		proxy.setMethod(BungeeMethod.HTTP);
		com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler messages =
				new com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler() {
			@Override public void sendMessage(String server, int delay, JsonEnvelope envelope) { }
		};
		proxy.registerControlEnrollmentListenerForTest(messages);
		JsonEnvelope mismatched = VotingPluginWire.controlEnrollmentRequest("Server1", "",
				"http://control.example.test:2150", java.util.UUID.randomUUID())
				.toBuilder().put(VotingPluginWire.K_SERVER, "Server2").build();

		messages.onMessage(mismatched);

		assertEquals(null, proxy.getControlEnrollmentSource());
	}

	@Test
	void backendControlEnrollmentDoesNotChallengeAnExternalControlEndpoint() throws Exception {
		VotingPluginProxyTestImpl proxy = new VotingPluginProxyTestImpl();
		proxy.setMethod(BungeeMethod.REDIS);
		java.nio.file.Files.writeString(temporaryDirectory.resolve("secretkey.key"),
				java.util.Base64.getEncoder().encodeToString(new byte[32]));
		proxy.setDataFolder(temporaryDirectory.toFile());
		proxy.setControlEnrollmentRouteProved(false);
		com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler messages =
				new com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler() {
			@Override public void sendMessage(String server, int delay, JsonEnvelope envelope) { }
		};
		proxy.registerControlEnrollmentListenerForTest(messages);
		String endpoint = "http://external.example.test:2150";
		java.util.UUID requestId = java.util.UUID.randomUUID();
		com.bencodez.votingplugin.control.ControlEnrollmentAuthenticator signer =
				com.bencodez.votingplugin.control.ControlEnrollmentAuthenticator.load(
						temporaryDirectory.resolve("secretkey.key"));
		messages.onMessage(VotingPluginWire.controlEnrollmentRequest("Server1", "", endpoint, requestId, "",
				signer.signRequest("Server1", requestId, endpoint, "", "")));

		VotingPluginWire.ControlEnrollmentResult result =
				VotingPluginWire.readControlEnrollmentResult(proxy.getControlEnrollmentResult());
		assertTrue(result.valid);
		assertFalse(result.success);
		assertTrue(result.challenge.isEmpty());
		assertTrue(signer.verifiesResult(result.authenticator, result.nodeId,
				result.requestId, result.success, result.challenge));
		assertEquals(0, proxy.getControlEnrollmentInstallCount());
	}

	@Test
	void httpMethodPreparationRejectsAnOccupiedPortBeforeConfigurationPublication() throws Exception {
		try (java.net.ServerSocket occupied = new java.net.ServerSocket(0, 1,
				java.net.InetAddress.getByName("127.0.0.1"))) {
			com.bencodez.votingplugin.proxy.VotingPluginProxyConfig candidate =
					Mockito.mock(com.bencodez.votingplugin.proxy.VotingPluginProxyConfig.class);
			Mockito.when(candidate.getHttpHost()).thenReturn("127.0.0.1");
			Mockito.when(candidate.getHttpPort()).thenReturn(occupied.getLocalPort());
			Mockito.when(candidate.getHttpPublicEndpoint())
					.thenReturn("https://proxy.example.test:" + occupied.getLocalPort());

			assertThrows(IllegalStateException.class,
					() -> votingPluginProxy.prepareHttpTransportChange(candidate));
		}
	}

	@Test
	void indeterminateHttpVoteRetriesWithThePublishedStableDeliveryId() {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		String deliveryId = "00000000-0000-0000-0000-000000000159";
		votingPluginProxy.failNextGeneratedHttpSend(deliveryId);

		assertTrue(votingPluginProxy.sendHttpVoteEnvelopeWithRecoveryForTest("Server1",
				JsonEnvelope.builder("vote").build()));
		assertEquals(java.util.List.of(deliveryId), votingPluginProxy.getAttemptedVotePartyDeliveryIds());
	}

	@Test
	void indeterminateGenericHttpSendRecoversWithoutEscapingToRetryTheVote() {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		String deliveryId = "00000000-0000-0000-0000-00000000016a";
		votingPluginProxy.failNextGeneratedHttpSend(deliveryId);

		assertTrue(votingPluginProxy.sendGenericHttpEnvelopeForTest("Server1",
				VotingPluginWire.voteUpdate("uuid", 1, 10, "Service", 100L, "totals")));
		assertEquals(java.util.List.of(deliveryId), votingPluginProxy.getAttemptedVotePartyDeliveryIds());
	}

	@Test
	void rejectedGenericHttpSendIsHandledWithoutEscapingToRetryTheVote() {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(false);

		assertFalse(votingPluginProxy.sendGenericHttpEnvelopeForTest("Server1",
				VotingPluginWire.voteUpdate("uuid", 1, 10, "Service", 100L, "totals")));
	}

	@Test
	void rejectedRewardBearingAuxiliarySendRetainsItsStableDeliveryIdForRetry() {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(false);
		String deliveryId = "00000000-0000-0000-0000-00000000016b";
		JsonEnvelope envelope = VotingPluginWire.voteDelayRejected("Player",
				"00000000-0000-0000-0000-000000000001", "Service", true);

		assertFalse(votingPluginProxy.sendStableHttpEnvelopeForTest("Server1", deliveryId, envelope));
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		assertTrue(votingPluginProxy.sendStableHttpEnvelopeForTest("Server1", deliveryId, envelope));
		assertEquals(java.util.List.of(deliveryId, deliveryId),
				votingPluginProxy.getAttemptedVotePartyDeliveryIds());
	}

	@Test
	void rejectedOnlineHttpBroadcastRetriesWithTheSameDeliveryId() throws Exception {
		Mockito.when(votingPluginProxy.getConfig().getProxyBroadcastEnabled()).thenReturn(true);
		votingPluginProxy.setStandaloneBroadcastForwarding(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		votingPluginProxy.setStableHttpDeliveryResults(true, false, true);
		votingPluginProxy.setGlobalMessageProxyHandlerForTest(
				Mockito.mock(com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler.class));
		java.lang.reflect.Field decider = VotingPluginProxy.class.getDeclaredField("proxyBroadcastDecider");
		decider.setAccessible(true);
		ReflectiveAccess.set(decider, votingPluginProxy, new ProxyBroadcastDecider(votingPluginProxy::getConfig,
				votingPluginProxy::getAllAvailableServers, server -> true, server -> false));
		java.util.UUID voteId = java.util.UUID.randomUUID();

		assertThrows(VotingPluginProxy.VoteRetryException.class,
				() -> votingPluginProxy.vote("Player", "Service", true, false, 100L, null,
						"00000000-0000-0000-0000-000000000001", voteId));
		votingPluginProxy.vote("Player", "Service", true, false, 100L, null,
				"00000000-0000-0000-0000-000000000001", voteId);

		assertEquals(3, votingPluginProxy.getAttemptedVotePartyDeliveryIds().size());
		assertFalse(votingPluginProxy.getAttemptedVotePartyDeliveryIds().get(0)
				.equals(votingPluginProxy.getAttemptedVotePartyDeliveryIds().get(1)));
		assertEquals(votingPluginProxy.getAttemptedVotePartyDeliveryIds().get(1),
				votingPluginProxy.getAttemptedVotePartyDeliveryIds().get(2));
	}

	@Test
	void cachedHttpVoteReusesItsDeterministicIdAfterRestart() {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		OfflineBungeeVote pending = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "uuid",
				"Service", 100L, false, "totals");

		assertTrue(votingPluginProxy.sendHttpVoteEnvelopeWithRecoveryForTest("Server1",
				JsonEnvelope.builder("vote").build(), pending));

		OfflineBungeeVote restored = new OfflineBungeeVote(pending.getVoteId(), pending.getPlayerName(),
				pending.getUuid(), pending.getService(), pending.getTime(), pending.isRealVote(), pending.getText(),
				pending.isBroadcastForwarded(), pending.isProxyBroadcastHandled(), pending.getBroadcastTargets(),
				pending.getBroadcastForwardedServers(), pending.isRewardDelivered(),
				OfflineBungeeVote.decodeHttpDeliveryIds(pending.encodeHttpDeliveryIds()));
		assertTrue(votingPluginProxy.sendHttpVoteEnvelopeWithRecoveryForTest("Server1",
				JsonEnvelope.builder("vote").build(), restored));
		assertEquals(2, votingPluginProxy.getAttemptedVotePartyDeliveryIds().size());
		assertEquals(votingPluginProxy.getAttemptedVotePartyDeliveryIds().get(0),
				votingPluginProxy.getAttemptedVotePartyDeliveryIds().get(1));
	}

	@Test
	void standaloneHttpBroadcastUsesSeparateStableIdFromRewardDelivery() {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		String rewardId = "00000000-0000-0000-0000-000000000162";
		OfflineBungeeVote pending = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "uuid",
				"Service", 100L, true, "totals");
		pending.setHttpDeliveryId("Server1", rewardId);

		assertTrue(votingPluginProxy.sendHttpBroadcastEnvelopeWithRecoveryForTest("Server1",
				JsonEnvelope.builder("vote").build(), pending));
		assertEquals(rewardId, pending.getHttpDeliveryId("Server1"));
		assertEquals(1, votingPluginProxy.getAttemptedVotePartyDeliveryIds().size());
		assertFalse(rewardId.equals(votingPluginProxy.getAttemptedVotePartyDeliveryIds().get(0)));
	}

	@Test
	void cachedStandaloneBroadcastReusesItsDeterministicIdAfterRestart() {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		OfflineBungeeVote pending = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "uuid",
				"Service", 100L, true, "totals");

		assertTrue(votingPluginProxy.sendHttpBroadcastEnvelopeWithRecoveryForTest("Server1",
				JsonEnvelope.builder("broadcast").build(), pending));
		OfflineBungeeVote restored = new OfflineBungeeVote(pending.getVoteId(), pending.getPlayerName(), pending.getUuid(),
				pending.getService(), pending.getTime(), pending.isRealVote(), pending.getText(), false, true,
				java.util.Set.of("Server1"), java.util.Set.of(), pending.isRewardDelivered(),
				OfflineBungeeVote.decodeHttpDeliveryIds(pending.encodeHttpDeliveryIds()),
				OfflineBungeeVote.decodeHttpBroadcastDeliveryIds(pending.encodeHttpBroadcastDeliveryIds()));
		assertTrue(votingPluginProxy.sendHttpBroadcastEnvelopeWithRecoveryForTest("Server1",
				JsonEnvelope.builder("broadcast").build(), restored));
		assertEquals(2, votingPluginProxy.getAttemptedVotePartyDeliveryIds().size());
		assertEquals(votingPluginProxy.getAttemptedVotePartyDeliveryIds().get(0),
				votingPluginProxy.getAttemptedVotePartyDeliveryIds().get(1));
	}

	@Test
	void acceptedRewardStillPersistsUnresolvedStandaloneBroadcast() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote state = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "player-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1"),
				java.util.Collections.emptySet(), true, java.util.Collections.emptyMap(),
				java.util.Map.of("Server1", "00000000-0000-0000-0000-000000000169"));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.when(voteCache.addOnlineVoteDurably("player-uuid", state)).thenReturn(true);

		assertTrue(spyProxy.persistUncachedStandaloneBroadcastForTest("player-uuid", state, false));

		assertTrue(state.isRewardDelivered());
		assertFalse(state.isBroadcastForwarded());
		verify(voteCache).addOnlineVoteDurably("player-uuid", state);
	}

	@Test
	void uncachedStandaloneBroadcastPersistsAsBroadcastOnlyState() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote state = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "player-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1"),
				java.util.Collections.emptySet(), false, java.util.Collections.emptyMap(),
				java.util.Map.of("Server1", "00000000-0000-0000-0000-000000000169"));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.when(voteCache.addOnlineVoteDurably("player-uuid", state)).thenReturn(true);

		assertTrue(spyProxy.persistUncachedStandaloneBroadcastForTest("player-uuid", state, false));

		assertTrue(state.isRewardDelivered());
		assertFalse(state.isBroadcastForwarded());
		verify(voteCache).addOnlineVoteDurably("player-uuid", state);
	}

	@Test
	void uncachedStandaloneBroadcastRetainsFailedDurabilityForRetry() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote state = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "player-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1"),
				java.util.Collections.emptySet(), false, java.util.Collections.emptyMap(),
				java.util.Map.of("Server1", "00000000-0000-0000-0000-000000000169"));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.when(voteCache.addOnlineVoteDurably("player-uuid", state)).thenReturn(false);
		Mockito.when(voteCache.retainOnlineVoteForPersistenceRetry("player-uuid", state)).thenReturn(true);

		assertFalse(spyProxy.persistUncachedStandaloneBroadcastForTest("player-uuid", state, false));
		verify(voteCache).addOnlineVoteDurably("player-uuid", state);
		verify(voteCache).retainOnlineVoteForPersistenceRetry("player-uuid", state);
	}

	@Test
	void standaloneBroadcastDoesNotSendBeforeItsCanonicalStateIsDurable() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote state = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "player-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1"),
				java.util.Collections.emptySet(), true);
		Mockito.when(voteCache.addOnlineVoteDurably("player-uuid", state)).thenReturn(false);
		Mockito.when(voteCache.retainOnlineVoteForPersistenceRetry("player-uuid", state)).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		assertFalse(spyProxy.persistAndSendStandaloneBroadcastForTest("player-uuid", state,
				java.util.Set.of("Server1"), new java.util.LinkedHashSet<>()));

		assertTrue(spyProxy.getAttemptedVotePartyDeliveryIds().isEmpty());
		verify(voteCache).retainOnlineVoteForPersistenceRetry("player-uuid", state);
		verify(voteCache, never()).updateOnlineVote("player-uuid", state);
	}

	@Test
	void standaloneBroadcastPersistsCanonicalStateBeforeSending() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote state = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "player-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1"),
				java.util.Collections.emptySet(), true);
		Mockito.when(voteCache.addOnlineVoteDurably("player-uuid", state)).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote("player-uuid", state)).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		assertTrue(spyProxy.persistAndSendStandaloneBroadcastForTest("player-uuid", state,
				java.util.Set.of("Server1"), new java.util.LinkedHashSet<>()));

		assertEquals(1, spyProxy.getAttemptedVotePartyDeliveryIds().size());
		org.mockito.InOrder order = Mockito.inOrder(voteCache);
		order.verify(voteCache).addOnlineVoteDurably("player-uuid", state);
		order.verify(voteCache).updateOnlineVote("player-uuid", state);
		verify(voteCache, never()).removeOnlineVote("player-uuid", state);
	}

	@Test
	void liveVotePropagatesRetryWhenProcessingCannotBeMadeDurable() {
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		votingPluginProxy.setProxyMySQL(null);

		com.bencodez.votingplugin.proxy.VotingPluginProxy.VoteRetryException failure = assertThrows(
				com.bencodez.votingplugin.proxy.VotingPluginProxy.VoteRetryException.class,
				() -> votingPluginProxy.vote("Player", "Service", true, false, 100L, null,
						"00000000-0000-0000-0000-000000000001"));

		assertTrue(failure.getMessage().contains("retry is required"));
	}

	@Test
	void liveVoteRetryKeepsTimestampAndDoesNotApplyVotePartyTwice() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any()))
				.thenReturn(false, true, true);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		java.util.UUID voteId = java.util.UUID.randomUUID();

		assertThrows(VotingPluginProxy.VoteRetryException.class,
				() -> spyProxy.vote("Player", "Service", true, false, 0L, null,
						"00000000-0000-0000-0000-000000000001", voteId));
		java.lang.reflect.Field retriesField = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retriesField.setAccessible(true);
		Object retryState = ((java.util.Map<?, ?>) retriesField.get(spyProxy)).get(voteId);
		java.lang.reflect.Field timeField = retryState.getClass().getDeclaredField("time");
		timeField.setAccessible(true);
		timeField.setLong(retryState, 123456789L);
		spyProxy.setAvailableServers("Server1", "Server2", "Server3");
		spyProxy.vote("Player", "Service", true, false, 0L, null,
				"00000000-0000-0000-0000-000000000001", voteId);

		assertEquals("123456789", spyProxy.getLastVoteEnvelope().getFields().get(VotingPluginWire.K_TIME));
		verify(spyProxy).addVoteParty();
		verify(voteCache, Mockito.times(3)).addServerVoteDurably(Mockito.anyString(), Mockito.any());
	}

	/** Reward storage for the manual vote tests. The first `failures` writes are refused. */
	private VotingPluginProxyTestImpl proxyWithFailingVoteStorage(int failures) {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		votingPluginProxy.setStandaloneBroadcastForwarding(false);
		java.util.concurrent.atomic.AtomicInteger writes = new java.util.concurrent.atomic.AtomicInteger();
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any()))
				.thenAnswer(call -> writes.incrementAndGet() > failures);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		return spyProxy;
	}

	@Test
	void failedManualVoteIsFinishedOnceUnderItsOriginalId() {
		VotingPluginProxyTestImpl spyProxy = proxyWithFailingVoteStorage(2);

		java.util.UUID failed = spyProxy.manualVote("Player", "Service");
		assertNotNull(failed);
		assertEquals(VotingPluginProxy.ManualRetryResult.MISMATCH,
				spyProxy.retryManualVote("OtherPlayer", "Service", failed));
		assertEquals(VotingPluginProxy.ManualRetryResult.MISMATCH,
				spyProxy.retryManualVote("Player", "OtherService", failed));
		assertEquals(VotingPluginProxy.ManualRetryResult.UNFINISHED,
				spyProxy.retryManualVote("Player", "Service", failed));
		assertEquals(VotingPluginProxy.ManualRetryResult.FINISHED,
				spyProxy.retryManualVote("player", "service", failed));

		assertEquals(failed.toString(), spyProxy.getLastVoteEnvelope().getFields().get(VotingPluginWire.K_VOTE_ID));
		assertEquals(VotingPluginProxy.ManualRetryResult.NOT_UNFINISHED,
				spyProxy.retryManualVote("Player", "Service", failed));
		verify(spyProxy).addVoteParty();
	}

	@Test
	void everyNormalManualVoteCountsUnderANewId() {
		VotingPluginProxyTestImpl spyProxy = proxyWithFailingVoteStorage(0);

		assertNull(spyProxy.manualVote("Player", "Service"));
		String first = spyProxy.getLastVoteEnvelope().getFields().get(VotingPluginWire.K_VOTE_ID);
		assertNull(spyProxy.manualVote("Player", "Service"));
		assertFalse(first.equals(spyProxy.getLastVoteEnvelope().getFields().get(VotingPluginWire.K_VOTE_ID)));
		// A completed ID is refused, like one that never existed.
		for (java.util.UUID id : java.util.List.of(java.util.UUID.fromString(first), java.util.UUID.randomUUID())) {
			assertEquals(VotingPluginProxy.ManualRetryResult.NOT_UNFINISHED,
					spyProxy.retryManualVote("Player", "Service", id));
		}
		verify(spyProxy, Mockito.times(2)).addVoteParty();
	}

	@Test
	void retryOfAVotingSiteVoteStaysWithItsListener() {
		VotingPluginProxyTestImpl spyProxy = proxyWithFailingVoteStorage(1);
		java.util.UUID siteVote = java.util.UUID.randomUUID();

		assertThrows(VotingPluginProxy.VoteRetryException.class,
				() -> spyProxy.vote("Player", "Service", true, false, 0L, null, null, siteVote));
		assertEquals(VotingPluginProxy.ManualRetryResult.NOT_UNFINISHED,
				spyProxy.retryManualVote("Player", "Service", siteVote));
		verify(spyProxy).addVoteParty();
	}

	@Test
	void manualVoteCompletedElsewhereCannotBeRetried() {
		VotingPluginProxyTestImpl spyProxy = proxyWithFailingVoteStorage(1);
		java.util.UUID failed = spyProxy.manualVote("Player", "Service");

		// The path a queue replay or shutdown settlement takes, without the command.
		spyProxy.vote("Player", "Service", false, true, 0L, null, null, failed);

		assertEquals(VotingPluginProxy.ManualRetryResult.NOT_UNFINISHED,
				spyProxy.retryManualVote("Player", "Service", failed));
		verify(spyProxy).addVoteParty();
	}

	@Test
	void retryAddsToTotalsSavedAfterTheFailedAttempt() throws Exception {
		VotingPluginProxyTestImpl spyProxy = proxyWithFailingVoteStorage(0);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(proxyMySQL.containsKeyQuery(Mockito.anyString())).thenReturn(true);
		java.util.concurrent.atomic.AtomicInteger saved = new java.util.concurrent.atomic.AtomicInteger(10);
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenAnswer(call -> new java.util.ArrayList<>(
				java.util.List.of(new Column("AllTimeTotal", new DataValueInt(saved.get())))));
		Mockito.doThrow(new IllegalStateException("party persistence failed")).when(spyProxy).addVoteParty();

		java.util.UUID failed = spyProxy.manualVote("Player", "Service");
		assertNotNull(failed);
		saved.set(11); // A vote from another site.
		assertEquals(VotingPluginProxy.ManualRetryResult.FINISHED,
				spyProxy.retryManualVote("Player", "Service", failed));

		verify(proxyMySQL).update(Mockito.anyString(), Mockito.<java.util.ArrayList<Column>>argThat(update ->
				update.stream().anyMatch(column -> column.getName().equals("AllTimeTotal")
						&& column.getValue().getInt() == 12)));
	}

	@Test
	void runtimeReplacementWaitsForLiveVoteRetryToSettle() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any()))
				.thenReturn(false, true, true);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		java.util.UUID voteId = java.util.UUID.randomUUID();

		assertThrows(VotingPluginProxy.VoteRetryException.class,
				() -> spyProxy.vote("Player", "Service", true, false, 100L, null,
						"00000000-0000-0000-0000-000000000001", voteId));
		IllegalStateException blocked = assertThrows(IllegalStateException.class,
				spyProxy::prepareForRuntimeReplacement);
		assertTrue(blocked.getMessage().contains("Live vote retries"));

		spyProxy.setAvailableServers("Server1", "Server2", "Server3");
		spyProxy.vote("Player", "Service", true, false, 100L, null,
				"00000000-0000-0000-0000-000000000001", voteId);

		verify(spyProxy).addVoteParty();
	}

	@Test
	void finalShutdownMovesLiveVoteRetryIntoDurableOutbox() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any()))
				.thenReturn(false, true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.retainOnlineVoteForPersistenceRetry(Mockito.anyString(), Mockito.any()))
				.thenReturn(true);
		Mockito.when(voteCache.retainServerVoteForPersistenceRetry(Mockito.anyString(), Mockito.any()))
				.thenReturn(true);
		Mockito.when(voteCache.retryPendingVotePersistence()).thenReturn(true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		java.util.UUID voteId = java.util.UUID.randomUUID();

		assertThrows(VotingPluginProxy.VoteRetryException.class,
				() -> spyProxy.vote("Player", "Service", true, false, 100L, null,
						"00000000-0000-0000-0000-000000000001", voteId));
		spyProxy.onDisable(false);

		verify(voteCache).retryPendingVotePersistence();
		java.lang.reflect.Field retries = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retries.setAccessible(true);
		assertTrue(((java.util.Map<?, ?>) retries.get(spyProxy)).isEmpty());
	}

	@Test
	void runtimeRetryPersistsAckOutboxWhoseInitialInsertFailedBeforePublishing() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.tryRemoveOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.retryPendingVotePersistence()).thenReturn(true);
		Mockito.when(voteCache.updateTimeVote(Mockito.any())).thenReturn(true);
		Mockito.when(multiProxyHandler.sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.addTimeVoteToCache(Mockito.any())).thenAnswer(new org.mockito.stubbing.Answer<Boolean>() {
			private int attempts;

			@Override
			public Boolean answer(org.mockito.invocation.InvocationOnMock invocation) {
				VoteTimeQueue outbox = invocation.getArgument(0);
				if (++attempts == 1) return false;
				queue.add(outbox);
				return true;
			}
		});
		Mockito.when(votingPluginProxy.getConfig().getMultiProxySupport()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getMultiProxyOneGlobalReward()).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getProxyServerName()).thenReturn("Proxy1");
		Mockito.when(votingPluginProxy.getConfig().getWaitUntilVoteDelaySites()).thenReturn(java.util.List.of("Site"));
		Mockito.when(votingPluginProxy.getConfig().getWaitUntilVoteDelayService("Site")).thenReturn("Service");
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipients()).thenReturn(java.util.Set.of("Proxy2"));
		Mockito.when(multiProxyHandler.getConfiguredMultiProxyVoteRecipients())
				.thenReturn(new java.util.LinkedHashSet<>(java.util.Set.of("Proxy2", "ProxyLegacy")));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		Mockito.doReturn(true).when(spyProxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(),
				Mockito.anyString(), Mockito.any(), Mockito.anyBoolean());
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenReturn(new java.util.ArrayList<>());
		spyProxy.setAvailableServers();
		java.util.UUID voteId = java.util.UUID.randomUUID();

		Class<?> retryType = Class.forName("com.bencodez.votingplugin.proxy.VotingPluginProxy$LiveVoteRetryState");
		java.lang.reflect.Constructor<?> constructor = retryType.getDeclaredConstructor();
		constructor.setAccessible(true);
		Object retry = ReflectiveAccess.newInstance(constructor, new Object[]{});
		for (java.util.Map.Entry<String, Object> field : java.util.Map.<String, Object>of(
				"player", "Player", "service", "Service", "uuid",
				"00000000-0000-0000-0000-000000000001", "time", 100L, "realVote", true,
				"requestIdentity", "player\u0000service").entrySet()) {
			java.lang.reflect.Field target = retryType.getDeclaredField(field.getKey());
			target.setAccessible(true);
			target.set(retry, field.getValue());
		}
		java.lang.reflect.Field occurrence = retryType.getDeclaredField("canonicalOccurrenceTime");
		occurrence.setAccessible(true);
		occurrence.setLong(retry, 123L);
		java.lang.reflect.Field retriesField = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retriesField.setAccessible(true);
		@SuppressWarnings("unchecked")
		java.util.Map<java.util.UUID, Object> retries =
				(java.util.Map<java.util.UUID, Object>) retriesField.get(spyProxy);
		retries.put(voteId, retry);
		java.lang.reflect.Method begin = VotingPluginProxy.class.getDeclaredMethod("beginMultiProxyForwarding",
				retryType, VoteTimeQueue.class, String.class, String.class, String.class, long.class,
				boolean.class, com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class);
		begin.setAccessible(true);
		assertFalse((Boolean) ReflectiveAccess.invoke(begin, spyProxy, new Object[]{retry, null, "Player", "00000000-0000-0000-0000-000000000001", "Service", 100L, true, null}));
		verify(multiProxyHandler, never()).sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.any());
		assertFalse((Boolean) ReflectiveAccess.invoke(begin, spyProxy, new Object[]{retry, null, "Player", "00000000-0000-0000-0000-000000000001", "Service", 100L, true, null}));
		@SuppressWarnings({ "rawtypes", "unchecked" })
		org.mockito.ArgumentCaptor<java.util.Collection<String>> recipients =
				(org.mockito.ArgumentCaptor) org.mockito.ArgumentCaptor.forClass(java.util.Collection.class);
		org.mockito.ArgumentCaptor<JsonEnvelope> envelopes = org.mockito.ArgumentCaptor.forClass(JsonEnvelope.class);
		verify(multiProxyHandler, Mockito.times(2)).sendMultiProxyEnvelopeAccepted(envelopes.capture(), recipients.capture());
		assertTrue(envelopes.getAllValues().stream().allMatch(envelope ->
				VotingPluginWire.readVote(envelope).canonicalOccurrenceTime == 123L
				&& VotingPluginWire.readVote(envelope).time == 100L));
		assertEquals(java.util.Set.of(java.util.Set.of("proxy2"), java.util.Set.of("ProxyLegacy")),
				new java.util.HashSet<>(recipients.getAllValues()));
		java.lang.reflect.Method settle = VotingPluginProxy.class
				.getDeclaredMethod("settleLiveVoteRetriesForFinalShutdown");
		settle.setAccessible(true);
		assertFalse((Boolean) ReflectiveAccess.invoke(settle, spyProxy, new Object[]{}));

		org.mockito.ArgumentCaptor<VoteTimeQueue> outboxes = org.mockito.ArgumentCaptor.forClass(VoteTimeQueue.class);
		verify(voteCache, Mockito.atLeast(2)).addTimeVoteToCache(outboxes.capture());
		assertTrue(outboxes.getAllValues().stream().allMatch(outbox -> voteId.equals(outbox.getVoteId())));
		assertEquals(1, queue.size());
		assertEquals(100L, queue.element().getTime());
		assertEquals(123L, queue.element().getCanonicalOccurrenceTime());
		assertEquals(voteId, queue.element().getVoteId());
		assertEquals(java.util.Set.of("proxy2"), queue.element().getMultiProxyRecipients());
	}

	@Test
	void rejectedLegacyOnlyMultiProxySendKeepsLiveVoteForRetry() throws Exception {
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipients()).thenReturn(java.util.Collections.emptySet());
		Mockito.when(multiProxyHandler.getConfiguredMultiProxyVoteRecipients())
				.thenReturn(new java.util.LinkedHashSet<>(java.util.Set.of("ProxyLegacy")));
		Mockito.when(multiProxyHandler.sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.any())).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getProxyServerName()).thenReturn("Proxy1");
		Mockito.when(votingPluginProxy.getConfig().getWaitUntilVoteDelaySites()).thenReturn(java.util.List.of("Site"));
		Mockito.when(votingPluginProxy.getConfig().getWaitUntilVoteDelayService("Site")).thenReturn("Service");

		Class<?> retryType = Class.forName("com.bencodez.votingplugin.proxy.VotingPluginProxy$LiveVoteRetryState");
		java.lang.reflect.Constructor<?> constructor = retryType.getDeclaredConstructor();
		constructor.setAccessible(true);
		Object retry = ReflectiveAccess.newInstance(constructor, new Object[]{});
		java.util.UUID voteId = java.util.UUID.randomUUID();
		java.lang.reflect.Field retriesField = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retriesField.setAccessible(true);
		@SuppressWarnings("unchecked")
		java.util.Map<java.util.UUID, Object> retries =
				(java.util.Map<java.util.UUID, Object>) retriesField.get(votingPluginProxy);
		retries.put(voteId, retry);
		java.lang.reflect.Method begin = VotingPluginProxy.class.getDeclaredMethod("beginMultiProxyForwarding",
				retryType, VoteTimeQueue.class, String.class, String.class, String.class, long.class,
				boolean.class, com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class);
		begin.setAccessible(true);

		assertFalse((Boolean) ReflectiveAccess.invoke(begin, votingPluginProxy, new Object[]{retry, null, "Player", "00000000-0000-0000-0000-000000000001", "Service", 100L, true, null}));
		org.mockito.ArgumentCaptor<JsonEnvelope> envelope = org.mockito.ArgumentCaptor.forClass(JsonEnvelope.class);
		verify(multiProxyHandler).sendMultiProxyEnvelopeAccepted(envelope.capture(),
				Mockito.eq(java.util.Set.of("ProxyLegacy")));
		assertEquals("", envelope.getValue().getFields()
				.getOrDefault(VotingPluginWire.K_MULTI_PROXY_ORIGIN, ""));
	}

	@Test
	void capabilityDiscoveryDefersVoteUntilExpiryThenSendsOneLegacyCopy() throws Exception {
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipients()).thenReturn(java.util.Collections.emptySet());
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipientsAwaitingCapabilityRenewal())
				.thenReturn(java.util.Collections.emptySet());
		Mockito.when(multiProxyHandler.getConfiguredMultiProxyVoteRecipients())
				.thenReturn(new java.util.LinkedHashSet<>(java.util.Set.of("Candidate")));
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipientsAwaitingCapabilityDiscovery())
				.thenReturn(java.util.Set.of("Candidate"), java.util.Collections.emptySet());
		Mockito.when(votingPluginProxy.getConfig().getProxyServerName()).thenReturn("Proxy1");
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.addTimeVoteToCache(Mockito.any())).thenAnswer(invocation -> {
			queue.add(invocation.getArgument(0));
			return true;
		});
		Mockito.when(voteCache.updateTimeVote(Mockito.any())).thenReturn(true);
		Mockito.when(multiProxyHandler.sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.any()))
				.thenAnswer(invocation -> {
					assertTrue(queue.element().getMultiProxyLegacyPendingRecipients().isEmpty(),
							"legacy recipients must be durably cleared before the non-deduplicating send");
					return true;
				});
		java.util.concurrent.ScheduledExecutorService scheduler = Mockito
				.mock(java.util.concurrent.ScheduledExecutorService.class);
		votingPluginProxy.setSchedulerForTest(scheduler);
		VotingPluginProxyTestImpl proxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(proxy).getVoteCacheHandler();

		Class<?> retryType = Class.forName("com.bencodez.votingplugin.proxy.VotingPluginProxy$LiveVoteRetryState");
		java.lang.reflect.Constructor<?> constructor = retryType.getDeclaredConstructor();
		constructor.setAccessible(true);
		Object retry = ReflectiveAccess.newInstance(constructor, new Object[]{});
		java.util.UUID voteId = java.util.UUID.randomUUID();
		java.lang.reflect.Field retriesField = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retriesField.setAccessible(true);
		@SuppressWarnings("unchecked")
		java.util.Map<java.util.UUID, Object> retries =
				(java.util.Map<java.util.UUID, Object>) retriesField.get(proxy);
		retries.put(voteId, retry);
		java.lang.reflect.Method begin = VotingPluginProxy.class.getDeclaredMethod("beginMultiProxyForwarding",
				retryType, VoteTimeQueue.class, String.class, String.class, String.class, long.class,
				boolean.class, com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class);
		begin.setAccessible(true);

		assertFalse((Boolean) ReflectiveAccess.invoke(begin, proxy, new Object[]{retry, null, "Player", "00000000-0000-0000-0000-000000000001", "Service", 100L, true, null}));
		verify(multiProxyHandler, never()).sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.any());
		assertEquals(1, queue.size());
		assertTrue(queue.element().isMultiProxyCapabilityDiscoveryPending());
		assertEquals(100L, queue.element().getTime());
		assertEquals(100L, queue.element().getCanonicalOccurrenceTime());
		assertTrue(queue.element().isProcessed());
		verify(scheduler).schedule(Mockito.any(Runnable.class), Mockito.eq(5L),
				Mockito.eq(java.util.concurrent.TimeUnit.SECONDS));

		assertTrue((Boolean) ReflectiveAccess.invoke(begin, proxy, new Object[]{retry, queue.element(), "Player", "00000000-0000-0000-0000-000000000001", "Service", 100L, true, null}));
		verify(multiProxyHandler).sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.eq(java.util.Set.of("Candidate")));
		assertFalse(queue.element().isMultiProxyCapabilityDiscoveryPending());
		assertTrue(queue.element().isMultiProxyForwardingHandled(),
				"the durable discovery fence must be retired before reporting the legacy fallback complete");
		assertTrue(queue.element().getMultiProxyLegacyPendingRecipients().isEmpty());
		assertTrue((Boolean) ReflectiveAccess.invoke(begin, proxy, new Object[]{retry, queue.element(), "Player", "00000000-0000-0000-0000-000000000001", "Service", 100L, true, null}));
		verify(multiProxyHandler, Mockito.times(1)).sendMultiProxyEnvelopeAccepted(Mockito.any(),
				Mockito.eq(java.util.Set.of("Candidate")));
		verify(multiProxyHandler).renewMultiProxyVoteCapabilityDiscoveryIfDue();
	}

	@Test
	void capabilityDiscoveryPersistenceFailureCannotFallThroughToLegacySend() throws Exception {
		Mockito.when(multiProxyHandler.isMultiProxyVoteCapabilityRecoveryBlocked()).thenReturn(false, true);
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipients()).thenReturn(java.util.Collections.emptySet());
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipientsAwaitingCapabilityRenewal())
				.thenReturn(java.util.Collections.emptySet());
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipientsAwaitingCapabilityDiscovery())
				.thenReturn(java.util.Collections.emptySet());
		Mockito.when(multiProxyHandler.getConfiguredMultiProxyVoteRecipients())
				.thenReturn(new java.util.LinkedHashSet<>(java.util.Set.of("Candidate")));

		Class<?> retryType = Class.forName("com.bencodez.votingplugin.proxy.VotingPluginProxy$LiveVoteRetryState");
		java.lang.reflect.Constructor<?> constructor = retryType.getDeclaredConstructor();
		constructor.setAccessible(true);
		Object retry = ReflectiveAccess.newInstance(constructor, new Object[]{});
		java.lang.reflect.Method begin = VotingPluginProxy.class.getDeclaredMethod("beginMultiProxyForwarding",
				retryType, VoteTimeQueue.class, String.class, String.class, String.class, long.class,
				boolean.class, com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class);
		begin.setAccessible(true);

		assertFalse((Boolean) ReflectiveAccess.invoke(begin, votingPluginProxy, new Object[]{retry, null, "Player", "00000000-0000-0000-0000-000000000001", "Service", 100L, true, null}));
		verify(multiProxyHandler, never()).sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.any());
	}

	@Test
	void capabilityRecoveryBlockPreventsCreatingAMixedVersionAcknowledgementOutbox() throws Exception {
		Mockito.when(multiProxyHandler.isMultiProxyVoteCapabilityRecoveryBlocked()).thenReturn(true);
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		Class<?> retryType = Class.forName("com.bencodez.votingplugin.proxy.VotingPluginProxy$LiveVoteRetryState");
		java.lang.reflect.Constructor<?> constructor = retryType.getDeclaredConstructor();
		constructor.setAccessible(true);
		Object retry = ReflectiveAccess.newInstance(constructor, new Object[]{});
		java.lang.reflect.Method begin = VotingPluginProxy.class.getDeclaredMethod("beginMultiProxyForwarding",
				retryType, VoteTimeQueue.class, String.class, String.class, String.class, long.class,
				boolean.class, com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class);
		begin.setAccessible(true);

		assertFalse((Boolean) ReflectiveAccess.invoke(begin, spyProxy, new Object[]{retry, null, "Player", "00000000-0000-0000-0000-000000000001", "Service", 100L, true, null}));
		verify(multiProxyHandler, never()).announceMultiProxyVoteCapability();
		verify(multiProxyHandler, never()).sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.any());
		verify(voteCache, never()).addTimeVoteToCache(Mockito.any());
	}

	@Test
	void expiredCapableMultiProxyPeerStaysInDurableOutboxUntilRenewal() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.addTimeVoteToCache(Mockito.any())).thenAnswer(invocation -> {
			queue.add(invocation.getArgument(0));
			return true;
		});
		Mockito.when(voteCache.updateTimeVote(Mockito.any())).thenReturn(true);
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipients()).thenReturn(java.util.Collections.emptySet());
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipientsAwaitingCapabilityRenewal())
				.thenReturn(java.util.Set.of("Capable"));
		Mockito.when(multiProxyHandler.getConfiguredMultiProxyVoteRecipients())
				.thenReturn(new java.util.LinkedHashSet<>(java.util.Set.of("Capable")));
		Mockito.when(votingPluginProxy.getConfig().getProxyServerName()).thenReturn("Proxy1");
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		Class<?> retryType = Class.forName("com.bencodez.votingplugin.proxy.VotingPluginProxy$LiveVoteRetryState");
		java.lang.reflect.Constructor<?> constructor = retryType.getDeclaredConstructor();
		constructor.setAccessible(true);
		Object retry = ReflectiveAccess.newInstance(constructor, new Object[]{});
		java.util.UUID voteId = java.util.UUID.randomUUID();
		java.lang.reflect.Field retriesField = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retriesField.setAccessible(true);
		@SuppressWarnings("unchecked")
		java.util.Map<java.util.UUID, Object> retries =
				(java.util.Map<java.util.UUID, Object>) retriesField.get(spyProxy);
		retries.put(voteId, retry);
		java.lang.reflect.Method begin = VotingPluginProxy.class.getDeclaredMethod("beginMultiProxyForwarding",
				retryType, VoteTimeQueue.class, String.class, String.class, String.class, long.class,
				boolean.class, com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class);
		begin.setAccessible(true);

		assertFalse((Boolean) ReflectiveAccess.invoke(begin, spyProxy, new Object[]{retry, null, "Player", "00000000-0000-0000-0000-000000000001", "Service", 100L, true, null}));
		assertEquals(1, queue.size());
		assertEquals(java.util.Set.of("capable"), queue.element().getMultiProxyRecipients());
		assertTrue(queue.element().getMultiProxyLegacyPendingRecipients().isEmpty());
		verify(multiProxyHandler, Mockito.never()).sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.any());
	}

	@Test
	void deferredDurableMultiProxyLeaseRetrySchedulesThePersistedOutbox() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.addTimeVoteToCache(Mockito.any())).thenAnswer(invocation -> {
			queue.add(invocation.getArgument(0));
			return true;
		});
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipients()).thenReturn(java.util.Collections.emptySet());
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipientsAwaitingCapabilityRenewal())
				.thenReturn(java.util.Set.of("Capable"));
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipientsAwaitingCapabilityDiscovery())
				.thenReturn(java.util.Collections.emptySet());
		Mockito.when(multiProxyHandler.getConfiguredMultiProxyVoteRecipients())
				.thenReturn(new java.util.LinkedHashSet<>(java.util.Set.of("Capable")));
		Mockito.when(votingPluginProxy.getConfig().getProxyServerName()).thenReturn("Proxy1");
		java.util.concurrent.ScheduledExecutorService scheduler = Mockito
				.mock(java.util.concurrent.ScheduledExecutorService.class);
		votingPluginProxy.setSchedulerForTest(scheduler);
		VotingPluginProxyTestImpl proxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(proxy).getVoteCacheHandler();

		Class<?> retryType = Class.forName("com.bencodez.votingplugin.proxy.VotingPluginProxy$LiveVoteRetryState");
		java.lang.reflect.Constructor<?> constructor = retryType.getDeclaredConstructor();
		constructor.setAccessible(true);
		Object retry = ReflectiveAccess.newInstance(constructor, new Object[]{});
		java.util.UUID voteId = java.util.UUID.randomUUID();
		java.lang.reflect.Field retriesField = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retriesField.setAccessible(true);
		@SuppressWarnings("unchecked")
		java.util.Map<java.util.UUID, Object> retries =
				(java.util.Map<java.util.UUID, Object>) retriesField.get(proxy);
		retries.put(voteId, retry);
		java.lang.reflect.Method begin = VotingPluginProxy.class.getDeclaredMethod("beginMultiProxyForwarding",
				retryType, VoteTimeQueue.class, String.class, String.class, String.class, long.class,
				boolean.class, com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class);
		begin.setAccessible(true);

		assertFalse((Boolean) ReflectiveAccess.invoke(begin, proxy, new Object[]{retry, null, "Player", "00000000-0000-0000-0000-000000000001", "Service", 100L, true, null}));
		assertEquals(1, queue.size());
		verify(scheduler).schedule(Mockito.any(Runnable.class), Mockito.eq(5L),
				Mockito.eq(java.util.concurrent.TimeUnit.SECONDS));
	}

	@Test
	void persistedOutboxWaitsForFreshCapabilityLeaseAfterRestart() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		VoteTimeQueue outbox = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", true,
				"00000000-0000-0000-0000-000000000001");
		outbox.requireMultiProxyAcknowledgements("Proxy1", java.util.Set.of("Capable"));
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		queue.add(outbox);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		// A restart loses in-memory capability knowledge, but the durable outbox
		// still records that Capable requires acknowledgements. Do not publish the
		// reliable envelope until a new capability exchange restores its lease.
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipients())
				.thenReturn(java.util.Collections.emptySet(), java.util.Set.of("Capable"));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		spyProxy.processQueue();

		verify(multiProxyHandler).renewMultiProxyVoteCapabilityIfDue();
		verify(multiProxyHandler, Mockito.never()).sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.any());
		assertTrue(queue.contains(outbox));

		spyProxy.processQueue();

		verify(multiProxyHandler).sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.eq(java.util.Set.of("capable")));
		assertTrue(queue.contains(outbox));
	}

	@Test
	void deferredPersistedDurableOutboxSchedulesItsOwnLeaseRetry() throws Exception {
		VoteTimeQueue outbox = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", true,
				"00000000-0000-0000-0000-000000000001");
		outbox.requireMultiProxyAcknowledgements("Proxy1", java.util.Set.of("Capable"));
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipients()).thenReturn(java.util.Collections.emptySet());
		java.util.concurrent.ScheduledExecutorService scheduler = Mockito
				.mock(java.util.concurrent.ScheduledExecutorService.class);
		votingPluginProxy.setSchedulerForTest(scheduler);
		java.lang.reflect.Method retry = VotingPluginProxy.class.getDeclaredMethod("retryDurableMultiProxyOutbox",
				VoteTimeQueue.class);
		retry.setAccessible(true);

		assertFalse((Boolean) retry.invoke(votingPluginProxy, outbox));

		verify(multiProxyHandler).renewMultiProxyVoteCapabilityIfDue();
		verify(multiProxyHandler, Mockito.never()).sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.any());
		verify(scheduler).schedule(Mockito.any(Runnable.class), Mockito.eq(5L),
				Mockito.eq(java.util.concurrent.TimeUnit.SECONDS));
	}

	@Test
	void restartResumesDurableDiscoveryOutboxBeforePublishingIt() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		VoteTimeQueue outbox = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", true,
				"00000000-0000-0000-0000-000000000001");
		outbox.requireMultiProxyAcknowledgements("Proxy1", java.util.Collections.emptySet());
		outbox.setMultiProxyCapabilityDiscoveryPending(true);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		queue.add(outbox);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.updateTimeVote(Mockito.any())).thenReturn(true);
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipients()).thenReturn(java.util.Set.of("Capable"));
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipientsAwaitingCapabilityRenewal())
				.thenReturn(java.util.Collections.emptySet());
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipientsAwaitingCapabilityDiscovery())
				.thenReturn(java.util.Collections.emptySet());
		Mockito.when(multiProxyHandler.getConfiguredMultiProxyVoteRecipients())
				.thenReturn(new java.util.LinkedHashSet<>(java.util.Set.of("Capable")));
		Mockito.when(votingPluginProxy.getConfig().getProxyServerName()).thenReturn("Proxy1");
		VotingPluginProxyTestImpl proxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(proxy).getVoteCacheHandler();

		proxy.processQueue();

		assertFalse(outbox.isMultiProxyCapabilityDiscoveryPending());
		assertEquals(java.util.Set.of("capable"), outbox.getMultiProxyRecipients());
		verify(multiProxyHandler).sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.eq(java.util.Set.of("capable")));
		assertTrue(queue.contains(outbox));
	}

	@Test
	void completedAckOutboxKeepsFenceForAlreadyScheduledListenerRetry() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.UUID voteId = java.util.UUID.randomUUID();
		VoteTimeQueue outbox = new VoteTimeQueue(voteId, "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", true,
				"00000000-0000-0000-0000-000000000001");
		outbox.setMultiProxyForwardingRequired(true);
		outbox.setMultiProxyForwardingHandled(true);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		queue.add(outbox);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.removeTimeVote(outbox)).thenAnswer(invocation -> queue.remove(outbox));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Class<?> retryType = Class.forName("com.bencodez.votingplugin.proxy.VotingPluginProxy$LiveVoteRetryState");
		java.lang.reflect.Constructor<?> constructor = retryType.getDeclaredConstructor();
		constructor.setAccessible(true);
		Object retry = ReflectiveAccess.newInstance(constructor, new Object[]{});
		java.lang.reflect.Field retriesField = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retriesField.setAccessible(true);
		@SuppressWarnings("unchecked")
		java.util.Map<java.util.UUID, Object> retries =
				(java.util.Map<java.util.UUID, Object>) retriesField.get(spyProxy);
		retries.put(voteId, retry);

		spyProxy.processQueue();

		assertTrue(queue.isEmpty());
		assertTrue(retries.containsKey(voteId));
	}

	@Test
	void pendingAckOutboxDoesNotBlockLaterCompletedQueueRows() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		VoteTimeQueue pendingAck = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", true,
				"00000000-0000-0000-0000-000000000001");
		pendingAck.requireMultiProxyAcknowledgements("Proxy1", java.util.Set.of("Proxy2"));
		VoteTimeQueue completed = new VoteTimeQueue(java.util.UUID.randomUUID(), "Other", "Service", 101L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", true,
				"00000000-0000-0000-0000-000000000002");
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		queue.add(pendingAck);
		queue.add(completed);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.removeTimeVote(completed)).thenAnswer(invocation -> queue.remove(completed));
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipients()).thenReturn(java.util.Set.of("Proxy2"));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		spyProxy.processQueue();

		assertEquals(java.util.List.of(pendingAck), new java.util.ArrayList<>(queue));
		verify(multiProxyHandler).sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.eq(java.util.Set.of("proxy2")));
		verify(voteCache).removeTimeVote(completed);
	}

	@Test
	void retainedHttpRolloverRowWithPendingBroadcastIdsDoesNotStarveLaterQueueRows() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		VoteTimeQueue retained = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", true, "player-uuid",
				java.util.Map.of("Server1", "00000000-0000-0000-0000-000000000123"));
		VoteTimeQueue completed = new VoteTimeQueue(java.util.UUID.randomUUID(), "Other", "Service", 101L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", true);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		queue.add(retained);
		queue.add(completed);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.removeTimeVote(completed)).thenAnswer(invocation -> queue.remove(completed));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		spyProxy.processQueue();

		assertEquals(1, queue.size());
		assertEquals(java.util.List.of(retained), new java.util.ArrayList<>(queue));
		assertTrue(retained.hasPendingHttpBroadcastDeliveryIds());
		verify(voteCache, Mockito.never()).removeTimeVote(retained);
		verify(voteCache).removeTimeVote(completed);
	}

	@Test
	void completedAckOutboxWaitsForDurableFenceRetirementBeforeFinishing() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.UUID voteId = java.util.UUID.randomUUID();
		VoteTimeQueue outbox = new VoteTimeQueue(voteId, "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", true,
				"00000000-0000-0000-0000-000000000001");
		outbox.requireMultiProxyAcknowledgements("Proxy1", java.util.Set.of("Proxy2"));
		assertTrue(outbox.acknowledgeMultiProxyRecipient("Proxy2"));
		Mockito.when(voteCache.updateTimeVote(outbox)).thenReturn(true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Class<?> retryType = Class.forName("com.bencodez.votingplugin.proxy.VotingPluginProxy$LiveVoteRetryState");
		java.lang.reflect.Constructor<?> retryConstructor = retryType.getDeclaredConstructor();
		retryConstructor.setAccessible(true);
		Object retry = ReflectiveAccess.newInstance(retryConstructor, new Object[]{});
		java.lang.reflect.Method finish = VotingPluginProxy.class.getDeclaredMethod("finishMultiProxyRetirement",
				retryType, VoteTimeQueue.class);
		finish.setAccessible(true);

		assertFalse((Boolean) ReflectiveAccess.invoke(finish, spyProxy, new Object[]{retry, outbox}));
		assertFalse(outbox.isMultiProxyForwardingHandled());
		verify(multiProxyHandler).requestMultiProxyVoteRetirement(voteId, "Proxy1", "proxy2");

		assertTrue(outbox.acknowledgeMultiProxyRetirement("Proxy2"));
		assertTrue((Boolean) ReflectiveAccess.invoke(finish, spyProxy, new Object[]{retry, outbox}));
		assertTrue(outbox.isMultiProxyForwardingHandled());
		verify(voteCache).updateTimeVote(outbox);
	}

	@Test
	void completedAckOutboxPersistsAckProgressBeforeRequestingRetirement() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.UUID voteId = java.util.UUID.randomUUID();
		VoteTimeQueue outbox = new VoteTimeQueue(voteId, "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", true,
				"00000000-0000-0000-0000-000000000001");
		outbox.requireMultiProxyAcknowledgements("Proxy1", java.util.Set.of("Proxy2"));
		assertTrue(outbox.acknowledgeMultiProxyRecipient("Proxy2"));
		outbox.setDeliveryStateDirty(true);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		queue.add(outbox);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.updateTimeVote(outbox)).thenReturn(false);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		spyProxy.processQueue();

		verify(voteCache).updateTimeVote(outbox);
		verify(multiProxyHandler, never()).requestMultiProxyVoteRetirement(Mockito.any(), Mockito.anyString(),
				Mockito.anyString());
	}

	@Test
	void receiverKeepsCompletionFenceUntilItsProcessedQueueRowIsRemoved() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.UUID voteId = java.util.UUID.randomUUID();
		VoteTimeQueue received = new VoteTimeQueue(voteId, "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", true,
				"00000000-0000-0000-0000-000000000001");
		received.setMultiProxyOrigin("Primary");
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		queue.add(received);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.removeTimeVote(received)).thenReturn(false, true);
		Mockito.when(voteCache.removeMultiProxyVoteCompletion(voteId)).thenReturn(true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		java.lang.reflect.Method retire = VotingPluginProxy.class.getDeclaredMethod(
				"handleMultiProxyVoteRetirementRequest", java.util.UUID.class, String.class);
		retire.setAccessible(true);

		ReflectiveAccess.invoke(retire, spyProxy, new Object[]{voteId, "Primary"});
		verify(voteCache, never()).removeMultiProxyVoteCompletion(voteId);
		verify(multiProxyHandler, never()).acknowledgeMultiProxyVoteRetirement(voteId, "Primary");

		ReflectiveAccess.invoke(retire, spyProxy, new Object[]{voteId, "Primary"});
		verify(voteCache).removeMultiProxyVoteCompletion(voteId);
		verify(multiProxyHandler).acknowledgeMultiProxyVoteRetirement(voteId, "Primary");
	}

	@Test
	void finalShutdownFencesQueuedVoteBeforeClearingLiveRetry() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		VoteTimeQueue queued = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", false,
				"00000000-0000-0000-0000-000000000001");
		queue.add(queued);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(false, true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.retainOnlineVoteForPersistenceRetry(Mockito.anyString(), Mockito.any()))
				.thenReturn(true);
		Mockito.when(voteCache.retainServerVoteForPersistenceRetry(Mockito.anyString(), Mockito.any()))
				.thenReturn(true);
		Mockito.when(voteCache.retryPendingVotePersistence()).thenReturn(true);
		Mockito.when(voteCache.updateTimeVote(queued)).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		java.lang.reflect.Field decider = VotingPluginProxy.class.getDeclaredField("proxyBroadcastDecider");
		decider.setAccessible(true);
		ReflectiveAccess.set(decider, spyProxy, new ProxyBroadcastDecider(spyProxy::getConfig, spyProxy::getAllAvailableServers,
				server -> true, server -> false));

		spyProxy.processQueue();
		assertFalse(queued.isProcessed());
		spyProxy.onDisable(false);

		assertTrue(queued.isProcessed());
		verify(voteCache).updateTimeVote(queued);
		verify(spyProxy).addVoteParty();
	}

	@Test
	void finalShutdownRetainsUnacknowledgedMultiProxyForwardingForRetry() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		VoteTimeQueue queued = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", false,
				"00000000-0000-0000-0000-000000000001");
		queue.add(queued);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.retryPendingVotePersistence()).thenReturn(true);
		// The forwarding fence must be durable before later completion persistence
		// fails, so shutdown can retry the completion without publishing again.
		Mockito.when(voteCache.updateTimeVote(queued)).thenReturn(true, false);
		Mockito.when(voteCache.removeTimeVote(queued)).thenReturn(false);
		Mockito.when(voteCache.markTimeVoteCompletedDurably(queued)).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getMultiProxySupport()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getMultiProxyOneGlobalReward()).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getProxyServerName()).thenReturn("Proxy1");
		Mockito.when(votingPluginProxy.getConfig().getWaitUntilVoteDelaySites()).thenReturn(java.util.List.of("Site"));
		Mockito.when(votingPluginProxy.getConfig().getWaitUntilVoteDelayService("Site")).thenReturn("Service");
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipients()).thenReturn(java.util.Set.of("Proxy2"));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		Mockito.doReturn(true).when(spyProxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(),
				Mockito.anyString(), Mockito.any(), Mockito.anyBoolean());
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any()))
				.thenReturn(new java.util.ArrayList<>());
		java.lang.reflect.Field decider = VotingPluginProxy.class.getDeclaredField("proxyBroadcastDecider");
		decider.setAccessible(true);
		ReflectiveAccess.set(decider, spyProxy, new ProxyBroadcastDecider(spyProxy::getConfig, spyProxy::getAllAvailableServers,
				server -> true, server -> false));

		spyProxy.processQueue();
		assertTrue(queued.isProcessed());
		// A fire-and-forget transport invocation is not a receiver completion ACK.
		assertFalse(queued.isMultiProxyForwardingHandled());
		spyProxy.onDisable(false);

		verify(multiProxyHandler, Mockito.atLeastOnce()).sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.any());
	}

	@Test
	void reconstructedQueuedVoteRetainsUnacknowledgedMultiProxyDeliveryState() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		VoteTimeQueue queued = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", false,
				"00000000-0000-0000-0000-000000000001");
		queue.add(queued);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateTimeVote(Mockito.any())).thenReturn(true, false, true);
		Mockito.when(multiProxyHandler.sendMultiProxyEnvelopeAccepted(Mockito.any(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.removeTimeVote(queued)).thenReturn(false);
		Mockito.when(voteCache.markTimeVoteCompletedDurably(queued)).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getMultiProxySupport()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getMultiProxyOneGlobalReward()).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getProxyServerName()).thenReturn("Proxy1");
		Mockito.when(votingPluginProxy.getConfig().getWaitUntilVoteDelaySites()).thenReturn(java.util.List.of("Site"));
		Mockito.when(votingPluginProxy.getConfig().getWaitUntilVoteDelayService("Site")).thenReturn("Service");
		Mockito.when(multiProxyHandler.getMultiProxyVoteRecipients()).thenReturn(java.util.Set.of("Proxy2"));
		Mockito.when(multiProxyHandler.getConfiguredMultiProxyVoteRecipients())
				.thenReturn(new java.util.LinkedHashSet<>(java.util.Set.of("Proxy2", "ProxyLegacy")));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		Mockito.doReturn(true).when(spyProxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(),
				Mockito.anyString(), Mockito.any(), Mockito.anyBoolean());
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenReturn(new java.util.ArrayList<>());
		java.lang.reflect.Field decider = VotingPluginProxy.class.getDeclaredField("proxyBroadcastDecider");
		decider.setAccessible(true);
		ReflectiveAccess.set(decider, spyProxy, new ProxyBroadcastDecider(spyProxy::getConfig, spyProxy::getAllAvailableServers,
				server -> true, server -> false));

		spyProxy.processQueue();
		assertFalse(queued.isMultiProxyForwardingHandled());
		assertTrue(queued.isDelayValidationKnown());
		assertTrue(queued.isDelayValidated());
		VoteTimeQueue restored = new VoteTimeQueue(queued.getVoteId(), queued.getName(), queued.getService(),
				queued.getTime(), queued.isProxyBroadcastHandled(), queued.getBroadcastTargets(),
				queued.getBroadcastForwardedServers(), queued.getTotals(), queued.isProcessed(),
				queued.isMultiProxyForwardingHandled(), queued.getUuid(), queued.getHttpBroadcastDeliveryIds());
		restored.setMultiProxyForwardingRequired(queued.isMultiProxyForwardingRequired());
		restored.setRealVote(queued.isRealVote());
		restored.setMultiProxyOrigin(queued.getMultiProxyOrigin());
		restored.setMultiProxyRecipients(queued.getMultiProxyRecipients());
		restored.setMultiProxyAcknowledgedServers(queued.getMultiProxyAcknowledgedServers());
		restored.setDelayValidated(queued.isDelayValidated());
		// The failed pre-publication update means no legacy copy was sent and durable
		// storage still contains the pending recipient for restart recovery.
		restored.setMultiProxyLegacyPendingRecipients(java.util.Set.of("ProxyLegacy"));
		queue.clear();
		queue.add(restored);
		java.lang.reflect.Field retries = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retries.setAccessible(true);
		((java.util.Map<?, ?>) retries.get(spyProxy)).clear();

		spyProxy.processQueue();

		@SuppressWarnings({ "rawtypes", "unchecked" })
		org.mockito.ArgumentCaptor<java.util.Collection<String>> recipients =
				(org.mockito.ArgumentCaptor) org.mockito.ArgumentCaptor.forClass(java.util.Collection.class);
		verify(multiProxyHandler, Mockito.times(2)).sendMultiProxyEnvelopeAccepted(Mockito.any(), recipients.capture());
		assertEquals(1, recipients.getAllValues().stream()
				.filter(value -> new java.util.HashSet<>(value).equals(java.util.Set.of("ProxyLegacy"))).count());
		assertEquals(1, recipients.getAllValues().stream()
				.filter(value -> new java.util.HashSet<>(value).equals(java.util.Set.of("proxy2"))).count());
		@SuppressWarnings({ "rawtypes", "unchecked" })
		org.mockito.ArgumentCaptor<JsonEnvelope> envelopes =
				(org.mockito.ArgumentCaptor) org.mockito.ArgumentCaptor.forClass(JsonEnvelope.class);
		verify(multiProxyHandler, Mockito.times(2)).sendMultiProxyEnvelopeAccepted(envelopes.capture(), Mockito.any());
		JsonEnvelope reliable = envelopes.getAllValues().stream()
				.filter(value -> value.getFields().containsKey(VotingPluginWire.K_MULTI_PROXY_ORIGIN))
				.findFirst().orElseThrow();
		assertTrue(VotingPluginWire.readVote(reliable).delayValidated);
		assertTrue(VotingPluginWire.readVote(reliable).delayValidationKnown);
	}

	@Test
	void primaryProxyForwardsUnmatchedDelayRuleAsUnknown() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		VoteTimeQueue queued = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "UnconfiguredService", 100L,
				false, java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", false,
				"00000000-0000-0000-0000-000000000001");
		queue.add(queued);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateTimeVote(Mockito.any())).thenReturn(true);
		Mockito.when(multiProxyHandler.getConfiguredMultiProxyVoteRecipients())
				.thenReturn(new java.util.LinkedHashSet<>(java.util.Set.of("Replica")));
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getMultiProxySupport()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getMultiProxyOneGlobalReward()).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getProxyServerName()).thenReturn("Proxy1");
		Mockito.when(votingPluginProxy.getConfig().getWaitUntilVoteDelaySites())
				.thenReturn(java.util.Collections.emptyList());
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenReturn(new java.util.ArrayList<>());
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		java.lang.reflect.Field decider = VotingPluginProxy.class.getDeclaredField("proxyBroadcastDecider");
		decider.setAccessible(true);
		ReflectiveAccess.set(decider, spyProxy, new ProxyBroadcastDecider(spyProxy::getConfig, spyProxy::getAllAvailableServers,
				server -> true, server -> false));

		spyProxy.processQueue();

		org.mockito.ArgumentCaptor<JsonEnvelope> forwarded = org.mockito.ArgumentCaptor.forClass(JsonEnvelope.class);
		verify(multiProxyHandler).sendMultiProxyEnvelopeAccepted(forwarded.capture(), Mockito.any());
		assertFalse(forwarded.getValue().getFields().containsKey(VotingPluginWire.K_DELAY_VALIDATED));
		assertFalse(queued.isDelayValidationKnown());
	}

	@Test
	void cachedVoteWithoutPersistedDelayDecisionIsNotMarkedAsPreviouslyValidated() throws Exception {
		OfflineBungeeVote cached = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player",
				"00000000-0000-0000-0000-000000000001", "Service", 100L, true, "");
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		java.lang.reflect.Method envelopeMethod = VotingPluginProxy.class.getDeclaredMethod("cachedVoteEnvelope",
				OfflineBungeeVote.class, boolean.class, boolean.class, int.class, int.class);
		envelopeMethod.setAccessible(true);

		JsonEnvelope envelope = (JsonEnvelope) ReflectiveAccess.invoke(envelopeMethod, votingPluginProxy, new Object[]{cached, true, false, 1, 1});
		VotingPluginWire.Vote vote = VotingPluginWire.readVote(envelope);

		assertTrue(vote.queuedDeliveryKnown);
		assertFalse(vote.queuedDelivery);
		assertFalse(vote.delayValidationKnown);
	}

	@Test
	void legacyCachedVoteRetainsTimestampCompatibilityFallback() throws Exception {
		OfflineBungeeVote cached = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player",
				"00000000-0000-0000-0000-000000000001", "Service", 100L, true, "");
		cached.clearDelayValidation();
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		java.lang.reflect.Method envelopeMethod = VotingPluginProxy.class.getDeclaredMethod("cachedVoteEnvelope",
				OfflineBungeeVote.class, boolean.class, boolean.class, int.class, int.class);
		envelopeMethod.setAccessible(true);

		VotingPluginWire.Vote vote = VotingPluginWire.readVote((JsonEnvelope) ReflectiveAccess.invoke(envelopeMethod, votingPluginProxy, new Object[]{cached, true, false, 1, 1}));

		assertFalse(vote.queuedDeliveryKnown);
		assertFalse(vote.delayValidationKnown);
	}

	@Test
	void receivedMultiProxyValidationReachesBackendEnvelopeOnNonPrimaryProxy() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(voteCache.markMultiProxyVoteCompletedDurably(Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(new java.util.concurrent.ConcurrentLinkedQueue<>());
		Mockito.when(votingPluginProxy.getConfig().getMultiProxySupport()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(false);
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		spyProxy.setGlobalMessageProxyHandlerForTest(
				new com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler() {
					@Override
					public void sendMessage(String server, int delay, JsonEnvelope envelope) { }
				});
		java.lang.reflect.Method receive = VotingPluginProxy.class.getDeclaredMethod("receiveMultiProxyVote",
				String.class, String.class, boolean.class, boolean.class, long.class,
				com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class, String.class, java.util.UUID.class,
				String.class, boolean.class, boolean.class);
		receive.setAccessible(true);

		ReflectiveAccess.invoke(receive, spyProxy, new Object[]{"Player", "Service", true, false, 100L, null, "00000000-0000-0000-0000-000000000001", java.util.UUID.randomUUID(), "Primary", true, true});

		VotingPluginWire.Vote forwarded = VotingPluginWire.readVote(spyProxy.getLastVoteEnvelope());
		assertTrue(forwarded.delayValidationKnown);
		assertTrue(forwarded.delayValidated);
	}

	@Test
	void legacyMultiProxyVoteKeepsUnknownDelayValidationOnNonPrimaryProxy() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(voteCache.markMultiProxyVoteCompletedDurably(Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(new java.util.concurrent.ConcurrentLinkedQueue<>());
		Mockito.when(votingPluginProxy.getConfig().getMultiProxySupport()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(false);
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		spyProxy.setGlobalMessageProxyHandlerForTest(
				new com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler() {
					@Override
					public void sendMessage(String server, int delay, JsonEnvelope envelope) { }
				});
		java.lang.reflect.Method receive = VotingPluginProxy.class.getDeclaredMethod("receiveMultiProxyVote",
				String.class, String.class, boolean.class, boolean.class, long.class,
				com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class, String.class, java.util.UUID.class,
				String.class, boolean.class, boolean.class);
		receive.setAccessible(true);

		ReflectiveAccess.invoke(receive, spyProxy, new Object[]{"Player", "Service", true, false, 100L, null, "00000000-0000-0000-0000-000000000001", java.util.UUID.randomUUID(), "Legacy", false, false});

		VotingPluginWire.Vote forwarded = VotingPluginWire.readVote(spyProxy.getLastVoteEnvelope());
		assertFalse(forwarded.delayValidationKnown);
		assertFalse(spyProxy.getLastVoteEnvelope().getFields().containsKey(VotingPluginWire.K_DELAY_VALIDATED));
	}

	@Test
	void legacyMultiProxyVoteKeepsUnknownDelayValidationInOfflineCache() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(voteCache.markMultiProxyVoteCompletedDurably(Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(new java.util.concurrent.ConcurrentLinkedQueue<>());
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getMultiProxySupport()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(false);
		votingPluginProxy.setPlayerOnline(false);
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		spyProxy.setGlobalMessageProxyHandlerForTest(
				new com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler() {
					@Override
					public void sendMessage(String server, int delay, JsonEnvelope envelope) { }
				});
		java.lang.reflect.Method receive = VotingPluginProxy.class.getDeclaredMethod("receiveMultiProxyVote",
				String.class, String.class, boolean.class, boolean.class, long.class,
				com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class, String.class, java.util.UUID.class,
				String.class, boolean.class, boolean.class);
		receive.setAccessible(true);

		ReflectiveAccess.invoke(receive, spyProxy, new Object[]{"Player", "Service", true, false, 100L, null, "00000000-0000-0000-0000-000000000001", java.util.UUID.randomUUID(), "Legacy", false, false});

		org.mockito.ArgumentCaptor<OfflineBungeeVote> cached =
				org.mockito.ArgumentCaptor.forClass(OfflineBungeeVote.class);
		verify(voteCache).addOnlineVoteDurably(Mockito.anyString(), cached.capture());
		assertFalse(cached.getValue().isDelayValidationKnown());
	}

	@Test
	void forwardedMultiProxyVoteRetriesWithStableWireIdWithoutRepeatingPartySideEffect() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(false, true);
		Mockito.when(voteCache.retainServerVoteForPersistenceRetry(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.markMultiProxyVoteCompletedDurably(Mockito.any())).thenReturn(true);
		java.util.concurrent.ScheduledExecutorService scheduler = Mockito
				.mock(java.util.concurrent.ScheduledExecutorService.class);
		Mockito.when(scheduler.isShutdown()).thenReturn(false);
		votingPluginProxy.setSchedulerForTest(scheduler);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		java.util.UUID voteId = java.util.UUID.randomUUID();
		java.lang.reflect.Method receive = VotingPluginProxy.class.getDeclaredMethod("receiveMultiProxyVote",
				String.class, String.class, boolean.class, boolean.class, long.class,
				com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class, String.class, java.util.UUID.class);
		receive.setAccessible(true);

		ReflectiveAccess.invoke(receive, spyProxy, new Object[]{"Player", "Service", true, false, 100L, null, "00000000-0000-0000-0000-000000000001", voteId});
		org.mockito.ArgumentCaptor<Runnable> scheduled = org.mockito.ArgumentCaptor.forClass(Runnable.class);
		verify(scheduler, Mockito.atLeastOnce()).schedule(scheduled.capture(), Mockito.anyLong(),
				Mockito.any(java.util.concurrent.TimeUnit.class));
		Runnable voteRetry = scheduled.getAllValues().stream()
				.filter(task -> task.getClass().getName().contains("MultiProxyVoteRetry"))
				.findFirst().orElseThrow(() -> new AssertionError("scheduled tasks: "
						+ scheduled.getAllValues().stream().map(task -> task.getClass().getName()).toList()));
		voteRetry.run();
		// A duplicate socket/Redis delivery of the completed envelope is ignored.
		ReflectiveAccess.invoke(receive, spyProxy, new Object[]{"Player", "Service", true, false, 100L, null, "00000000-0000-0000-0000-000000000001", voteId});

		verify(spyProxy).addVoteParty();
		java.lang.reflect.Field retries = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retries.setAccessible(true);
		assertTrue(((java.util.Map<?, ?>) retries.get(spyProxy)).isEmpty());
	}

	@Test
	void forwardedMultiProxyVoteRetriesCompletionRecordWithoutRepeatingVoteSideEffects() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.tryRemoveOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.markMultiProxyVoteCompletedDurably(Mockito.any())).thenReturn(false, true);
		java.util.concurrent.ScheduledExecutorService scheduler = Mockito
				.mock(java.util.concurrent.ScheduledExecutorService.class);
		Mockito.when(scheduler.isShutdown()).thenReturn(false);
		votingPluginProxy.setSchedulerForTest(scheduler);
		votingPluginProxy.setAvailableServers();
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		java.util.UUID voteId = java.util.UUID.randomUUID();
		java.lang.reflect.Method receive = VotingPluginProxy.class.getDeclaredMethod("receiveMultiProxyVote",
				String.class, String.class, boolean.class, boolean.class, long.class,
				com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class, String.class, java.util.UUID.class);
		receive.setAccessible(true);

		ReflectiveAccess.invoke(receive, spyProxy, new Object[]{"Player", "Service", true, false, 100L, null, "00000000-0000-0000-0000-000000000001", voteId});
		org.mockito.ArgumentCaptor<Runnable> scheduled = org.mockito.ArgumentCaptor.forClass(Runnable.class);
		verify(scheduler).schedule(scheduled.capture(), Mockito.anyLong(),
				Mockito.any(java.util.concurrent.TimeUnit.class));
		scheduled.getValue().run();

		verify(spyProxy).addVoteParty();
		verify(voteCache, Mockito.times(2)).markMultiProxyVoteCompletedDurably(voteId);
		java.lang.reflect.Field retries = VotingPluginProxy.class.getDeclaredField("multiProxyVoteRetries");
		retries.setAccessible(true);
		assertTrue(((java.util.Map<?, ?>) retries.get(spyProxy)).isEmpty());
	}

	@Test
	void restartedReceiverSkipsDurablyCompletedMultiProxyVote() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.UUID voteId = java.util.UUID.randomUUID();
		Mockito.when(voteCache.hasMultiProxyVoteCompletion(voteId)).thenReturn(true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		java.lang.reflect.Method receive = VotingPluginProxy.class.getDeclaredMethod("receiveMultiProxyVote",
				String.class, String.class, boolean.class, boolean.class, long.class,
				com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class, String.class, java.util.UUID.class);
		receive.setAccessible(true);

		ReflectiveAccess.invoke(receive, spyProxy, new Object[]{"Player", "Service", true, false, 100L, null, "00000000-0000-0000-0000-000000000001", voteId});

		verify(spyProxy, never()).addVoteParty();
	}

	@Test
	void overflowForwardedVoteIsSpilledToDurableReplayQueueInsteadOfDropped() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.addTimeVoteToCache(Mockito.any())).thenAnswer(invocation -> {
			queue.add(invocation.getArgument(0));
			return true;
		});
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		java.lang.reflect.Field retries = VotingPluginProxy.class.getDeclaredField("multiProxyVoteRetries");
		retries.setAccessible(true);
		@SuppressWarnings("unchecked")
		java.util.Map<java.util.UUID, Object> retryMap = (java.util.Map<java.util.UUID, Object>) retries.get(spyProxy);
		for (int i = 0; i < 1024; i++) retryMap.put(java.util.UUID.randomUUID(), null);
		java.util.UUID voteId = java.util.UUID.randomUUID();
		java.lang.reflect.Method receive = VotingPluginProxy.class.getDeclaredMethod("receiveMultiProxyVote",
				String.class, String.class, boolean.class, boolean.class, long.class,
				com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class, String.class, java.util.UUID.class);
		receive.setAccessible(true);

		ReflectiveAccess.invoke(receive, spyProxy, new Object[]{"Player", "Service", false, true, 100L, null, "00000000-0000-0000-0000-000000000001", voteId});

		assertEquals(1, queue.size());
		assertEquals(voteId, queue.element().getVoteId());
		assertEquals(0, com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.parseStorage(queue.element().getTotals()).getAllTimeTotal());
		assertEquals(100L, queue.element().getCanonicalOccurrenceTime());
		assertFalse(queue.element().isRealVote());
		assertEquals(1024, retryMap.size());
	}

	@Test
	void acceptedPlatformVoteRetainsStableIdentityInExistingDurableQueue() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.addTimeVoteToCache(Mockito.any())).thenAnswer(invocation -> {
			queue.add(invocation.getArgument(0));
			return true;
		});
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		java.util.UUID voteId = java.util.UUID.randomUUID();
		PendingIncomingVote pending = new PendingIncomingVote(voteId, "Player", "Service", 1234L);

		assertTrue(spyProxy.retainIncomingVoteForRestart(pending));
		assertTrue(spyProxy.retainIncomingVoteForRestart(pending));

		assertEquals(1, queue.size());
		VoteTimeQueue retained = queue.element();
		assertEquals(voteId, retained.getVoteId());
		assertEquals("Player", retained.getName());
		assertEquals("Service", retained.getService());
		assertEquals(1234L, retained.getTime());
		assertEquals(1234L, retained.getCanonicalOccurrenceTime());
		assertFalse(retained.isTotalsApplied());
		assertFalse(retained.isVotePartyApplied());
		verify(voteCache, Mockito.never()).updateTimeVote(Mockito.any());
		verify(voteCache, Mockito.times(1)).addTimeVoteToCache(Mockito.any());
	}

	@Test
	void retainedListenerVoteSchedulesReplayWhenGlobalDataIsDisabled() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.addTimeVoteToCache(Mockito.any())).thenAnswer(invocation -> {
			queue.add(invocation.getArgument(0));
			return true;
		});
		java.util.concurrent.ScheduledExecutorService scheduler =
				Mockito.mock(java.util.concurrent.ScheduledExecutorService.class);
		votingPluginProxy.setSchedulerForTest(scheduler);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.when(spyProxy.getConfig().getGlobalDataEnabled()).thenReturn(false);
		PendingIncomingVote pending = new PendingIncomingVote(java.util.UUID.randomUUID(), "Player", "Service", 1234L);

		assertTrue(spyProxy.retainIncomingVoteForRestart(pending));
		assertTrue(spyProxy.scheduleQueuedVoteReplay());

		verify(scheduler).schedule(Mockito.any(Runnable.class), Mockito.eq(0L),
				Mockito.eq(java.util.concurrent.TimeUnit.SECONDS));
	}

	@Test
	void finalShutdownSettlesConsumedForwardedVoteBeforeDroppingRetryState() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(false, true);
		Mockito.when(voteCache.retainServerVoteForPersistenceRetry(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.retryPendingVotePersistence()).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.markMultiProxyVoteCompletedDurably(Mockito.any())).thenReturn(true);
		votingPluginProxy.setSchedulerForTest(null);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		java.util.UUID voteId = java.util.UUID.randomUUID();
		java.lang.reflect.Method receive = VotingPluginProxy.class.getDeclaredMethod("receiveMultiProxyVote",
				String.class, String.class, boolean.class, boolean.class, long.class,
				com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class, String.class, java.util.UUID.class);
		receive.setAccessible(true);

		ReflectiveAccess.invoke(receive, spyProxy, new Object[]{"Player", "Service", true, false, 100L, null, "00000000-0000-0000-0000-000000000001", voteId});
		spyProxy.onDisable(false);

		verify(spyProxy).addVoteParty();
		java.lang.reflect.Field retries = VotingPluginProxy.class.getDeclaredField("multiProxyVoteRetries");
		retries.setAccessible(true);
		assertTrue(((java.util.Map<?, ?>) retries.get(spyProxy)).isEmpty());
	}

	@Test
	void finalShutdownRetainsForwardedFenceWhenCompletionCannotBePersisted() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.addTimeVoteToCache(Mockito.any())).thenAnswer(invocation -> {
			queue.add(invocation.getArgument(0));
			return true;
		});
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.markMultiProxyVoteCompletedDurably(Mockito.any())).thenReturn(false);
		votingPluginProxy.setSchedulerForTest(null);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		java.util.UUID voteId = java.util.UUID.randomUUID();
		java.lang.reflect.Method receive = VotingPluginProxy.class.getDeclaredMethod("receiveMultiProxyVote",
				String.class, String.class, boolean.class, boolean.class, long.class,
				com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class, String.class, java.util.UUID.class);
		receive.setAccessible(true);

		ReflectiveAccess.invoke(receive, spyProxy, new Object[]{"Player", "Service", true, false, 100L, null, "00000000-0000-0000-0000-000000000001", voteId});
		spyProxy.onDisable(false);

		java.lang.reflect.Field retries = VotingPluginProxy.class.getDeclaredField("multiProxyVoteRetries");
		retries.setAccessible(true);
		assertTrue(((java.util.Map<?, ?>) retries.get(spyProxy)).isEmpty());
		assertEquals(1, queue.size());
		assertTrue(queue.element().isProcessed());
		assertTrue(queue.element().isMultiProxyCompletionPending());
		assertEquals(voteId, queue.element().getVoteId());
		java.lang.reflect.Field enabled = VotingPluginProxy.class.getDeclaredField("enabled");
		enabled.setAccessible(true);
		assertFalse(enabled.getBoolean(spyProxy));
		verify(multiProxyHandler).close();
	}

	@Test
	void persistedForwardedCompletionWaitsForTombstoneWithoutRepeatingVoteEffects() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		java.util.UUID voteId = java.util.UUID.randomUUID();
		VoteTimeQueue completion = new VoteTimeQueue(voteId, "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", true,
				"00000000-0000-0000-0000-000000000001");
		completion.setMultiProxyOrigin("Primary");
		completion.setMultiProxyCompletionPending(true);
		queue.add(completion);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.hasMultiProxyVoteCompletion(voteId)).thenReturn(false);
		Mockito.when(voteCache.markMultiProxyVoteCompletedDurably(voteId)).thenReturn(true);
		Mockito.when(voteCache.removeTimeVote(completion)).thenAnswer(invocation -> queue.remove(completion));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		spyProxy.processQueue();

		assertTrue(queue.isEmpty());
		verify(spyProxy, never()).addVoteParty();
		verify(multiProxyHandler).acknowledgeMultiProxyVote(voteId, "Primary");
	}

	@Test
	void failedReceiverCompletionWriteResumesWithoutRepeatingVoteEffects() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		java.util.UUID voteId = java.util.UUID.randomUUID();
		VoteTimeQueue received = new VoteTimeQueue(voteId, "Player", "Service", 100L, false,
				java.util.Collections.emptySet(), java.util.Collections.emptySet(), "", false,
				"00000000-0000-0000-0000-000000000001");
		received.setMultiProxyOrigin("Primary");
		queue.add(received);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.updateTimeVote(received)).thenReturn(true);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.tryRemoveOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.hasMultiProxyVoteCompletion(voteId)).thenReturn(false);
		Mockito.when(voteCache.markMultiProxyVoteCompletedDurably(voteId)).thenReturn(false, true);
		Mockito.when(voteCache.removeTimeVote(received)).thenAnswer(invocation -> queue.remove(received));
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		java.lang.reflect.Field decider = VotingPluginProxy.class.getDeclaredField("proxyBroadcastDecider");
		decider.setAccessible(true);
		ReflectiveAccess.set(decider, spyProxy, new ProxyBroadcastDecider(spyProxy::getConfig, spyProxy::getAllAvailableServers,
				server -> true, server -> false));
		Mockito.doNothing().when(spyProxy).addVoteParty();
		Mockito.doReturn(true).when(spyProxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(),
				Mockito.anyString(), Mockito.any(), Mockito.anyBoolean());
		Mockito.when(proxyMySQL.containsKeyQuery(Mockito.anyString())).thenReturn(true);
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenReturn(new java.util.ArrayList<>());
		spyProxy.setAvailableServers();

		spyProxy.processQueue();

		assertTrue(received.isProcessed());
		assertTrue(received.isMultiProxyCompletionPending());
		assertEquals(1, queue.size());
		verify(spyProxy).addVoteParty();

		spyProxy.processQueue();

		assertTrue(queue.isEmpty());
		verify(spyProxy).addVoteParty();
		verify(multiProxyHandler).acknowledgeMultiProxyVote(voteId, "Primary");
	}

	@Test
	void managedTotalsRecordTheOrderVotesWereCountedNotTheirVoteTime() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(new java.util.concurrent.ConcurrentLinkedQueue<>());
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doReturn(true).when(spyProxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(),
				Mockito.anyString(), Mockito.any(), Mockito.anyBoolean());
		Mockito.doNothing().when(spyProxy).addVoteParty();
		Mockito.when(proxyMySQL.containsKeyQuery(Mockito.anyString())).thenReturn(true);
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenReturn(new java.util.ArrayList<>());
		spyProxy.setAvailableServers("Server1");

		// Counting succeeds and delivery cannot be made durable, so both votes keep their totals for retry.
		java.lang.reflect.Field retries = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retries.setAccessible(true);
		var revisions = new java.util.ArrayList<Long>();
		for (long occurredAt : new long[] {2_000L, 1_000L}) {
			java.util.UUID voteId = java.util.UUID.randomUUID();
			assertThrows(VotingPluginProxy.VoteRetryException.class, () -> spyProxy.vote("Player", "Service", true, false,
					0L, null, "00000000-0000-0000-0000-000000000001", voteId, occurredAt));
			Object retry = ((java.util.Map<?, ?>) retries.get(spyProxy)).get(voteId);
			java.lang.reflect.Field totals = retry.getClass().getDeclaredField("totals");
			totals.setAccessible(true);
			revisions.add(((com.bencodez.votingplugin.proxy.VoteTotalsSnapshot) totals.get(retry)).getCommitRevision());
		}

		assertTrue(revisions.get(0) > 0);
		assertTrue(revisions.get(1) > revisions.get(0), "the vote counted last must carry the later revision");
	}

	@Test
	void runtimeReplacementRejectsForwardedRetryBeforeLiveVoteStateExists() throws Exception {
		votingPluginProxy.setProxyMySQL(null);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		java.lang.reflect.Method receive = VotingPluginProxy.class.getDeclaredMethod("receiveMultiProxyVote",
				String.class, String.class, boolean.class, boolean.class, long.class,
				com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class, String.class, java.util.UUID.class);
		receive.setAccessible(true);

		ReflectiveAccess.invoke(receive, spyProxy, new Object[]{"Player", "Service", true, false, 100L, null, "00000000-0000-0000-0000-000000000001", java.util.UUID.randomUUID()});

		java.lang.reflect.Field liveRetries = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		liveRetries.setAccessible(true);
		assertTrue(((java.util.Map<?, ?>) liveRetries.get(spyProxy)).isEmpty());
		assertThrows(IllegalStateException.class, spyProxy::prepareForRuntimeReplacement);
	}

	@Test
	void preparedRuntimeDoesNotStartAReplacementWindowVote() throws Exception {
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doNothing().when(spyProxy).addVoteParty();

		spyProxy.prepareForRuntimeReplacement();

		assertThrows(VotingPluginProxy.VoteRetryException.class,
				() -> spyProxy.vote("Player", "Service", true, false, 100L, null,
						"00000000-0000-0000-0000-000000000001", java.util.UUID.randomUUID()));
		verify(spyProxy, never()).addVoteParty();
		java.lang.reflect.Field retries = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retries.setAccessible(true);
		assertTrue(((java.util.Map<?, ?>) retries.get(spyProxy)).isEmpty());
	}

	@Test
	void durableRewardJournalOwnerRecreatesMissingServerOutbox() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote persistedOwner = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "player-uuid",
				"Service", 100L, true, "totals");
		persistedOwner.setHttpDeliveryId("__vp_reward_target__:Server1",
				"00000000-0000-0000-0000-000000000199");
		OfflineBungeeVote owner = new OfflineBungeeVote(persistedOwner.getVoteId(), "Player", "player-uuid",
				"Service", 100L, true, "totals", false, false, java.util.Collections.emptySet(),
				java.util.Collections.emptySet(), false,
				OfflineBungeeVote.decodeHttpDeliveryIds(persistedOwner.encodeHttpDeliveryIds()),
				java.util.Collections.emptyMap());
		owner.setDeliveryStateDirty(false);
		Mockito.when(voteCache.retryPendingVotePersistence()).thenReturn(true);
		Mockito.when(voteCache.getOnlineVoteUUIDs()).thenReturn(java.util.Set.of("player-uuid"));
		Mockito.when(voteCache.getOnlineVotes("player-uuid"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(owner)));
		Mockito.when(voteCache.addServerVoteDurably(Mockito.eq("Server1"), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote("player-uuid", owner)).thenReturn(true);
		Mockito.when(voteCache.tryRemoveOnlineVote("player-uuid", owner)).thenReturn(true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		spyProxy.retryPendingOnlineBroadcasts();

		assertTrue(owner.isRewardDelivered());
		verify(voteCache).addServerVoteDurably(Mockito.eq("Server1"), Mockito.argThat(vote ->
				"00000000-0000-0000-0000-000000000199".equals(vote.getHttpDeliveryId("Server1"))));
		verify(voteCache).updateOnlineVote("player-uuid", owner);
		verify(voteCache, Mockito.atLeastOnce()).tryRemoveOnlineVote("player-uuid", owner);
	}

	@Test
	void liveVoteRetryKeepsTotalsInputAfterVotePartyFailure() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(proxyMySQL.containsKeyQuery(Mockito.anyString())).thenReturn(true);
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenReturn(new java.util.ArrayList<>());
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		votingPluginProxy.setStandaloneBroadcastForwarding(false);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doThrow(new IllegalStateException("party persistence failed")).when(spyProxy).addVoteParty();
		java.util.UUID voteId = java.util.UUID.randomUUID();

		assertThrows(VotingPluginProxy.VoteRetryException.class,
				() -> spyProxy.vote("Player", "Service", true, false, 100L, null,
						"00000000-0000-0000-0000-000000000001", voteId));
		java.lang.reflect.Field retriesField = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retriesField.setAccessible(true);
		Object retry = ((java.util.Map<?, ?>) retriesField.get(spyProxy)).get(voteId);
		java.lang.reflect.Field delayKnown = retry.getClass().getDeclaredField("delayValidationKnown");
		delayKnown.setAccessible(true);
		assertFalse(delayKnown.getBoolean(retry));
		assertThrows(IllegalArgumentException.class,
				() -> spyProxy.vote("OtherPlayer", "Service", true, false, 100L, null,
						"00000000-0000-0000-0000-000000000002", voteId));
		spyProxy.vote("Player", "Service", true, false, 100L, null,
				"00000000-0000-0000-0000-000000000001", voteId);

		verify(spyProxy).addVoteParty();
		verify(proxyMySQL).update(Mockito.anyString(), Mockito.any(java.util.ArrayList.class));
		assertFalse(spyProxy.getLastVoteEnvelope().getFields().containsKey(VotingPluginWire.K_DELAY_VALIDATED));
	}

	@Test
	void liveVoteRetryDoesNotResendCompletedServerReward() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true, false, true);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setStableHttpDeliveryResults(true, false, true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		java.util.UUID voteId = java.util.UUID.randomUUID();

		assertThrows(VotingPluginProxy.VoteRetryException.class,
				() -> spyProxy.vote("Player", "Service", true, false, 100L, null,
						"00000000-0000-0000-0000-000000000001", voteId));
		spyProxy.vote("Player", "Service", true, false, 100L, null,
				"00000000-0000-0000-0000-000000000001", voteId);

		assertEquals(3, spyProxy.getAttemptedVotePartyDeliveryIds().size());
		verify(spyProxy).addVoteParty();
	}

	@Test
	void liveVoteRetryRetainsRecoveredHttpDeliveryId() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(votingPluginProxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		Mockito.when(voteCache.addServerVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateServerVote(Mockito.anyString(), Mockito.any())).thenReturn(true, false, true);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any())).thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any())).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setStableHttpDeliveryResults(true, true);
		String recoveredId = "00000000-0000-0000-0000-000000000198";
		votingPluginProxy.failNextStableHttpSend(recoveredId);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		java.util.UUID voteId = java.util.UUID.randomUUID();

		assertThrows(VotingPluginProxy.VoteRetryException.class,
				() -> spyProxy.vote("Player", "Service", true, false, 100L, null,
						"00000000-0000-0000-0000-000000000001", voteId));
		spyProxy.vote("Player", "Service", true, false, 100L, null,
				"00000000-0000-0000-0000-000000000001", voteId);

		assertEquals(recoveredId, spyProxy.getAttemptedVotePartyDeliveryIds().get(2));
	}

	@Test
	void standaloneBackendCacheRowDoesNotCopyCanonicalMultiTargetState() {
		OfflineBungeeVote row = votingPluginProxy.createCachedRewardVoteForTest(
				java.util.UUID.randomUUID(), "Player", "player-uuid", "Service", 100L, true, "totals", true);

		assertTrue(row.isBroadcastForwarded());
		assertFalse(row.isProxyBroadcastHandled());
		assertTrue(row.getBroadcastTargets().isEmpty());
		assertTrue(row.getBroadcastForwardedServers().isEmpty());
		assertTrue(row.getHttpBroadcastDeliveryIds().isEmpty());
	}

	@Test
	void cachedRewardKeepsDelayValidationUnknownUntilThisVoteChecksAMatchingRule() {
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getWaitUntilVoteDelaySites())
				.thenReturn(java.util.Collections.emptyList());

		OfflineBungeeVote row = votingPluginProxy.createCachedRewardVoteForTest(
				java.util.UUID.randomUUID(), "Player", "player-uuid", "UnconfiguredService", 100L, true,
				"totals", false);

		assertFalse(row.isDelayValidationKnown());
	}

	@Test
	void queuedRolloverReplayReusesStableStandaloneBroadcastDeliveryId() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		String deliveryId = "00000000-0000-0000-0000-000000000172";
		VoteTimeQueue queued = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L, true,
				java.util.Set.of("Server1", "Server2"), java.util.Set.of("Server1"), "totals", false,
				"player-uuid", java.util.Map.of("Server2", deliveryId));
		queue.add(queued);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.addOnlineVoteDurably(Mockito.anyString(), Mockito.any(OfflineBungeeVote.class)))
				.thenReturn(true);
		Mockito.when(voteCache.updateOnlineVote(Mockito.anyString(), Mockito.any(OfflineBungeeVote.class)))
				.thenReturn(true);
		Mockito.when(voteCache.updateTimeVote(queued)).thenReturn(false, true);
		java.util.concurrent.atomic.AtomicInteger removeAttempts = new java.util.concurrent.atomic.AtomicInteger();
		Mockito.when(voteCache.removeTimeVote(queued)).thenAnswer(invocation ->
				removeAttempts.getAndIncrement() == 0 ? false : queue.remove(queued));
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getProxyBroadcastEnabled()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getProxyBroadcastOfflineMode()).thenReturn("FORWARD");
		votingPluginProxy.setGlobalMessageProxyHandlerForTest(
				Mockito.mock(com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler.class));
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		Mockito.doNothing().when(spyProxy).addVoteParty();
		spyProxy.processQueue();

		assertFalse(queue.isEmpty());
		assertThrows(IllegalStateException.class, spyProxy::prepareForRuntimeReplacement);
		verify(voteCache).removeTimeVote(queued);

		spyProxy.processQueue();

		assertTrue(queue.isEmpty());
		assertEquals(deliveryId, spyProxy.getAttemptedVotePartyDeliveryIds().get(0));
		assertEquals(2, spyProxy.getAttemptedVotePartyDeliveryIds().size());
		assertFalse(deliveryId.equals(spyProxy.getAttemptedVotePartyDeliveryIds().get(1)));
		verify(voteCache, Mockito.times(2)).updateTimeVote(queued);
		verify(voteCache, Mockito.times(2)).removeTimeVote(queued);
		verify(spyProxy).addVoteParty();
		verify(voteCache, never()).addOnlineVote(Mockito.anyString(), Mockito.any(OfflineBungeeVote.class));
	}

	@Test
	void durableCompletionTombstoneSkipsTimedVoteSideEffectsAfterRestart() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		VoteTimeQueue queued = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L, false,
				java.util.Set.of(), java.util.Set.of(), "totals", false, "player-uuid");
		queue.add(queued);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.hasTimeVoteCompletion(queued)).thenReturn(true);
		Mockito.when(voteCache.updateTimeVote(queued)).thenReturn(true);
		Mockito.when(voteCache.removeTimeVote(queued)).thenAnswer(invocation -> queue.remove(queued));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		spyProxy.processQueue();

		assertTrue(queue.isEmpty());
		verify(spyProxy, never()).addVoteParty();
		verify(voteCache).clearTimeVoteCompletion(queued);
	}

	@Test
	void testAddVoteParty() {
		// Initial votePartyVotes should be 0
		assertEquals(0, votingPluginProxy.getVotePartyVotes());

		// Spy on the votingPluginProxy object
		VotingPluginProxy spyProxy = Mockito.spy(votingPluginProxy);
		doNothing().when(spyProxy).checkVoteParty();

		// Add one vote party
		spyProxy.addCurrentVotePartyVotes(1);

		// Verify that votePartyVotes increased by 1
		assertEquals(1, spyProxy.getVotePartyVotes());
	}

	@Test
	void testAddCurrentVotePartyVotes() {
		// Initial votePartyVotes should be 0
		assertEquals(0, votingPluginProxy.getVotePartyVotes());

		// Add 3 votes
		votingPluginProxy.addCurrentVotePartyVotes(3);
		assertEquals(3, votingPluginProxy.getVotePartyVotes());

		// Add 2 more votes
		votingPluginProxy.addCurrentVotePartyVotes(2);
		assertEquals(5, votingPluginProxy.getVotePartyVotes());
	}

	@Test
	void rejectedHttpVotePartyRewardRemainsPendingUntilAccepted() throws Exception {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(false);

		votingPluginProxy.sendVoteParty("Server1");
		assertEquals(1, votingPluginProxy.getVoteCachePendingVotePartyRewardIds("Server1").size());
		String deliveryId = votingPluginProxy.getAttemptedVotePartyDeliveryIds().get(0);

		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		votingPluginProxy.retryPendingVotePartyRewardsForTest();
		assertEquals(deliveryId, votingPluginProxy.getAttemptedVotePartyDeliveryIds().get(1));
		assertEquals(1, votingPluginProxy.getVoteCachePendingVotePartyRewardIds("Server1").size());
		votingPluginProxy.acknowledgeVotePartyDeliveryForTest("server1", deliveryId);
		assertEquals(0, votingPluginProxy.getVoteCachePendingVotePartyRewardIds("Server1").size());
	}

	@Test
	void failedVotePartyAcknowledgementSaveRestoresPendingMarker() {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(false);
		votingPluginProxy.sendVoteParty("Server1");
		String deliveryId = votingPluginProxy.getAttemptedVotePartyDeliveryIds().get(0);

		votingPluginProxy.failNextVoteCacheSave();
		assertThrows(IllegalStateException.class,
				() -> votingPluginProxy.acknowledgeVotePartyDeliveryForTest("server1", deliveryId));
		assertTrue(votingPluginProxy.getVoteCachePendingVotePartyRewardIds("Server1").contains(deliveryId));
	}

	@Test
	void httpVotePartyStagesEveryTargetBeforeDelivery() {
		Mockito.when(votingPluginProxy.getConfig().getVotePartyEnabled()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getVotePartySendToAllServers()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getVotePartyBroadcast()).thenReturn("");
		Mockito.when(votingPluginProxy.getConfig().getVotePartyBungeeCommands()).thenReturn(java.util.List.of());
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(false);
		votingPluginProxy.setVotePartyVotes(1);
		votingPluginProxy.setCurrentVotePartyVotesRequired(1);

		votingPluginProxy.checkVoteParty();

		assertEquals(1, votingPluginProxy.getVoteCachePendingVotePartyRewardIds("server1").size());
		assertEquals(1, votingPluginProxy.getVoteCachePendingVotePartyRewardIds("SERVER2").size());
		assertEquals(0, votingPluginProxy.getVotePartyVotes());
	}

	@Test
	void httpVotePartyRetriesJournaledProxyEffectsAfterExecutionFailure() {
		configureHttpVotePartyEffects("Party time", java.util.List.of("first", "second"));
		votingPluginProxy.failNextBroadcast();

		votingPluginProxy.checkVoteParty();

		assertEquals(0, votingPluginProxy.getVotePartyVotes());
		assertEquals("Party time", votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().broadcast());
		assertEquals(java.util.List.of("first", "second"),
				votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().commands());
		assertTrue(votingPluginProxy.getBroadcasts().isEmpty());
		assertTrue(votingPluginProxy.getConsoleCommands().isEmpty());

		assertTrue(votingPluginProxy.retryPendingVotePartyProxyEffectsForTest());
		assertEquals(java.util.List.of("Party time"), votingPluginProxy.getBroadcasts());
		assertEquals(java.util.List.of("first", "second"), votingPluginProxy.getConsoleCommands());
		assertTrue(votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().isEmpty());
	}

	@Test
	void scheduledVotePartyEffectRetryProcessesAnotherReachedThreshold() {
		configureHttpVotePartyEffects("Party time", java.util.List.of());
		java.util.concurrent.ScheduledExecutorService scheduler = Mockito
				.mock(java.util.concurrent.ScheduledExecutorService.class);
		votingPluginProxy.setSchedulerForTest(scheduler);
		votingPluginProxy.failNextBroadcast();

		votingPluginProxy.checkVoteParty();
		votingPluginProxy.setVotePartyVotes(1);
		org.mockito.ArgumentCaptor<Runnable> retry = org.mockito.ArgumentCaptor.forClass(Runnable.class);
		verify(scheduler).schedule(retry.capture(), Mockito.eq(5L),
				Mockito.eq(java.util.concurrent.TimeUnit.SECONDS));

		retry.getValue().run();

		assertEquals(java.util.List.of("Party time", "Party time"), votingPluginProxy.getBroadcasts());
		assertEquals(0, votingPluginProxy.getVotePartyVotes());
		assertTrue(votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().isEmpty());
	}

	@Test
	void httpVotePartyRestoresExecutedEffectWhenProgressIsNotDurable() {
		configureHttpVotePartyEffects("Party time", java.util.List.of("reward all"));
		votingPluginProxy.failSaveAfterNextBroadcast();

		votingPluginProxy.checkVoteParty();

		assertEquals(java.util.List.of("Party time"), votingPluginProxy.getBroadcasts());
		assertEquals("Party time", votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().broadcast());
		assertEquals(java.util.List.of("reward all"),
				votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().commands());

		assertTrue(votingPluginProxy.retryPendingVotePartyProxyEffectsForTest());
		assertEquals(java.util.List.of("Party time", "Party time"), votingPluginProxy.getBroadcasts());
		assertEquals(java.util.List.of("reward all"), votingPluginProxy.getConsoleCommands());
		assertTrue(votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().isEmpty());
	}

	@Test
	void httpVotePartyPersistsOrderedCommandProgress() {
		configureHttpVotePartyEffects("", java.util.List.of("first", "second", "third"));
		votingPluginProxy.failConsoleCommand("second");

		votingPluginProxy.checkVoteParty();

		assertEquals(java.util.List.of("first"), votingPluginProxy.getConsoleCommands());
		assertEquals(java.util.List.of("second", "third"),
				votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().commands());
		assertTrue(votingPluginProxy.retryPendingVotePartyProxyEffectsForTest());
		assertEquals(java.util.List.of("first", "second", "third"), votingPluginProxy.getConsoleCommands());
	}

	@Test
	void declinedVotePartyCommandRemainsPendingForRetry() {
		configureHttpVotePartyEffects("", java.util.List.of("not-yet-registered"));
		votingPluginProxy.declineNextVotePartyCommand();

		votingPluginProxy.checkVoteParty();

		assertEquals(java.util.List.of("not-yet-registered"),
				votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().commands());
		assertTrue(votingPluginProxy.retryPendingVotePartyProxyEffectsForTest());
		assertTrue(votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().isEmpty());
		assertEquals(java.util.List.of("not-yet-registered"), votingPluginProxy.getConsoleCommands());
	}

	@Test
	void httpVotePartyKeepsCommandPendingUntilAsyncExecutionCompletesAndResumesReachedThreshold() {
		configureHttpVotePartyEffects("", java.util.List.of("async command"));
		java.util.concurrent.CompletableFuture<Void> completion =
				votingPluginProxy.delayNextVotePartyCommandCompletion();

		votingPluginProxy.checkVoteParty();

		assertEquals(java.util.List.of("async command"), votingPluginProxy.getConsoleCommands());
		assertEquals(java.util.List.of("async command"),
				votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().commands());
		assertFalse(votingPluginProxy.retryPendingVotePartyProxyEffectsForTest());
		votingPluginProxy.setVotePartyVotes(1);

		completion.complete(null);

		assertTrue(votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().isEmpty());
		assertEquals(java.util.List.of("async command", "async command"),
				votingPluginProxy.getConsoleCommands());
		assertEquals(0, votingPluginProxy.getVotePartyVotes());
	}

	@Test
	void completedCommandWithUnpersistedProgressIsQuarantinedInsteadOfReplayed() {
		configureHttpVotePartyEffects("", java.util.List.of("async command", "next command"));
		java.util.concurrent.CompletableFuture<Void> completion =
				votingPluginProxy.delayNextVotePartyCommandCompletion();

		votingPluginProxy.checkVoteParty();
		votingPluginProxy.failNextVoteCacheSave();
		completion.complete(null);

		assertTrue(votingPluginProxy.retryPendingVotePartyProxyEffectsForTest());
		assertEquals(java.util.List.of("async command", "next command"), votingPluginProxy.getConsoleCommands());
		assertEquals(java.util.List.of("async command"),
				votingPluginProxy.getVoteCacheQuarantinedVotePartyProxyEffects().commands());
		assertTrue(votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().isEmpty());
	}

	@Test
	void httpVotePartyQuarantinesHungCommandWithoutRetryingIt() {
		configureHttpVotePartyEffects("", java.util.List.of("hung command", "next command"));
		java.util.concurrent.CompletableFuture<Void> completion =
				votingPluginProxy.delayNextVotePartyCommandCompletion();

		votingPluginProxy.checkVoteParty();
		votingPluginProxy.runVotePartyProxyCommandTimeoutForTest();

		assertEquals(java.util.List.of("hung command"),
				votingPluginProxy.getVoteCacheQuarantinedVotePartyProxyEffects().commands());
		assertTrue(votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().isEmpty());
		assertEquals(java.util.List.of("hung command", "next command"), votingPluginProxy.getConsoleCommands());

		completion.complete(null);
		assertEquals(java.util.List.of("hung command", "next command"), votingPluginProxy.getConsoleCommands());
		assertEquals(java.util.List.of("hung command"),
				votingPluginProxy.getVoteCacheQuarantinedVotePartyProxyEffects().commands());
	}

	@Test
	void runtimeReplacementQuarantinesAnInFlightVotePartyCommandBeforeHandoff() {
		configureHttpVotePartyEffects("", java.util.List.of("in flight", "next command"));
		java.util.concurrent.CompletableFuture<Void> completion =
				votingPluginProxy.delayNextVotePartyCommandCompletion();
		votingPluginProxy.checkVoteParty();

		assertTrue(votingPluginProxy.quarantineInFlightVotePartyProxyCommandForReplacementForTest());

		assertEquals(java.util.List.of("in flight"),
				votingPluginProxy.getVoteCacheQuarantinedVotePartyProxyEffects().commands());
		assertEquals(java.util.List.of("next command"),
				votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().commands());
		completion.complete(null);
		assertEquals(java.util.List.of("in flight"), votingPluginProxy.getConsoleCommands());
	}

	@Test
	void finalShutdownQuarantinesAnInFlightVotePartyCommandBeforeTeardown() {
		configureHttpVotePartyEffects("", java.util.List.of("in flight", "next command"));
		java.util.concurrent.CompletableFuture<Void> completion =
				votingPluginProxy.delayNextVotePartyCommandCompletion();
		votingPluginProxy.checkVoteParty();

		votingPluginProxy.onDisable(false);

		assertEquals(java.util.List.of("in flight"),
				votingPluginProxy.getVoteCacheQuarantinedVotePartyProxyEffects().commands());
		assertEquals(java.util.List.of("next command"),
				votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().commands());
		completion.complete(null);
		assertEquals(java.util.List.of("in flight"), votingPluginProxy.getConsoleCommands());
	}

	@Test
	void finalShutdownRetriesTheDurableFenceBeforeTeardown() {
		configureHttpVotePartyEffects("", java.util.List.of("in flight", "next command"));
		java.util.concurrent.CompletableFuture<Void> completion =
				votingPluginProxy.delayNextVotePartyCommandCompletion();
		votingPluginProxy.checkVoteParty();
		votingPluginProxy.failNextVoteCacheSave();

		votingPluginProxy.onDisable(false);

		assertEquals(java.util.List.of("in flight"),
				votingPluginProxy.getVoteCacheQuarantinedVotePartyProxyEffects().commands());
		assertEquals(java.util.List.of("next command"),
				votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().commands());
		completion.complete(null);
		assertEquals(java.util.List.of("in flight"), votingPluginProxy.getConsoleCommands());
		assertEquals(java.util.List.of("next command"),
				votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().commands());
	}

	@Test
	void transportReloadRetainsHttpUntilPendingVotePartyRewardsAreAcknowledged() {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteCachePendingVotePartyReward("Server1", "delivery", true);
		Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("MYSQL");

		votingPluginProxy.reloadFromControl();

		assertEquals(BungeeMethod.HTTP, votingPluginProxy.getMethod());
		votingPluginProxy.setVoteCachePendingVotePartyReward("Server1", "delivery", false);
		votingPluginProxy.reloadFromControl();
		assertEquals(BungeeMethod.MYSQL, votingPluginProxy.getMethod());
	}

	@Test
	void transportReloadRetainsHttpForPendingServerAndOnlineDeliveries() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote serverVote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "uuid",
				"Service", 100L, true, "totals");
		serverVote.setHttpBroadcastDeliveryId("Server1", "00000000-0000-0000-0000-000000000180");
		OfflineBungeeVote onlineVote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "uuid",
				"Service", 101L, true, "totals");
		onlineVote.setHttpBroadcastDeliveryId("Server2", "00000000-0000-0000-0000-000000000181");
		Mockito.when(voteCache.getCachedVotesServers()).thenReturn(new String[] { "Server1" });
		Mockito.when(voteCache.getVotes("Server1"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(serverVote)));
		Mockito.when(voteCache.getOnlineVoteUUIDs()).thenReturn(java.util.Set.of("uuid"));
		Mockito.when(voteCache.getOnlineVotes("uuid"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(onlineVote)));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.setMethod(BungeeMethod.HTTP);
		Mockito.when(spyProxy.getConfig().getBungeeMethod()).thenReturn("MYSQL");

		spyProxy.reloadFromControl();

		assertEquals(BungeeMethod.HTTP, spyProxy.getMethod());
	}

	@Test
	void transportReloadRetainsHttpForPendingTimedBroadcast() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		VoteTimeQueue timed = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L);
		timed.setHttpBroadcastDeliveryId("Server1", "00000000-0000-0000-0000-000000000182");
		Mockito.when(voteCache.getTimeChangeQueue())
				.thenReturn(new java.util.concurrent.ConcurrentLinkedQueue<>(java.util.List.of(timed)));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.setMethod(BungeeMethod.HTTP);
		Mockito.when(spyProxy.getConfig().getBungeeMethod()).thenReturn("REDIS");

		spyProxy.reloadFromControl();

		assertEquals(BungeeMethod.HTTP, spyProxy.getMethod());
	}

	@Test
	void transportReloadRetainsHttpForOrdinaryDurableQueueEntry() throws Exception {
		HttpProxyTransportServer transport = Mockito.mock(HttpProxyTransportServer.class);
		setProxyField(votingPluginProxy, "httpTransportServer", transport);
		votingPluginProxy.setPendingHttpTransportDeliveries(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("MQTT");

		votingPluginProxy.reloadFromControl();

		assertEquals(BungeeMethod.HTTP, votingPluginProxy.getMethod());
		assertTrue(votingPluginProxy.isRetainingHttpTransportForDeferredReconciliation(),
				"a full platform reload must keep this runtime's live HTTP listener until its queue drains");
		assertTrue(votingPluginProxy.requiresHttpRetentionCheckBeforeRuntimeReplacement());
	}

	@Test
	void ordinaryFullReloadsDoNotProbeHttpRetention() {
		votingPluginProxy.setMethod(BungeeMethod.REDIS);
		Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("HTTP");
		assertFalse(votingPluginProxy.requiresHttpRetentionCheckBeforeRuntimeReplacement());

		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("HTTP");
		assertFalse(votingPluginProxy.requiresHttpRetentionCheckBeforeRuntimeReplacement());
	}

	@Test
	void changedHttpEndpointProbesRetentionButAnUnchangedListenerDoesNot() throws Exception {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		setProxyField(votingPluginProxy, "httpTransportServer", Mockito.mock(HttpProxyTransportServer.class));
		setProxyField(votingPluginProxy, "liveHttpHost", "127.0.0.1");
		setProxyField(votingPluginProxy, "liveHttpPort", 8080);
		setProxyField(votingPluginProxy, "liveHttpPublicEndpoint", "https://old.example:8080");
		Mockito.when(votingPluginProxy.getConfig().getHttpHost()).thenReturn("127.0.0.1");
		Mockito.when(votingPluginProxy.getConfig().getHttpPort()).thenReturn(8080);
		Mockito.when(votingPluginProxy.getConfig().getHttpPublicEndpoint()).thenReturn("https://old.example:8080");
		Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("HTTP");
		assertFalse(votingPluginProxy.requiresHttpRetentionCheckBeforeRuntimeReplacement());

		Mockito.when(votingPluginProxy.getConfig().getHttpPublicEndpoint()).thenReturn("https://new.example:8443");
		assertTrue(votingPluginProxy.requiresHttpRetentionCheckBeforeRuntimeReplacement());
	}

	@Test
	void deferredHttpTransportChangeReconcilesAfterTheFinalAcknowledgement() throws Exception {
		HttpProxyTransportServer transport = Mockito.mock(HttpProxyTransportServer.class);
		setProxyField(votingPluginProxy, "httpTransportServer", transport);
		java.util.concurrent.ScheduledExecutorService scheduler = java.util.concurrent.Executors
				.newSingleThreadScheduledExecutor();
		try {
			votingPluginProxy.setSchedulerForTest(scheduler);
			votingPluginProxy.setPendingHttpTransportDeliveries(true);
			votingPluginProxy.setMethod(BungeeMethod.HTTP);
			Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("REDIS");

			votingPluginProxy.reloadFromControl();
			assertEquals(BungeeMethod.HTTP, votingPluginProxy.getMethod());

			votingPluginProxy.setPendingHttpTransportDeliveries(false);
			votingPluginProxy.acknowledgeHttpDeliveryForTest("Server1", "delivery");
			long deadline = System.nanoTime() + java.util.concurrent.TimeUnit.SECONDS.toNanos(2);
			while (votingPluginProxy.getReloadCoreCalls() == 0 && System.nanoTime() < deadline)
				Thread.sleep(10L);

			assertEquals(1, votingPluginProxy.getReloadCoreCalls(),
					"the retained HTTP runtime must be rebuilt after its durable queue drains");
		} finally {
			scheduler.shutdownNow();
		}
	}

	@Test
	void deferredHttpEndpointChangeReconcilesAfterTheFinalAcknowledgement() throws Exception {
		HttpProxyTransportServer transport = Mockito.mock(HttpProxyTransportServer.class);
		setProxyField(votingPluginProxy, "httpTransportServer", transport);
		setProxyField(votingPluginProxy, "liveHttpHost", "old.example");
		setProxyField(votingPluginProxy, "liveHttpPort", 8080);
		setProxyField(votingPluginProxy, "liveHttpPublicEndpoint", "https://old.example:8080");
		java.util.concurrent.ScheduledExecutorService scheduler = java.util.concurrent.Executors
				.newSingleThreadScheduledExecutor();
		try {
			votingPluginProxy.setSchedulerForTest(scheduler);
			votingPluginProxy.setPendingHttpTransportDeliveries(true);
			votingPluginProxy.setMethod(BungeeMethod.HTTP);
			Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("HTTP");
			Mockito.when(votingPluginProxy.getConfig().getHttpHost()).thenReturn("new.example");
			Mockito.when(votingPluginProxy.getConfig().getHttpPort()).thenReturn(8443);
			Mockito.when(votingPluginProxy.getConfig().getHttpPublicEndpoint())
					.thenReturn("https://new.example:8443");

			votingPluginProxy.reloadFromControl();
			assertEquals(BungeeMethod.HTTP, votingPluginProxy.getMethod());

			votingPluginProxy.setPendingHttpTransportDeliveries(false);
			votingPluginProxy.acknowledgeHttpDeliveryForTest("Server1", "delivery");
			long deadline = System.nanoTime() + java.util.concurrent.TimeUnit.SECONDS.toNanos(2);
			while (votingPluginProxy.getReloadCoreCalls() == 0 && System.nanoTime() < deadline)
				Thread.sleep(10L);

			assertEquals(1, votingPluginProxy.getReloadCoreCalls(),
					"a changed HTTP endpoint must replace the retained runtime after its queue drains");
		} finally {
			scheduler.shutdownNow();
		}
	}

	@Test
	void deferredHttpTransportChangePollsWhenAckPrecedesQueueRemoval() throws Exception {
		HttpProxyTransportServer transport = Mockito.mock(HttpProxyTransportServer.class);
		setProxyField(votingPluginProxy, "httpTransportServer", transport);
		java.util.concurrent.ScheduledExecutorService scheduler = java.util.concurrent.Executors
				.newSingleThreadScheduledExecutor();
		try {
			votingPluginProxy.setSchedulerForTest(scheduler);
			votingPluginProxy.setPendingHttpTransportDeliveries(true);
			votingPluginProxy.setMethod(BungeeMethod.HTTP);
			Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("REDIS");

			votingPluginProxy.reloadFromControl();
			// The acknowledgement callback is intentionally observed before SimpleAPI
			// removes its entry, so the first reconciliation still sees it as pending.
			votingPluginProxy.acknowledgeHttpDeliveryForTest("Server1", "delivery");
			Thread.sleep(200L);
			assertEquals(0, votingPluginProxy.getReloadCoreCalls());

			votingPluginProxy.setPendingHttpTransportDeliveries(false);
			long deadline = System.nanoTime() + java.util.concurrent.TimeUnit.SECONDS.toNanos(3);
			while (votingPluginProxy.getReloadCoreCalls() == 0 && System.nanoTime() < deadline)
				Thread.sleep(10L);

			assertEquals(1, votingPluginProxy.getReloadCoreCalls(),
					"the deferred runtime must observe queue removal even without another acknowledgement");
		} finally {
			scheduler.shutdownNow();
		}
	}

	@Test
	void restoringCurrentHttpConfigurationBeforeManualReloadDoesNotReplaceRuntime() throws Exception {
		HttpProxyTransportServer transport = Mockito.mock(HttpProxyTransportServer.class);
		setProxyField(votingPluginProxy, "httpTransportServer", transport);
		var scheduler = Mockito.mock(java.util.concurrent.ScheduledExecutorService.class);
		var queued = new java.util.ArrayDeque<Runnable>();
		Mockito.doAnswer(call -> {
			queued.add(call.getArgument(0));
			return Mockito.mock(java.util.concurrent.ScheduledFuture.class);
		}).when(scheduler).schedule(Mockito.any(Runnable.class), Mockito.anyLong(), Mockito.any(java.util.concurrent.TimeUnit.class));
		votingPluginProxy.setSchedulerForTest(scheduler);
		votingPluginProxy.setPendingHttpTransportDeliveries(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("REDIS");
		votingPluginProxy.reloadFromControl();
		assertEquals(1, queued.size());

		// Configuration publication can precede entry into the manual reload.
		// Run the old callback in that exact window, without a timing assumption.
		Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("HTTP");
		queued.remove().run();
		assertEquals(0, votingPluginProxy.getReloadCoreCalls(),
				"an unchanged live HTTP listener needs no deferred runtime replacement");
		assertEquals(BungeeMethod.HTTP, votingPluginProxy.getMethod());
		assertFalse(votingPluginProxy.isRetainingHttpTransportForDeferredReconciliation());
		assertTrue(queued.isEmpty(), "a cancelled transport change must not keep polling");
		Mockito.verify(transport, Mockito.never()).close();
		votingPluginProxy.reloadFromControl();
		assertEquals(0, votingPluginProxy.getReloadCoreCalls());
	}

	@Test
	void concurrentManualReloadInvalidatesQueuedDeferredHttpReload() throws Exception {
		HttpProxyTransportServer transport = Mockito.mock(HttpProxyTransportServer.class);
		setProxyField(votingPluginProxy, "httpTransportServer", transport);
		java.util.concurrent.ScheduledExecutorService scheduler = java.util.concurrent.Executors
				.newSingleThreadScheduledExecutor();
		try {
			votingPluginProxy.setSchedulerForTest(scheduler);
			votingPluginProxy.setPendingHttpTransportDeliveries(true);
			votingPluginProxy.setMethod(BungeeMethod.HTTP);
			Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("REDIS");
			votingPluginProxy.reloadFromControl();

			// A direct platform reload changes the configured transport while the old
			// acknowledgement task is queued. It must invalidate that task before it
			// can enter the platform's reload coordination path.
			Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("HTTP");
			Thread manualReload = new Thread(votingPluginProxy::reloadFromControl);
			manualReload.start();
			manualReload.join(java.util.concurrent.TimeUnit.SECONDS.toMillis(1));
			assertFalse(manualReload.isAlive());
			Thread.sleep(300L);

			assertEquals(0, votingPluginProxy.getReloadCoreCalls(),
					"an invalidated deferred generation must not perform a stale full replacement");
		} finally {
			scheduler.shutdownNow();
		}
	}

	@Test
	void startupRetainsHttpForPersistedQueueWithItsLastListenerSettings() throws Exception {
		java.nio.file.Path backendQueue = temporaryDirectory.resolve("http/outgoing-v1/lobby-1");
		java.nio.file.Files.createDirectories(backendQueue);
		java.nio.file.Files.writeString(backendQueue.resolve(".pending-delivery.json"), "pending");
		setProxyField(votingPluginProxy, "httpTransportServer", Mockito.mock(HttpProxyTransportServer.class));
		setProxyField(votingPluginProxy, "liveHttpHost", "127.0.0.1");
		setProxyField(votingPluginProxy, "liveHttpPort", 8080);
		setProxyField(votingPluginProxy, "liveHttpPublicEndpoint", "https://old.example.test:8080");
		votingPluginProxy.setPendingHttpTransportDeliveries(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("REDIS");
		votingPluginProxy.reloadFromControl();
		assertTrue(java.nio.file.Files.isRegularFile(
				temporaryDirectory.resolve("http/retained-listener-v1.bin")));

		VotingPluginProxyTestImpl restarted = new VotingPluginProxyTestImpl();
		restarted.setDataFolder(temporaryDirectory.toFile());
		restarted.setMethod(BungeeMethod.HTTP);
		Mockito.when(restarted.getConfig().getBungeeMethod()).thenReturn("REDIS");
		Mockito.when(restarted.getConfig().getHttpHost()).thenReturn("");
		Mockito.when(restarted.getConfig().getHttpPort()).thenReturn(0);
		Mockito.when(restarted.getConfig().getHttpPublicEndpoint()).thenReturn("");

		restarted.reloadFromControl();

		assertEquals(BungeeMethod.HTTP, restarted.getMethod());
		Object retained = getProxyField(restarted, "retainedHttpStartupSettings");
		assertEquals("127.0.0.1", getField(retained, "host"));
		assertEquals(8080, getField(retained, "port"));
		assertEquals("https://old.example.test:8080", getField(retained, "publicEndpoint"));
	}

	@Test
	void startupKeepsConfiguredTransportWhenCachedDeliveryIdsExistButHttpNeverRan() throws Exception {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote serverVote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "uuid",
				"Service", 100L, true, "totals");
		serverVote.setHttpDeliveryId("Server1", "00000000-0000-0000-0000-000000000180");
		Mockito.when(voteCache.getCachedVotesServers()).thenReturn(new String[] { "Server1" });
		Mockito.when(voteCache.getVotes("Server1"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(serverVote)));
		VotingPluginProxyTestImpl fresh = new VotingPluginProxyTestImpl();
		fresh.setDataFolder(temporaryDirectory.toFile());
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(fresh);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		Mockito.when(spyProxy.getConfig().getBungeeMethod()).thenReturn("PLUGINMESSAGING");

		spyProxy.reloadFromControl();

		assertEquals(BungeeMethod.PLUGINMESSAGING, spyProxy.getMethod());
		assertFalse(java.nio.file.Files.exists(temporaryDirectory.resolve("http/retained-listener-v1.bin")));
		assertEquals(false, getProxyField(spyProxy, "deferredHttpTransportReconciliation"));
		verify(voteCache, never()).getCachedVotesServers();
	}

	@Test
	void startupKeepsOtherConfiguredTransportsWhenCachedDeliveryIdsExistButHttpNeverRan() throws Exception {
		for (BungeeMethod configured : new BungeeMethod[] {
				BungeeMethod.MYSQL, BungeeMethod.REDIS, BungeeMethod.MQTT, BungeeMethod.SOCKETS }) {
			VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
			OfflineBungeeVote serverVote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "uuid",
					"Service", 100L, true, "totals");
			serverVote.setHttpDeliveryId("Server1", "00000000-0000-0000-0000-000000000180");
			Mockito.when(voteCache.getCachedVotesServers()).thenReturn(new String[] { "Server1" });
			Mockito.when(voteCache.getVotes("Server1"))
					.thenReturn(new java.util.ArrayList<>(java.util.List.of(serverVote)));
			VotingPluginProxyTestImpl fresh = new VotingPluginProxyTestImpl();
			fresh.setDataFolder(temporaryDirectory.toFile());
			VotingPluginProxyTestImpl spyProxy = Mockito.spy(fresh);
			Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
			spyProxy.setMethod(configured);
			Mockito.when(spyProxy.getConfig().getBungeeMethod()).thenReturn(configured.name());

			spyProxy.reloadFromControl();

			assertEquals(configured, spyProxy.getMethod(), configured.name());
			verify(voteCache, never()).getCachedVotesServers();
		}
	}

	@Test
	void unreadableRetainedListenerSettingsAreIgnoredForNonHttpConfigs() throws Exception {
		java.nio.file.Path retained = temporaryDirectory.resolve("http/retained-listener-v1.bin");
		java.nio.file.Files.createDirectories(retained.getParent());
		java.nio.file.Files.writeString(retained, "not a retained listener file");
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		spyProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		Mockito.when(spyProxy.getConfig().getBungeeMethod()).thenReturn("PLUGINMESSAGING");

		spyProxy.reloadFromControl();

		assertEquals(BungeeMethod.PLUGINMESSAGING, spyProxy.getMethod());
		assertTrue(spyProxy.getSevereMessages().stream()
				.anyMatch(line -> line.contains("Ignoring unreadable retained HTTP listener settings")));
	}

	@Test
	void nonHttpStartupWarnsWhenHttpQueueMustStayParked() throws Exception {
		java.nio.file.Path backendQueue = temporaryDirectory.resolve("http/outgoing-v1/lobby-1");
		java.nio.file.Files.createDirectories(backendQueue);
		java.nio.file.Files.writeString(backendQueue.resolve(".pending-delivery.json"), "pending");
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		spyProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		Mockito.when(spyProxy.getConfig().getBungeeMethod()).thenReturn("PLUGINMESSAGING");

		spyProxy.reloadFromControl();

		assertEquals(BungeeMethod.PLUGINMESSAGING, spyProxy.getMethod());
		assertTrue(spyProxy.getSevereMessages().stream()
				.anyMatch(line -> line.contains("HTTP-only queued deliveries") && line.contains("stay parked")));
	}

	@Test
	void fallbackKeepsPluginMessagingAcrossTheImmediateReload() throws Exception {
		java.nio.file.Path retained = writeRetainedListenerSettings("203.0.113.1");
		VotingPluginProxyTestImpl spyProxy = restartedProxyWithJournaledCache(BungeeMethod.PLUGINMESSAGING);
		spyProxy.reloadFromControl();
		assertEquals(BungeeMethod.HTTP, spyProxy.getMethod());

		java.lang.reflect.Method start = VotingPluginProxy.class.getDeclaredMethod("startHttpTransportOrFallBack");
		start.setAccessible(true);
		ReflectiveAccess.invoke(start, spyProxy, new Object[]{});

		assertEquals(BungeeMethod.PLUGINMESSAGING, spyProxy.getMethod());
		assertFalse(java.nio.file.Files.exists(retained));
		assertTrue(spyProxy.getSevereMessages().stream()
				.anyMatch(line -> line.contains("continuing with the configured PLUGINMESSAGING transport")));
		spyProxy.reloadFromControl();
		assertEquals(BungeeMethod.PLUGINMESSAGING, spyProxy.getMethod());
		assertEquals(false, getProxyField(spyProxy, "deferredHttpTransportReconciliation"));
	}

	@Test
	void fallbackSurvivesAnUndeletableRetainedSettingsFile() throws Exception {
		java.nio.file.Path retained = writeRetainedListenerSettings("127.0.0.1");
		VotingPluginProxyTestImpl spyProxy = restartedProxyWithJournaledCache(BungeeMethod.HTTP);
		Mockito.doThrow(new java.io.IOException("injected delete failure")).when(spyProxy)
				.deleteRetainedHttpListenerSettings(retained);
		java.lang.reflect.Method start = VotingPluginProxy.class.getDeclaredMethod("startHttpTransportOrFallBack");
		start.setAccessible(true);
		ReflectiveAccess.invoke(start, spyProxy, new Object[]{});
		assertEquals(BungeeMethod.PLUGINMESSAGING, spyProxy.getMethod());
		assertTrue(java.nio.file.Files.isRegularFile(retained));
		spyProxy.reloadFromControl();
		assertEquals(BungeeMethod.PLUGINMESSAGING, spyProxy.getMethod());
		assertEquals(false, getProxyField(spyProxy, "deferredHttpTransportReconciliation"));
	}

	@Test
	void fallbackReplaysPluginMessageEncryption() throws Exception {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("PLUGINMESSAGING");
		Mockito.when(votingPluginProxy.getConfig().getHttpPublicEndpoint()).thenReturn("");
		Mockito.when(votingPluginProxy.getConfig().getPluginMessageEncryption()).thenReturn(true);
		assertEquals(null, getProxyField(votingPluginProxy, "encryptionHandler"));
		java.lang.reflect.Method start = VotingPluginProxy.class.getDeclaredMethod("startHttpTransportOrFallBack");
		start.setAccessible(true);

		ReflectiveAccess.invoke(start, votingPluginProxy, new Object[]{});

		Object handler = getProxyField(votingPluginProxy, "encryptionHandler");
		assertTrue(handler != null);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		ReflectiveAccess.invoke(start, votingPluginProxy, new Object[]{});
		assertSame(handler, getProxyField(votingPluginProxy, "encryptionHandler"));
	}

	@Test
	void retainedHttpFailureDoesNotPretendAnotherConfiguredTransportWasInitialized() throws Exception {
		java.lang.reflect.Method start = VotingPluginProxy.class.getDeclaredMethod("startHttpTransportOrFallBack");
		start.setAccessible(true);
		for (BungeeMethod configured : new BungeeMethod[] {
				BungeeMethod.MYSQL, BungeeMethod.REDIS, BungeeMethod.MQTT, BungeeMethod.SOCKETS }) {
			votingPluginProxy.setMethod(BungeeMethod.HTTP);
			Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn(configured.name());
			Mockito.when(votingPluginProxy.getConfig().getHttpPublicEndpoint()).thenReturn("");

			java.lang.reflect.InvocationTargetException failure = assertThrows(
					java.lang.reflect.InvocationTargetException.class, () -> ReflectiveAccess.invoke(start, votingPluginProxy, new Object[]{}), configured.name());

			assertTrue(failure.getCause() instanceof IllegalStateException, configured.name());
			assertEquals(BungeeMethod.HTTP, votingPluginProxy.getMethod(), configured.name());
		}
	}

	private java.nio.file.Path writeRetainedListenerSettings(String host) throws Exception {
		setProxyField(votingPluginProxy, "httpTransportServer", Mockito.mock(HttpProxyTransportServer.class));
		setProxyField(votingPluginProxy, "liveHttpHost", host);
		setProxyField(votingPluginProxy, "liveHttpPort", 8080);
		setProxyField(votingPluginProxy, "liveHttpPublicEndpoint", "https://old.example.test:8080");
		votingPluginProxy.setPendingHttpTransportDeliveries(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		Mockito.when(votingPluginProxy.getConfig().getBungeeMethod()).thenReturn("PLUGINMESSAGING");
		votingPluginProxy.reloadFromControl();
		java.nio.file.Path retained = temporaryDirectory.resolve("http/retained-listener-v1.bin");
		assertTrue(java.nio.file.Files.isRegularFile(retained));
		return retained;
	}

	private VotingPluginProxyTestImpl restartedProxyWithJournaledCache(BungeeMethod inMemoryMethod) {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote serverVote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "uuid",
				"Service", 100L, true, "totals");
		serverVote.setHttpBroadcastDeliveryId("Server1", "00000000-0000-0000-0000-000000000180");
		Mockito.when(voteCache.getCachedVotesServers()).thenReturn(new String[] { "Server1" });
		Mockito.when(voteCache.getVotes("Server1"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(serverVote)));
		VotingPluginProxyTestImpl restarted = new VotingPluginProxyTestImpl();
		restarted.setDataFolder(temporaryDirectory.toFile());
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(restarted);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.setMethod(inMemoryMethod);
		Mockito.when(spyProxy.getConfig().getBungeeMethod()).thenReturn("PLUGINMESSAGING");
		Mockito.when(spyProxy.getConfig().getHttpHost()).thenReturn("203.0.113.1");
		Mockito.when(spyProxy.getConfig().getHttpPort()).thenReturn(8080);
		Mockito.when(spyProxy.getConfig().getHttpPublicEndpoint()).thenReturn("");
		return spyProxy;
	}

	@Test
	void httpVotePartyRetainsHungCommandFenceWhenQuarantineIsNotDurable() {
		configureHttpVotePartyEffects("", java.util.List.of("hung command", "next command"));
		java.util.concurrent.CompletableFuture<Void> completion =
				votingPluginProxy.delayNextVotePartyCommandCompletion();
		votingPluginProxy.checkVoteParty();
		votingPluginProxy.failNextVoteCacheSave();

		votingPluginProxy.runVotePartyProxyCommandTimeoutForTest();

		assertEquals(java.util.List.of("hung command", "next command"),
				votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().commands());
		assertTrue(votingPluginProxy.getVoteCacheQuarantinedVotePartyProxyEffects().isEmpty());
		assertFalse(votingPluginProxy.retryPendingVotePartyProxyEffectsForTest());
		assertEquals(java.util.List.of("hung command"), votingPluginProxy.getConsoleCommands());

		completion.complete(null);
		assertEquals(java.util.List.of("hung command", "next command"), votingPluginProxy.getConsoleCommands());
		assertTrue(votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().isEmpty());
	}

	@Test
	void committedHttpProxyEffectsRecoverAfterTransportModeChanges() {
		votingPluginProxy.setMethod(BungeeMethod.SOCKETS);
		votingPluginProxy.setVoteCachePendingVotePartyProxyEffects(
				new com.bencodez.votingplugin.proxy.cache.PendingVotePartyProxyEffects(
						"Party time", java.util.List.of("reward all")));

		assertTrue(votingPluginProxy.retryPendingVotePartyProxyEffectsForTest());

		assertEquals(java.util.List.of("Party time"), votingPluginProxy.getBroadcasts());
		assertEquals(java.util.List.of("reward all"), votingPluginProxy.getConsoleCommands());
		assertTrue(votingPluginProxy.getVoteCachePendingVotePartyProxyEffects().isEmpty());
	}

	private void configureHttpVotePartyEffects(String broadcast, java.util.List<String> commands) {
		Mockito.when(votingPluginProxy.getConfig().getVotePartyEnabled()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getVotePartySendToAllServers()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getVotePartyBroadcast()).thenReturn(broadcast);
		Mockito.when(votingPluginProxy.getConfig().getVotePartyBungeeCommands()).thenReturn(commands);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVotePartyVotes(1);
		votingPluginProxy.setCurrentVotePartyVotesRequired(1);
	}

	@Test
	void rolloverProjectionIncludesQueuedVotesAndVotePartyThresholds() {
		Mockito.when(votingPluginProxy.getConfig().getVotePartyEnabled()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getVotePartyIncreaseVotesRequired()).thenReturn(5);
		votingPluginProxy.setVotePartyVotes(8);
		votingPluginProxy.setCurrentVotePartyVotesRequired(10);

		int[] projected = votingPluginProxy.getProjectedVotePartyStateForTest(3);

		assertEquals(1, projected[0]);
		assertEquals(15, projected[1]);
		assertEquals(8, votingPluginProxy.getVotePartyVotes());
		assertEquals(10, votingPluginProxy.getCurrentVotePartyVotesRequired());
	}

	@Test
	void invalidVoteStopsBeforeAnyPersistentRewardCacheOrForwardingState() {
		for (String username : new String[] { "MchtNameOver16xxx", "../MchtTraversal", "Mcht/Slash", "Mcht\\Slash",
				"Mcht Space", "Mcht\tTab", "Mcht\u00E9Unicode" }) {
			VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);

			spyProxy.vote(username, "MCHT", true, true, 0, null, null);

			verify(spyProxy, never()).getUUID(Mockito.anyString());
			verify(spyProxy, never()).addVoteParty();
			verify(spyProxy, never()).getVoteCacheHandler();
			verify(spyProxy, never()).getGlobalMessageProxyHandler();
			verify(proxyMySQL, never()).containsKeyQuery(Mockito.anyString());
			verify(multiProxyHandler, never()).sendMultiProxyEnvelopeAccepted(Mockito.any());
			assertEquals(0, spyProxy.getVotePartyVotes(), username);
			assertTrue(spyProxy.getWarnings().stream().anyMatch(warning -> warning.contains("Rejected vote")), username);
		}
	}

	@Test
	void immediatePluginMessageReportsActualDeliveryResult() {
		votingPluginProxy.setPluginMessageDeliveryResult(false);
		assertFalse(votingPluginProxy.sendPluginMessageImmediately("Server1",
				VotingPluginWire.voteBroadcast("uuid", "Player", "Service", 100L, "", false)));

		votingPluginProxy.setPluginMessageDeliveryResult(true);
		assertFalse(votingPluginProxy.sendPluginMessageImmediately("Server1",
				VotingPluginWire.voteBroadcast("uuid", "Player", "Service", 100L, "", false)));
		assertTrue(votingPluginProxy.sendPluginMessageImmediately("Server2",
				VotingPluginWire.voteBroadcast("uuid", "Player", "Service", 100L, "", false)));
	}

	@Test
	void communicationTestCompletesOnlyForTheCorrelatedBackendReply() throws Exception {
		votingPluginProxy.setMethod(BungeeMethod.MQTT);
		java.util.concurrent.ScheduledExecutorService scheduler = Mockito
				.mock(java.util.concurrent.ScheduledExecutorService.class);
		com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler messageHandler = Mockito
				.mock(com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler.class);
		votingPluginProxy.setSchedulerForTest(scheduler);
		votingPluginProxy.setGlobalMessageProxyHandlerForTest(messageHandler);

		java.util.concurrent.CompletableFuture<VotingPluginProxy.CommunicationTestResult> result = votingPluginProxy
				.testBackendCommunication("Server1", 5000L);
		String requestId = votingPluginProxy.getLastCommunicationTestEnvelope().getFields()
				.get(VotingPluginWire.K_REQUEST_ID);
		assertFalse(result.isDone());

		votingPluginProxy.handleStatusOkayForTest(VotingPluginWire.statusOkay("Server2",
				java.util.UUID.fromString(requestId)));
		assertFalse(result.isDone());
		votingPluginProxy.handleStatusOkayForTest(VotingPluginWire.statusOkay("Server1",
				java.util.UUID.fromString(requestId)));

		VotingPluginProxy.CommunicationTestResult completed = result.get();
		assertTrue(completed.success());
		assertEquals("Server1", completed.server());
		assertEquals("MQTT", completed.method());
		assertTrue(completed.roundTripMillis() >= 0L);
	}

	@Test
	void communicationTestReportsUnavailableWhenTheActiveTransportCannotSend() throws Exception {
		java.util.concurrent.ScheduledExecutorService scheduler = Mockito
				.mock(java.util.concurrent.ScheduledExecutorService.class);
		votingPluginProxy.setSchedulerForTest(scheduler);
		votingPluginProxy.setGlobalMessageProxyHandlerForTest(Mockito
				.mock(com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler.class));
		votingPluginProxy.setCommunicationTestDeliveryResult(false);

		for (BungeeMethod unavailable : new BungeeMethod[] { BungeeMethod.MQTT, BungeeMethod.SOCKETS }) {
			votingPluginProxy.setMethod(unavailable);
			VotingPluginProxy.CommunicationTestResult result = votingPluginProxy
					.testBackendCommunication("Server1", 5000L).get();

			assertFalse(result.success());
			assertEquals("TRANSPORT_UNAVAILABLE", result.code());
			assertEquals(unavailable.name(), result.method());
		}
		Mockito.verifyNoInteractions(scheduler);
	}

	@Test
	void pluginMessagingCommunicationTestExplainsOnlinePlayerRequirement() throws Exception {
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		votingPluginProxy.setGlobalMessageProxyHandlerForTest(Mockito
				.mock(com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler.class));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(false).when(spyProxy).isSomeoneOnlineServer(Mockito.eq("Server1"));

		VotingPluginProxy.CommunicationTestResult result = spyProxy.testBackendCommunication("Server1", 5000L).get();

		assertFalse(result.success());
		assertEquals("PLAYER_REQUIRED", result.code());
	}

	@Test
	void pluginMessagingLegacyLoginUsesTheProxyCurrentServerAndUuid() {
		String uuid = java.util.UUID.randomUUID().toString();
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(uuid).when(spyProxy).getUUID("Player");
		doNothing().when(spyProxy).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());

		spyProxy.handleLoginMessageForTest(VotingPluginWire.login("Player", uuid, "claimed-backend"));

		verify(spyProxy).login("Player", uuid, "Server1");
	}

	@Test
	void pluginMessagingLegacyLoginRejectsMismatchedUuid() {
		String authoritativeUuid = java.util.UUID.randomUUID().toString();
		String claimedUuid = java.util.UUID.randomUUID().toString();
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(authoritativeUuid).when(spyProxy).getUUID("Player");
		doNothing().when(spyProxy).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());

		spyProxy.handleLoginMessageForTest(VotingPluginWire.login("Player", claimedUuid, "Server1"));

		verify(spyProxy, never()).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());
	}

	@Test
	void standaloneTransportLegacyLoginUsesProxyAuthoritativeRoute() {
		String uuid = java.util.UUID.randomUUID().toString();
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.MQTT);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(uuid).when(spyProxy).getUUID("Player");
		doNothing().when(spyProxy).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());

		spyProxy.handleLoginMessageForTest(VotingPluginWire.login("Player", uuid, "Server1"));

		verify(spyProxy).login("Player", uuid, "Server1");
	}

	@Test
	void standaloneTransportLegacyLoginRejectsUnknownServer() {
		String uuid = java.util.UUID.randomUUID().toString();
		votingPluginProxy.setMethod(BungeeMethod.MQTT);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(false).when(spyProxy).isServerValid("unknown-server");
		doNothing().when(spyProxy).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());

		spyProxy.handleLoginMessageForTest(VotingPluginWire.login("Player", uuid, "unknown-server"));

		verify(spyProxy, never()).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());
	}

	@Test
	void standaloneTransportLegacyLoginAcceptsModernToLegacyHandoffUsingProxyRoute() {
		java.util.UUID playerUuid = java.util.UUID.randomUUID();
		java.util.UUID incarnation = java.util.UUID.randomUUID();
		long now = System.currentTimeMillis();
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.MQTT);
		assertTrue(votingPluginProxy.getBackendPlayerPresenceTracker().backendStarted("Server1", incarnation,
				1000L, 1000L, now));
		assertTrue(votingPluginProxy.getBackendPlayerPresenceTracker().playerOnline("Player",
				playerUuid.toString(), "Server1", java.util.UUID.randomUUID(), incarnation, 1000L, 1100L,
				now));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn("Server2").when(spyProxy).getCurrentPlayerServer("Player");
		Mockito.doReturn(playerUuid.toString()).when(spyProxy).getUUID("Player");
		doNothing().when(spyProxy).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());

		spyProxy.handleLoginMessageForTest(
				VotingPluginWire.login("Player", playerUuid.toString(), "Server2"));

		verify(spyProxy).login("Player", playerUuid.toString(), "Server2");
	}

	@Test
	void standaloneTransportLegacyLoginRejectsClaimNotMatchingProxyRoute() {
		String uuid = java.util.UUID.randomUUID().toString();
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.MQTT);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(uuid).when(spyProxy).getUUID("Player");
		doNothing().when(spyProxy).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());

		spyProxy.handleLoginMessageForTest(VotingPluginWire.login("Player", uuid, "Server2"));

		verify(spyProxy, never()).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());
	}

	@Test
	void standaloneTransportLegacyLoginRejectsNameUuidMismatch() {
		String aliceUuid = java.util.UUID.randomUUID().toString();
		String bobUuid = java.util.UUID.randomUUID().toString();
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.MQTT);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(aliceUuid).when(spyProxy).getUUID("Alice");
		doNothing().when(spyProxy).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());

		spyProxy.handleLoginMessageForTest(VotingPluginWire.login("Alice", bobUuid, "Server1"));

		verify(spyProxy, never()).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());
	}

	@Test
	void dedicatedProxyLegacyLoginRequiresConfirmedDestinationPresence() {
		java.util.UUID playerUuid = java.util.UUID.randomUUID();
		java.util.UUID incarnation = java.util.UUID.randomUUID();
		long now = System.currentTimeMillis();
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getDedicatedVotingProxy()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.MQTT);
		assertTrue(votingPluginProxy.getBackendPlayerPresenceTracker().backendStarted("Server1", incarnation,
				1000L, 1000L, now));
		assertTrue(votingPluginProxy.getBackendPlayerPresenceTracker().playerOnline("Player",
				playerUuid.toString(), "Server1", java.util.UUID.randomUUID(), incarnation, 1000L, 1100L,
				now));
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		doNothing().when(spyProxy).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());

		spyProxy.handleLoginMessageForTest(
				VotingPluginWire.login("Player", playerUuid.toString(), "Server2"));
		verify(spyProxy, never()).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());

		spyProxy.handleLoginMessageForTest(
				VotingPluginWire.login("Player", playerUuid.toString(), "Server1"));
		verify(spyProxy).login("Player", playerUuid.toString(), "Server1");
	}

	@Test
	void dedicatedProxyLegacyLoginRejectsUnknownIdentity() {
		String uuid = java.util.UUID.randomUUID().toString();
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getDedicatedVotingProxy()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.MQTT);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		doNothing().when(spyProxy).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());

		spyProxy.handleLoginMessageForTest(VotingPluginWire.login("Player", uuid, "Server1"));

		verify(spyProxy, never()).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());
	}

	@Test
	void pluginMessagingIgnoresExtendedPresenceLogin() {
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		doNothing().when(spyProxy).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());
		java.util.UUID connectionId = java.util.UUID.randomUUID();
		java.util.UUID incarnationId = java.util.UUID.randomUUID();

		spyProxy.handleLoginMessageForTest(VotingPluginWire.login("Player",
				java.util.UUID.randomUUID().toString(), "survival", connectionId, incarnationId, 1000L, 1100L));

		verify(spyProxy, never()).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());
		assertEquals(0, spyProxy.getBackendPlayerPresenceTracker().getOnlinePlayerCount());
	}

	@Test
	void httpModernPresenceRejectsAuthenticatedBackendThatDoesNotMatchProxyRoute() {
		String uuid = java.util.UUID.randomUUID().toString();
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(uuid).when(spyProxy).getUUID("Player");
		var handler = Mockito.mock(com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler.class);
		spyProxy.setGlobalMessageProxyHandlerForTest(handler);
		JsonEnvelope envelope = VotingPluginWire.login("Player", uuid, "Server2", java.util.UUID.randomUUID(),
				java.util.UUID.randomUUID(), 1000L, 1100L);

		spyProxy.handleHttpTransportEnvelopeForTest(new com.bencodez.simpleapi.servercomm.http.HttpProxyTransportServer.ReceivedEnvelope(
				"Server2", java.util.UUID.randomUUID().toString(), envelope));

		verify(handler, never()).onMessage(Mockito.any());
		assertEquals(0, spyProxy.getBackendPlayerPresenceTracker().getOnlinePlayerCount());
	}

	@Test
	void httpModernPresenceAcceptsAuthenticatedBackendMatchingProxyRouteAndUuid() {
		String uuid = java.util.UUID.randomUUID().toString();
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(uuid).when(spyProxy).getUUID("Player");
		var handler = Mockito.mock(com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler.class);
		spyProxy.setGlobalMessageProxyHandlerForTest(handler);
		JsonEnvelope envelope = VotingPluginWire.login("Player", uuid, "Server1", java.util.UUID.randomUUID(),
				java.util.UUID.randomUUID(), 1000L, 1100L);

		spyProxy.handleHttpTransportEnvelopeForTest(new com.bencodez.simpleapi.servercomm.http.HttpProxyTransportServer.ReceivedEnvelope(
				"Server1", java.util.UUID.randomUUID().toString(), envelope));

		verify(handler).onMessage(envelope);
	}

	@Test
	void httpModernPresenceRejectsUuidThatDoesNotMatchProxyPlayer() {
		String authoritativeUuid = java.util.UUID.randomUUID().toString();
		String claimedUuid = java.util.UUID.randomUUID().toString();
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(authoritativeUuid).when(spyProxy).getUUID("Player");
		var handler = Mockito.mock(com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler.class);
		spyProxy.setGlobalMessageProxyHandlerForTest(handler);
		JsonEnvelope envelope = VotingPluginWire.login("Player", claimedUuid, "Server1", java.util.UUID.randomUUID(),
				java.util.UUID.randomUUID(), 1000L, 1100L);

		spyProxy.handleHttpTransportEnvelopeForTest(new com.bencodez.simpleapi.servercomm.http.HttpProxyTransportServer.ReceivedEnvelope(
				"Server1", java.util.UUID.randomUUID().toString(), envelope));

		verify(handler, never()).onMessage(Mockito.any());
		assertEquals(0, spyProxy.getBackendPlayerPresenceTracker().getOnlinePlayerCount());
	}

	@Test
	void httpEnvelopeRejectsServerFieldThatDoesNotMatchAuthenticatedBackend() {
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		var handler = Mockito.mock(com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler.class);
		votingPluginProxy.setGlobalMessageProxyHandlerForTest(handler);
		JsonEnvelope envelope = JsonEnvelope.builder("vote").put(VotingPluginWire.K_SERVER, "Server2").build();

		votingPluginProxy.handleHttpTransportEnvelopeForTest(new com.bencodez.simpleapi.servercomm.http.HttpProxyTransportServer.ReceivedEnvelope(
				"Server1", java.util.UUID.randomUUID().toString(), envelope));

		verify(handler, never()).onMessage(Mockito.any());
	}

	@Test
	void dedicatedVotingProxyRoutesUsingConfirmedBackendPresence() {
		Mockito.when(votingPluginProxy.getConfig().getDedicatedVotingProxy()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.MQTT);
		long now = System.currentTimeMillis();
		java.util.UUID incarnation = java.util.UUID.randomUUID();
		java.util.UUID playerUuid = java.util.UUID.randomUUID();

		assertTrue(votingPluginProxy.getBackendPlayerPresenceTracker().backendStarted("Server2", incarnation,
				1000L, 1000L, now));
		assertTrue(votingPluginProxy.getBackendPlayerPresenceTracker().playerOnline("Player", playerUuid.toString(),
				"Server2", java.util.UUID.randomUUID(), incarnation, 1000L, 1100L, now));

		assertTrue(votingPluginProxy.isPlayerOnlineForVoteRoutingForTest("Player"));
		assertEquals("Server2", votingPluginProxy.getCurrentPlayerServerForVoteRoutingForTest("Player"));
		assertTrue(votingPluginProxy.isSomeoneOnlineServerForVoteRoutingForTest("Server2"));
		assertFalse(votingPluginProxy.isPlayerOnlineForVoteRoutingForTest("Unknown"));
	}

	@Test
	void dedicatedVotingProxyDoesNotUsePluginMessagingPresence() {
		Mockito.when(votingPluginProxy.getConfig().getDedicatedVotingProxy()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);

		assertTrue(votingPluginProxy.isPlayerOnlineForVoteRoutingForTest("Player"));
		assertEquals("Server1", votingPluginProxy.getCurrentPlayerServerForVoteRoutingForTest("Player"));
	}

	@Test
	void dedicatedSnapshotDrainsCachedVotesForConfirmedPlayers() {
		Mockito.when(votingPluginProxy.getConfig().getDedicatedVotingProxy()).thenReturn(true);
		votingPluginProxy.setMethod(BungeeMethod.MQTT);
		long now = System.currentTimeMillis();
		java.util.UUID incarnation = java.util.UUID.randomUUID();
		java.util.UUID playerUuid = java.util.UUID.randomUUID();
		assertTrue(votingPluginProxy.getBackendPlayerPresenceTracker().backendStarted("Server2", incarnation,
				1000L, 1000L, now));
		assertTrue(votingPluginProxy.getBackendPlayerPresenceTracker().playerOnline("Player", playerUuid.toString(),
				"Server2", java.util.UUID.randomUUID(), incarnation, 1000L, 1100L, now));

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		doNothing().when(spyProxy).login(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());
		spyProxy.processDedicatedSnapshotLoginsForTest("Server2", java.util.Collections.emptySet());

		verify(spyProxy).login("Player", playerUuid.toString(), "Server2");
	}

	@Test
	void handoffBlockedBySnapshotCooldownIsRetried() {
		votingPluginProxy.setMethod(BungeeMethod.MQTT);
		com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler messageHandler = Mockito
				.mock(com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler.class);
		votingPluginProxy.setGlobalMessageProxyHandlerForTest(messageHandler);
		long now = System.currentTimeMillis();
		java.util.UUID sourceIncarnation = java.util.UUID.randomUUID();
		java.util.UUID destinationIncarnation = java.util.UUID.randomUUID();
		java.util.UUID playerUuid = java.util.UUID.randomUUID();
		java.util.UUID sourceConnection = java.util.UUID.randomUUID();
		java.util.UUID destinationConnection = java.util.UUID.randomUUID();
		java.util.UUID cooldownRequest = java.util.UUID.randomUUID();

		assertTrue(votingPluginProxy.getBackendPlayerPresenceTracker().backendStarted("Server1", sourceIncarnation,
				1000L, 1000L, now));
		assertTrue(votingPluginProxy.getBackendPlayerPresenceTracker().backendStarted("Server2",
				destinationIncarnation, 2000L, 2000L, now));
		assertTrue(votingPluginProxy.getBackendPlayerPresenceTracker().playerOnline("Player", playerUuid.toString(),
				"Server1", sourceConnection, sourceIncarnation, 1000L, 1100L, now));
		assertEquals(cooldownRequest, votingPluginProxy.getBackendPlayerPresenceTracker().beginSnapshot("Server2",
				cooldownRequest, destinationIncarnation, 2000L, now));
		assertTrue(votingPluginProxy.getBackendPlayerPresenceTracker().applySnapshotChunk("Server2", cooldownRequest,
				0, 1, java.util.List.of(), destinationIncarnation, 2000L, 2100L, now));

		votingPluginProxy.handleLoginMessageForTest(VotingPluginWire.login("Player", playerUuid.toString(), "Server2",
				destinationConnection, destinationIncarnation, 2000L, 2200L));

		assertEquals(1, votingPluginProxy.getPendingPresenceHandoffCountForTest());
		verify(messageHandler, never()).sendMessage(Mockito.anyString(), Mockito.anyInt(), Mockito.any());

		votingPluginProxy.retryPendingPresenceHandoffsForTest(now + 30001L);

		verify(messageHandler).sendMessage(Mockito.eq("Server2"), Mockito.eq(1), Mockito.any());
		assertEquals(1, votingPluginProxy.getPendingPresenceHandoffCountForTest());
	}

	@Test
	void presenceTransportRequestsBackendResyncFiveSecondsAfterProxyStart() {
		votingPluginProxy.setMethod(BungeeMethod.MQTT);
		java.util.concurrent.ScheduledExecutorService scheduler = Mockito
				.mock(java.util.concurrent.ScheduledExecutorService.class);
		com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler messageHandler = Mockito
				.mock(com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler.class);
		votingPluginProxy.setSchedulerForTest(scheduler);
		votingPluginProxy.setGlobalMessageProxyHandlerForTest(messageHandler);
		org.mockito.ArgumentCaptor<Runnable> task = org.mockito.ArgumentCaptor.forClass(Runnable.class);

		votingPluginProxy.scheduleBackendPresenceStartupResyncForTest();

		verify(scheduler).schedule(task.capture(), Mockito.eq(5L),
				Mockito.eq(java.util.concurrent.TimeUnit.SECONDS));
		task.getValue().run();

		org.mockito.ArgumentCaptor<String> targets = org.mockito.ArgumentCaptor.forClass(String.class);
		org.mockito.ArgumentCaptor<com.bencodez.simpleapi.servercomm.codec.JsonEnvelope> envelopes = org.mockito.ArgumentCaptor
				.forClass(com.bencodez.simpleapi.servercomm.codec.JsonEnvelope.class);
		verify(messageHandler, Mockito.times(2)).sendMessage(targets.capture(), Mockito.anyInt(), envelopes.capture());
		assertEquals(java.util.Set.of("Server1", "Server2"), new java.util.HashSet<>(targets.getAllValues()));
		for (com.bencodez.simpleapi.servercomm.codec.JsonEnvelope envelope : envelopes.getAllValues()) {
			VotingPluginWire.PresenceResyncRequest request = VotingPluginWire.readPresenceResyncRequest(envelope);
			assertEquals(VotingPluginWire.SUB_PRESENCE_RESYNC_REQUEST, envelope.getSubChannel());
			assertTrue(java.util.Set.of("Server1", "Server2").contains(request.server));
			assertTrue(request.requestId != null);
			assertTrue(request.requestedAt > 0L);
		}
	}

	@Test
	void pluginMessagingDoesNotSchedulePresenceStartupResync() {
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		java.util.concurrent.ScheduledExecutorService scheduler = Mockito
				.mock(java.util.concurrent.ScheduledExecutorService.class);
		votingPluginProxy.setSchedulerForTest(scheduler);

		votingPluginProxy.scheduleBackendPresenceStartupResyncForTest();

		Mockito.verifyNoInteractions(scheduler);
	}

	@Test
	void pluginMessagingCapabilityProbeSkipsServersWithoutPlayerCarrier() throws Exception {
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		votingPluginProxy.setAvailableServers("Server1", "Server2");
		com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler messageHandler = Mockito
				.mock(com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler.class);
		votingPluginProxy.setGlobalMessageProxyHandlerForTest(messageHandler);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(false).when(spyProxy).isSomeoneOnlineServer("Server1");
		Mockito.doReturn(true).when(spyProxy).isSomeoneOnlineServer("Server2");

		java.lang.reflect.Method probe = VotingPluginProxy.class
				.getDeclaredMethod("probeReliableVoteDeliveryCapabilities");
		probe.setAccessible(true);
		ReflectiveAccess.invoke(probe, spyProxy, new Object[]{});

		org.mockito.ArgumentCaptor<String> target = org.mockito.ArgumentCaptor.forClass(String.class);
		org.mockito.ArgumentCaptor<JsonEnvelope> envelope = org.mockito.ArgumentCaptor.forClass(JsonEnvelope.class);
		verify(messageHandler).sendMessage(target.capture(), Mockito.eq(1), envelope.capture());
		assertEquals("Server2", target.getValue());
		assertEquals(VotingPluginWire.SUB_STATUS, envelope.getValue().getSubChannel());
		assertEquals("Server2", envelope.getValue().getFields().get(VotingPluginWire.K_SERVER));
		Mockito.verifyNoMoreInteractions(messageHandler);
	}

	@Test
	void standaloneMysqlBroadcastReportsTransportFailure() throws Exception {
		MySqlMessenger messenger = Mockito.mock(MySqlMessenger.class);
		Mockito.doThrow(new java.sql.SQLException("send failed")).when(messenger)
				.sendToBackend(Mockito.eq("Server1"), Mockito.any());
		votingPluginProxy.setMethod(BungeeMethod.MYSQL);
		votingPluginProxy.setProxyMysqlMessenger(messenger);

		assertFalse(votingPluginProxy.sendProxyBroadcastImmediately("Server1",
				VotingPluginWire.voteBroadcast("uuid", "Player", "Service", 100L, "", false)));
	}

	@Test
	void automaticTimeChangeControlsAreGranular() {
		Mockito.when(votingPluginProxy.getConfig().getAutomaticTimeChangeDay()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getAutomaticTimeChangeWeek()).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getAutomaticTimeChangeMonth()).thenReturn(true);

		assertTrue(votingPluginProxy.isAutomaticTimeChangeEnabled(TimeType.DAY));
		assertFalse(votingPluginProxy.isAutomaticTimeChangeEnabled(TimeType.WEEK));
		assertTrue(votingPluginProxy.isAutomaticTimeChangeEnabled(TimeType.MONTH));
	}

	@Test
	void disabledAutomaticMonthChangeSkipsGlobalProcessingButManualStillRuns() {
		Mockito.when(votingPluginProxy.getConfig().getAutomaticTimeChangeMonth()).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getGlobalDataEnabled()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getVoteCacheTime()).thenReturn(-1);
		votingPluginProxy.setAvailableServers();

		votingPluginProxy.getBungeeTimeChecker().timeChanged(TimeType.MONTH, false, true, true);
		verify(globalDataHandler, never()).onTimeChange(TimeType.MONTH);

		votingPluginProxy.getBungeeTimeChecker().timeChanged(TimeType.MONTH, true, true, true);
		verify(globalDataHandler).onTimeChange(TimeType.MONTH);
	}

	@Test
	void rolloverCompletesBeforeVoteDataLoadsAndRejectedVoteDoesNotBroadcast() {
		votingPluginProxy.setPlayerOnline(false);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getGlobalDataEnabled()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getProxyBroadcastEnabled()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getProxyBroadcastOfflineMode()).thenReturn("FORWARD");
		Mockito.when(proxyMySQL.containsKeyQuery(Mockito.anyString())).thenReturn(true);
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenReturn(new java.util.ArrayList<>());
		Mockito.when(globalDataHandler.isTimeChangedHappened()).thenReturn(true, false);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(false).when(spyProxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(),
				Mockito.anyString(), Mockito.any(), Mockito.anyBoolean());

		spyProxy.vote("Player", "Service", true, true, 0, null, null);

		org.mockito.InOrder order = Mockito.inOrder(globalDataHandler, proxyMySQL, spyProxy);
		order.verify(globalDataHandler).isTimeChangedHappened();
		order.verify(globalDataHandler).checkForFinishedTimeChanges();
		order.verify(globalDataHandler).isTimeChangedHappened();
		order.verify(proxyMySQL).getExactQuery(Mockito.any());
		order.verify(spyProxy).checkVoteDelay(Mockito.anyString(), Mockito.eq("Player"), Mockito.eq("Service"),
				Mockito.any(), Mockito.eq(true));
		verify(spyProxy, never()).sendPluginMessageData(Mockito.anyString(), Mockito.anyString(), Mockito.any(),
				Mockito.anyBoolean());
	}

	@Test
	void liveDelayRejectionRetriesWhenDurableDeliveryCannotBeAdmitted() {
		votingPluginProxy.setPlayerOnline(true);
		votingPluginProxy.setAvailableServers("Server1");
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getPrimaryServer()).thenReturn(true);
		Mockito.when(proxyMySQL.containsKeyQuery(Mockito.anyString())).thenReturn(true);
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenReturn(new java.util.ArrayList<>());
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(false).when(spyProxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(),
				Mockito.anyString(), Mockito.any(), Mockito.anyBoolean());

		assertThrows(VotingPluginProxy.VoteRetryException.class,
				() -> spyProxy.vote("Player", "Service", true, false, 0, null, null));
	}

	@Test
	void cappedDelayRejectionHasDurableNotificationOwnershipAndDoesNotBlockQueue() throws Exception {
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		votingPluginProxy.setAvailableServers("Server1");
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		Mockito.when(proxyMySQL.containsKeyQuery(Mockito.anyString())).thenReturn(true);
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenReturn(new java.util.ArrayList<>());
		VotingPluginProxyTestImpl proxy = Mockito.spy(votingPluginProxy);
		// Force the reliable outbox admission path with one backend at the actual cap.
		java.lang.reflect.Field legacy = VotingPluginProxy.class.getDeclaredField("legacyVoteDeliveryServers");
		legacy.setAccessible(true);
		((java.util.Set<?>) legacy.get(proxy)).clear();
		VoteCacheHandler cache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		Mockito.doReturn(cache).when(proxy).getVoteCacheHandler();
		Mockito.when(cache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(cache.addTimeVoteToCache(Mockito.any())).thenAnswer(invocation -> queue.add(invocation.getArgument(0)));
		Mockito.when(cache.updateTimeVote(Mockito.any())).thenReturn(true);
		Mockito.when(cache.removeTimeVote(Mockito.any())).thenAnswer(invocation -> queue.remove(invocation.getArgument(0)));
		Mockito.doReturn(false, true).when(proxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(),
				Mockito.anyString(), Mockito.any(), Mockito.anyBoolean());
		java.util.UUID id = java.util.UUID.randomUUID();
		String playerId = java.util.UUID.randomUUID().toString();

		com.bencodez.votingplugin.tests.proxy.ReliableVoteDeliveryOutboxAccess outbox =
				new com.bencodez.votingplugin.tests.proxy.ReliableVoteDeliveryOutboxAccess(temporaryDirectory.resolve("delay-outbox.dat"));
		int cap = com.bencodez.votingplugin.tests.proxy.ReliableVoteDeliveryOutboxAccess.MAX_ENTRIES_PER_SERVER;
		java.util.UUID first = new java.util.UUID(1L, 0L);
		for (int i = 0; i < cap; i++) {
			assertTrue(outbox.offer("Server1", VotingPluginWire.vote("Player", playerId, "Service", 100L,
					true, true, "", new java.util.UUID(1L, i), false, false, 1, 1)));
		}
		java.lang.reflect.Field field = VotingPluginProxy.class.getDeclaredField("reliableVoteDeliveryOutbox");
		field.setAccessible(true);
		field.set(proxy, outbox.delegate());
		java.util.concurrent.ScheduledExecutorService scheduler = Mockito.mock(java.util.concurrent.ScheduledExecutorService.class);
		proxy.setSchedulerForTest(scheduler);
		proxy.vote("Player", "Service", true, false, 0, null, playerId, id);
		org.mockito.ArgumentCaptor<Runnable> scheduled = org.mockito.ArgumentCaptor.forClass(Runnable.class);
		verify(scheduler).schedule(scheduled.capture(), Mockito.eq(5L), Mockito.eq(java.util.concurrent.TimeUnit.SECONDS));
		VoteTimeQueue rejected = queue.remove();
		assertTrue(rejected.isDelayRejected());
		assertEquals(id, rejected.getVoteId());
		assertFalse(rejected.hasPendingHttpBroadcastDeliveryIds());

		// Reconstruct exactly the persisted notification-only marker (SQL/JSON use this codec).
		VoteTimeQueue restored = new VoteTimeQueue(id, rejected.getName(), rejected.getService(),
				rejected.getTime(), false, java.util.Set.of(), java.util.Set.of(), rejected.getTotals(), false,
				rejected.getUuid(), VoteTimeQueue.decodeHttpBroadcastDeliveryIds(rejected.encodeHttpBroadcastDeliveryIds()));
		assertTrue(restored.isDelayRejected());
		queue.add(restored);
		VoteTimeQueue later = new VoteTimeQueue(java.util.UUID.randomUUID(), "OtherPlayer", "Service", 101L);
		later.setProcessed(true);
		queue.add(later);
		// A live notification retry must not prematurely replay the ordinary rollover queue.
		scheduled.getValue().run();
		assertTrue(queue.contains(restored));
		assertTrue(queue.contains(later));
		proxy.processQueue();
		assertTrue(queue.contains(restored));
		assertFalse(queue.contains(later));

		assertTrue(outbox.acknowledgeCompletion("Server1", first, VotingPluginWire.SUB_VOTE));
		assertTrue(outbox.acknowledgeReceiptRelease("Server1", first, VotingPluginWire.SUB_VOTE));
		proxy.processQueue();
		assertTrue(queue.isEmpty());
		assertTrue(outbox.find("Server1", id, VotingPluginWire.SUB_VOTE_DELAY_REJECTED).isPresent());
		assertEquals(cap, outbox.size());
		verify(proxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(), Mockito.anyString(), Mockito.any(),
				Mockito.anyBoolean());
		verify(proxy, never()).addVoteParty();
	}

	@Test
	void rejectionDecisionSurvivesLiveRetryAndShutdownSnapshotWhenCacheWriteFails() throws Exception {
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		Mockito.when(votingPluginProxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getOnlineMode()).thenReturn(true);
		Mockito.when(proxyMySQL.containsKeyQuery(Mockito.anyString())).thenReturn(true);
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenReturn(new java.util.ArrayList<>());
		VotingPluginProxyTestImpl proxy = Mockito.spy(votingPluginProxy);
		java.lang.reflect.Field legacy = VotingPluginProxy.class.getDeclaredField("legacyVoteDeliveryServers");
		legacy.setAccessible(true);
		((java.util.Set<?>) legacy.get(proxy)).clear();
		VoteCacheHandler cache = Mockito.mock(VoteCacheHandler.class);
		Mockito.doReturn(cache).when(proxy).getVoteCacheHandler();
		Mockito.when(cache.getTimeChangeQueue()).thenReturn(new java.util.concurrent.ConcurrentLinkedQueue<>());
		Mockito.when(cache.addTimeVoteToCache(Mockito.any())).thenReturn(false);
		Mockito.doReturn(false, true).when(proxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(),
				Mockito.anyString(), Mockito.any(), Mockito.anyBoolean());
		java.util.UUID id = java.util.UUID.randomUUID();
		String playerId = java.util.UUID.randomUUID().toString();
		assertThrows(VotingPluginProxy.VoteRetryException.class,
				() -> proxy.vote("Player", "Service", true, false, 0, null, playerId, id));
		VoteTimeQueue snapshot = proxy.snapshotIncomingVoteForRestart(new PendingIncomingVote(id, "Player", "Service", 100L));
		assertTrue(snapshot.isDelayRejected());
		assertEquals(playerId, snapshot.getUuid());

		com.bencodez.votingplugin.tests.proxy.ReliableVoteDeliveryOutboxAccess outbox =
				new com.bencodez.votingplugin.tests.proxy.ReliableVoteDeliveryOutboxAccess(temporaryDirectory.resolve("retry-outbox.dat"));
		java.lang.reflect.Field field = VotingPluginProxy.class.getDeclaredField("reliableVoteDeliveryOutbox");
		field.setAccessible(true);
		field.set(proxy, outbox.delegate());
		proxy.vote("Player", "Service", true, false, 0, null, playerId, id);
		assertTrue(outbox.find("Server1", id, VotingPluginWire.SUB_VOTE_DELAY_REJECTED).isPresent());
		verify(proxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(), Mockito.anyString(), Mockito.any(),
				Mockito.anyBoolean());
		verify(proxy, never()).addVoteParty();
	}

	@TestFactory
	java.util.stream.Stream<DynamicTest> rejectedLiveRetryTransfersOnlyToDurableOwner() {
		return java.util.stream.Stream.of("journal", "new cache row", "existing cache row", "blocked notification")
				.map(owner -> DynamicTest.dynamicTest(owner, () -> {
					VotingPluginProxyTestImpl original = new VotingPluginProxyTestImpl();
					original.setMethod(BungeeMethod.PLUGINMESSAGING);
					original.setProxyMySQL(proxyMySQL);
					Mockito.when(original.getConfig().getBungeeManageTotals()).thenReturn(true);
					Mockito.when(original.getConfig().getOnlineMode()).thenReturn(true);
					Mockito.when(proxyMySQL.containsKeyQuery(Mockito.anyString())).thenReturn(true);
					Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenReturn(new java.util.ArrayList<>());
					VotingPluginProxyTestImpl proxy = Mockito.spy(original);
					VoteCacheHandler cache = Mockito.mock(VoteCacheHandler.class);
					java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
					Mockito.doReturn(cache).when(proxy).getVoteCacheHandler();
					Mockito.when(cache.getTimeChangeQueue()).thenReturn(queue);
					Mockito.when(cache.addTimeVoteToCache(Mockito.any())).thenReturn(false);
					Mockito.doReturn(false, true).when(proxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(),
							Mockito.anyString(), Mockito.any(), Mockito.anyBoolean());
					java.util.UUID id = java.util.UUID.randomUUID();
					String playerId = java.util.UUID.randomUUID().toString();
					PendingIncomingVote incoming = new PendingIncomingVote(id, "Player", "Service", 100L);
					assertThrows(VotingPluginProxy.VoteRetryException.class,
							() -> proxy.vote("Player", "Service", true, false, 0, null, playerId, id));
					assertTrue(proxy.snapshotIncomingVoteForRestart(incoming).isDelayRejected());
					assertFalse(proxy.retainIncomingVoteForRestart(incoming));
					assertThrows(IllegalStateException.class, proxy::prepareForRuntimeReplacement);

					if ("journal".equals(owner)) {
						proxy.confirmEmergencyDelayRejectionsRetained(java.util.List.of(
								new VoteTimeQueue(id, "Player", "Service", 100L)));
						assertTrue(proxy.snapshotIncomingVoteForRestart(incoming).isDelayRejected());
						com.bencodez.votingplugin.proxy.PendingIncomingVoteJournal journal =
								new com.bencodez.votingplugin.proxy.PendingIncomingVoteJournal(
										temporaryDirectory.resolve("rejected-lifecycle"));
						journal.merge(java.util.List.of(proxy.snapshotIncomingVoteForRestart(incoming)));
						java.util.List<VoteTimeQueue> retained = journal.load();
						assertTrue(retained.get(0).isDelayRejected());
						proxy.confirmEmergencyDelayRejectionsRetained(retained);
					} else if ("new cache row".equals(owner)) {
						Mockito.when(cache.addTimeVoteToCache(Mockito.any())).thenAnswer(
								invocation -> queue.add(invocation.getArgument(0)));
						assertTrue(proxy.retainIncomingVoteForRestart(incoming));
						assertTrue(queue.element().isDelayRejected());
					} else {
						VoteTimeQueue retained = proxy.snapshotIncomingVoteForRestart(incoming);
						queue.add(retained);
						Mockito.when(cache.updateTimeVote(retained)).thenReturn(false, true);
						if ("existing cache row".equals(owner)) {
							assertFalse(proxy.retainIncomingVoteForRestart(incoming));
							assertTrue(proxy.snapshotIncomingVoteForRestart(incoming).isDelayRejected());
							assertTrue(proxy.retainIncomingVoteForRestart(incoming));
						} else {
							assertThrows(VotingPluginProxy.VoteRetryException.class,
									() -> proxy.vote("Player", "Service", true, false, 0, null, playerId, id));
							assertTrue(proxy.snapshotIncomingVoteForRestart(incoming).isDelayRejected());
							proxy.vote("Player", "Service", true, false, 0, null, playerId, id);
						}
						assertTrue(queue.contains(retained));
						assertTrue(retained.isDelayRejected());
						assertFalse(retained.isDeliveryStateDirty());
					}
					assertFalse(proxy.snapshotIncomingVoteForRestart(incoming).isDelayRejected());
					org.junit.jupiter.api.Assertions.assertDoesNotThrow(proxy::prepareForRuntimeReplacement);
					verify(proxy, never()).addVoteParty();
					verify(proxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(),
							Mockito.anyString(), Mockito.any(), Mockito.anyBoolean());
				}));
	}

	@Test
	void processedRejectedRowWithOldBroadcastIdsIsCleanedWithoutSending() {
		VoteCacheHandler cache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		VoteTimeQueue rejection = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L);
		rejection.markDelayRejected();
		rejection.setHttpBroadcastDeliveryId("backend-a", java.util.UUID.randomUUID().toString());
		rejection.setProcessed(true);
		rejection.setDeliveryStateDirty(false);
		queue.add(rejection);
		Mockito.when(cache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(cache.updateTimeVote(rejection)).thenReturn(true);
		Mockito.when(cache.removeTimeVote(rejection)).thenAnswer(invocation -> queue.remove(rejection));
		VotingPluginProxyTestImpl proxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(cache).when(proxy).getVoteCacheHandler();
		proxy.processQueue();
		assertTrue(queue.isEmpty());
		assertFalse(rejection.hasPendingHttpBroadcastDeliveryIds());
		assertTrue(rejection.isDelayRejected());
		verify(cache).updateTimeVote(rejection);
		verify(proxy, never()).addVoteParty();
	}

	@Test
	void dirtyExistingRejectionIsPersistedAtShutdownEvenWithoutLiveRetry() {
		VoteCacheHandler cache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		VoteTimeQueue rejection = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L);
		rejection.setTimedVoteCacheRowId(42);
		rejection.markDelayRejected();
		queue.add(rejection);
		Mockito.when(cache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(cache.updateTimeVote(rejection)).thenReturn(false, true);
		VotingPluginProxyTestImpl proxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(cache).when(proxy).getVoteCacheHandler();
		proxy.onDisable(false);
		assertFalse(rejection.isDeliveryStateDirty());
		assertTrue(rejection.isDelayRejected());
		verify(cache, Mockito.atLeast(2)).updateTimeVote(rejection);
		verify(proxy, never()).addVoteParty();
	}

	@Test
	void fullLiveRetryMapDoesNotEvaluateFreshDelayDecision() throws Exception {
		VotingPluginProxyTestImpl proxy = Mockito.spy(votingPluginProxy);
		VoteCacheHandler cache = Mockito.mock(VoteCacheHandler.class);
		Mockito.doReturn(cache).when(proxy).getVoteCacheHandler();
		Mockito.when(cache.getTimeChangeQueue()).thenReturn(new java.util.concurrent.ConcurrentLinkedQueue<>());
		Mockito.when(proxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(proxy.getConfig().getOnlineMode()).thenReturn(true);
		Mockito.when(proxyMySQL.containsKeyQuery(Mockito.anyString())).thenReturn(true);
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenReturn(new java.util.ArrayList<>());
		java.lang.reflect.Field limit = VotingPluginProxy.class.getDeclaredField("MAX_LIVE_VOTE_RETRIES");
		limit.setAccessible(true);
		java.lang.reflect.Field retries = VotingPluginProxy.class.getDeclaredField("liveVoteRetries");
		retries.setAccessible(true);
		@SuppressWarnings("unchecked")
		java.util.Map<java.util.UUID, Object> map = (java.util.Map<java.util.UUID, Object>) retries.get(proxy);
		for (int i = 0; i < limit.getInt(null); i++) map.put(new java.util.UUID(1L, i), null);
		assertThrows(VotingPluginProxy.VoteRetryException.class,
				() -> proxy.vote("Player", "Service", true, false, 0, null,
						java.util.UUID.randomUUID().toString(), java.util.UUID.randomUUID()));
		verify(proxy, never()).checkVoteDelay(Mockito.anyString(), Mockito.anyString(),
				Mockito.anyString(), Mockito.any(), Mockito.anyBoolean());
	}

	@Test
	void completedDeferredReceiptRetrySettlesWithoutReplayingVote() throws Exception {
		VoteCacheHandler cache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		Mockito.when(cache.getTimeChangeQueue()).thenReturn(queue);
		VotingPluginProxyTestImpl proxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(cache).when(proxy).getVoteCacheHandler();
		java.util.UUID id = java.util.UUID.randomUUID();
		String playerId = java.util.UUID.randomUUID().toString();
		// A primary-side rejection was durably deferred, but binding its receiver receipt failed.
		Mockito.when(proxy.getConfig().getBungeeManageTotals()).thenReturn(true);
		Mockito.when(proxy.getConfig().getOnlineMode()).thenReturn(true);
		Mockito.when(proxyMySQL.containsKeyQuery(Mockito.anyString())).thenReturn(true);
		Mockito.when(proxyMySQL.getExactQuery(Mockito.any())).thenReturn(new java.util.ArrayList<>());
		Mockito.doReturn(false).when(proxy).checkVoteDelay(Mockito.anyString(), Mockito.anyString(),
				Mockito.anyString(), Mockito.any(), Mockito.anyBoolean());
		proxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		java.lang.reflect.Field legacy = VotingPluginProxy.class.getDeclaredField("legacyVoteDeliveryServers");
		legacy.setAccessible(true);
		((java.util.Set<?>) legacy.get(proxy)).clear();
		Mockito.when(cache.addTimeVoteToCache(Mockito.any())).thenAnswer(invocation -> queue.add(invocation.getArgument(0)));
		Mockito.when(cache.updateTimeVote(Mockito.any())).thenReturn(false);
		java.lang.reflect.Method receive = VotingPluginProxy.class.getDeclaredMethod("receiveMultiProxyVote",
				String.class, String.class, boolean.class, boolean.class, long.class,
				com.bencodez.votingplugin.proxy.VoteTotalsSnapshot.class, String.class, java.util.UUID.class, String.class);
		receive.setAccessible(true);
		ReflectiveAccess.invoke(receive, proxy, new Object[]{"Player", "Service", true, false, 100L, null, playerId, id, "origin"});
		java.lang.reflect.Field retries = VotingPluginProxy.class.getDeclaredField("multiProxyVoteRetries");
		retries.setAccessible(true);
		java.util.Map<?, ?> pending = (java.util.Map<?, ?>) retries.get(proxy);
		assertTrue(pending.containsKey(id));
		assertTrue(queue.element().isDelayRejected());
		queue.clear();
		Mockito.when(cache.hasMultiProxyVoteCompletion(id)).thenReturn(true);
		// The completion tombstone proves the queue already settled.
		((Runnable) pending.get(id)).run();
		assertFalse(pending.containsKey(id));
		verify(proxy, never()).addVoteParty();
	}

	@Test
	void acceptedTimeChangeVoteReservesItsDelaySlot() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		queue.add(new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", System.currentTimeMillis()));
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.getVotes(Mockito.anyString())).thenReturn(new java.util.ArrayList<>());

		Mockito.when(votingPluginProxy.getConfig().getWaitUntilVoteDelaySites()).thenReturn(java.util.List.of("Site"));
		Mockito.when(votingPluginProxy.getConfig().getWaitUntilVoteDelayService("Site")).thenReturn("Service");
		Mockito.when(votingPluginProxy.getConfig().getWaitUntilVoteDelayVoteDelay("Site")).thenReturn(1);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		assertFalse(spyProxy.checkVoteDelay("player-uuid", "Player", "Service", new java.util.ArrayList<>(), true));
		assertTrue(spyProxy.checkVoteDelay("player-uuid", "Player", "Service", new java.util.ArrayList<>(), false));
		queue.peek().markDelayRejected();
		assertTrue(spyProxy.checkVoteDelay("player-uuid", "Player", "Service", new java.util.ArrayList<>(), true));
	}

	@Test
	void terminalRolloverReplayIsRemovedBeforeLaterEntries() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		VoteTimeQueue invalid = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Invalid\\Service", 100L);
		queue.add(invalid);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.removeTimeVote(invalid)).thenAnswer(invocation -> queue.remove(invalid));

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		spyProxy.processQueue();

		assertTrue(queue.isEmpty());
		verify(voteCache).removeTimeVote(invalid);
	}

	@Test
	void durablyProcessedRolloverVoteIsDeletedWithoutReplay() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		VoteTimeQueue processed = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Invalid\\Service", 100L,
				false, java.util.Collections.emptySet(), java.util.Collections.emptySet(), "totals", true);
		queue.add(processed);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.removeTimeVote(processed)).thenAnswer(invocation -> {
			queue.remove(processed);
			return true;
		});

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		spyProxy.processQueue();

		assertTrue(queue.isEmpty());
		verify(spyProxy, never()).getUUID(Mockito.anyString());
		verify(voteCache).removeTimeVote(processed);
	}

	@Test
	void processedRolloverVoteIsRetainedUntilStableHttpBroadcastDeliveryCompletes() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		String deliveryId = "00000000-0000-0000-0000-000000000167";
		VoteTimeQueue processed = new VoteTimeQueue(java.util.UUID.randomUUID(), "Player", "Service", 100L, true,
				java.util.Set.of("Server1"), java.util.Collections.emptySet(), "totals", true, "player-uuid",
				java.util.Map.of("Server1", deliveryId));
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		queue.add(processed);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.updateTimeVote(processed)).thenReturn(true);
		Mockito.when(voteCache.removeTimeVote(processed)).thenAnswer(invocation -> queue.remove(processed));
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.processQueue();

		assertTrue(queue.isEmpty());
		assertFalse(processed.hasPendingHttpBroadcastDeliveryIds());
		verify(voteCache).updateTimeVote(processed);
		verify(voteCache).removeTimeVote(processed);
		verify(spyProxy, never()).getUUID(Mockito.anyString());
	}

	@Test
	void pendingServerBroadcastRetriesBeforeOfflineRewardDelivery() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(voteCache.prepareCachedVoteBatch(Mockito.anyString(), Mockito.anyBoolean(),
				Mockito.anyCollection(), Mockito.anyInt())).thenReturn(true);
		OfflineBungeeVote vote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "player-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1"),
				java.util.Collections.emptySet(), false);
		Mockito.when(voteCache.hasVotes("Server1")).thenReturn(true);
		Mockito.when(voteCache.getVotes("Server1"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(vote)));
		Mockito.when(voteCache.updateServerVote("Server1", vote)).thenReturn(true);

		votingPluginProxy.setPlayerOnline(false);
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers())
				.thenReturn(java.util.Collections.emptyList());
		Mockito.when(votingPluginProxy.getConfig().getWaitForUserOnline()).thenReturn(true);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.checkCachedVotes("Server1");

		assertTrue(vote.isProxyBroadcastComplete());
		assertTrue(vote.isBroadcastForwarded());
		assertFalse(vote.isRewardDelivered());
		verify(voteCache).updateServerVote("Server1", vote);
	}

	@Test
	void acceptedCachedRewardRetainsAmbiguousStandaloneBroadcastWithoutRebroadcasting() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(voteCache.prepareCachedVoteBatch(Mockito.anyString(), Mockito.anyBoolean(),
				Mockito.anyCollection(), Mockito.anyInt())).thenReturn(true);
		OfflineBungeeVote vote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "player-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1"),
				java.util.Collections.emptySet(), false, java.util.Collections.emptyMap(),
				java.util.Map.of("Server1", "00000000-0000-0000-0000-000000000170"));
		Mockito.when(voteCache.hasVotes("Server1")).thenReturn(true);
		Mockito.when(voteCache.getVotes("Server1"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(vote)));
		Mockito.when(voteCache.updateServerVote("Server1", vote)).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers()).thenReturn(java.util.Collections.emptyList());
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		votingPluginProxy.setStableHttpDeliveryResults(false, true);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.checkCachedVotes("Server1");

		assertTrue(vote.isRewardDelivered());
		assertFalse(vote.isProxyBroadcastComplete());
		assertEquals("false", spyProxy.getLastVoteEnvelope().getFields()
				.get(VotingPluginWire.K_BUNGEE_BROADCAST));
		verify(voteCache).updateServerVote("Server1", vote);
		verify(voteCache).removeServerVotes(Mockito.eq("Server1"), Mockito.argThat(java.util.List::isEmpty));
	}

	@Test
	void rejectedHttpQueueDeliveryRetainsCachedServerVote() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(voteCache.prepareCachedVoteBatch(Mockito.anyString(), Mockito.anyBoolean(),
				Mockito.anyCollection(), Mockito.anyInt())).thenReturn(true);
		OfflineBungeeVote vote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "player-uuid",
				"Service", 100L, true, "totals");
		Mockito.when(voteCache.hasVotes("Server1")).thenReturn(true);
		Mockito.when(voteCache.getVotes("Server1"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(vote)));
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers())
				.thenReturn(java.util.Collections.emptyList());
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(false);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.checkCachedVotes("Server1");

		verify(voteCache).removeServerVotes(Mockito.eq("Server1"),
				Mockito.argThat(java.util.List::isEmpty));
	}

	@Test
	void rejectedHttpQueueDeliveryRetainsCachedOnlineVote() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(voteCache.prepareCachedVoteBatch(Mockito.anyString(), Mockito.anyBoolean(),
				Mockito.anyCollection(), Mockito.anyInt())).thenReturn(true);
		OfflineBungeeVote vote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "player-uuid",
				"Service", 100L, true, "totals");
		Mockito.when(voteCache.hasOnlineVotes("player-uuid")).thenReturn(true);
		Mockito.when(voteCache.getOnlineVotes("player-uuid"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(vote)));
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers())
				.thenReturn(java.util.Collections.emptyList());
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(false);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.checkOnlineVotes("Player", "player-uuid", "Server1");

		assertFalse(vote.isRewardDelivered());
		verify(voteCache, never()).removeOnlineVote("player-uuid", vote);
		verify(multiProxyHandler, never()).sendClearVote(Mockito.anyString(), Mockito.anyString());
	}

	@Test
	void acceptedOnlineRewardRetainsAmbiguousStandaloneBroadcastWithoutRebroadcasting() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		Mockito.when(voteCache.prepareCachedVoteBatch(Mockito.anyString(), Mockito.anyBoolean(),
				Mockito.anyCollection(), Mockito.anyInt())).thenReturn(true);
		OfflineBungeeVote vote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "player-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1"),
				java.util.Collections.emptySet(), false, java.util.Collections.emptyMap(),
				java.util.Map.of("Server1", "00000000-0000-0000-0000-000000000171"));
		Mockito.when(voteCache.hasOnlineVotes("player-uuid")).thenReturn(true);
		Mockito.when(voteCache.getOnlineVotes("player-uuid"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(vote)));
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers()).thenReturn(java.util.Collections.emptyList());
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);
		votingPluginProxy.setStableHttpDeliveryResults(false, true);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.checkOnlineVotes("Player", "player-uuid", "Server1");

		assertTrue(vote.isRewardDelivered());
		assertFalse(vote.isProxyBroadcastComplete());
		assertEquals("false", spyProxy.getLastVoteEnvelope().getFields()
				.get(VotingPluginWire.K_BUNGEE_BROADCAST));
		verify(voteCache, never()).removeOnlineVote("player-uuid", vote);
	}

	@Test
	void pendingOnlineBroadcastRetriesWhenTargetGainsAnyCarrier() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote vote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "OfflineVoter", "voter-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1"),
				java.util.Collections.emptySet(), false);
		Mockito.when(voteCache.getOnlineVoteUUIDs()).thenReturn(java.util.Set.of("voter-uuid"));
		Mockito.when(voteCache.getOnlineVotes("voter-uuid"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(vote)));
		Mockito.when(voteCache.updateOnlineVote("voter-uuid", vote)).thenReturn(true);

		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers())
				.thenReturn(java.util.Collections.emptyList());

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.retryPendingOnlineBroadcastsForTest("Server1");

		assertTrue(vote.isProxyBroadcastComplete());
		assertTrue(vote.isBroadcastForwarded());
		assertFalse(vote.isRewardDelivered());
		verify(voteCache).updateOnlineVote("voter-uuid", vote);
	}

	@Test
	void periodicRetryDeliversBrokerBackedOnlineCacheWithoutVoterLogin() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote vote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "OfflineVoter", "voter-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1", "Server2"),
				java.util.Collections.emptySet(), false);
		Mockito.when(voteCache.getOnlineVoteUUIDs()).thenReturn(java.util.Set.of("voter-uuid"));
		Mockito.when(voteCache.getOnlineVotes("voter-uuid"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(vote)));
		Mockito.when(voteCache.updateOnlineVote("voter-uuid", vote)).thenReturn(true);

		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers())
				.thenReturn(java.util.Collections.emptyList());

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.retryPendingOnlineBroadcasts();

		assertTrue(vote.isProxyBroadcastComplete());
		assertEquals(java.util.Set.of("Server1", "Server2"), vote.getBroadcastForwardedServers());
		verify(voteCache).updateOnlineVote("voter-uuid", vote);
	}

	@Test
	void periodicRetryRemovesCompletedRewardJournalOwnerAfterTransientDeleteFailure() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote owner = new OfflineBungeeVote(java.util.UUID.randomUUID(), "OfflineVoter", "voter-uuid",
				"Service", 100L, true, "totals", false, false, java.util.Collections.emptySet(),
				java.util.Collections.emptySet(), true,
				java.util.Map.of("__vp_reward_target__:Server1",
						"00000000-0000-0000-0000-000000000172"), java.util.Collections.emptyMap());
		Mockito.when(voteCache.getOnlineVoteUUIDs()).thenReturn(java.util.Set.of("voter-uuid"));
		Mockito.when(voteCache.getOnlineVotes("voter-uuid"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(owner)));
		Mockito.when(voteCache.tryRemoveOnlineVote("voter-uuid", owner)).thenReturn(false, true);
		votingPluginProxy.setSchedulerForTest(null);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.retryPendingOnlineBroadcasts();
		spyProxy.retryPendingOnlineBroadcasts();

		verify(voteCache, Mockito.times(2)).tryRemoveOnlineVote("voter-uuid", owner);
		verify(voteCache, never()).updateOnlineVote("voter-uuid", owner);
	}

	@Test
	void completedRewardJournalOwnerRetainsPendingStandaloneBroadcast() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote owner = new OfflineBungeeVote(java.util.UUID.randomUUID(), "OfflineVoter", "voter-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1"),
				java.util.Collections.emptySet(), true,
				java.util.Map.of("__vp_reward_target__:Server1",
						"00000000-0000-0000-0000-000000000173"), java.util.Collections.emptyMap());
		Mockito.when(voteCache.getOnlineVoteUUIDs()).thenReturn(java.util.Set.of("voter-uuid"));
		Mockito.when(voteCache.getOnlineVotes("voter-uuid"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(owner)));
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(false);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		spyProxy.retryPendingOnlineBroadcasts();

		verify(voteCache, never()).tryRemoveOnlineVote("voter-uuid", owner);
		assertTrue(owner.needsBroadcastOn("Server1"));
	}

	@Test
	void rejectedPeriodicHttpBroadcastKeepsItsDeterministicIdentity() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote vote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "OfflineVoter", "voter-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1"),
				java.util.Collections.emptySet(), false);
		Mockito.when(voteCache.getOnlineVoteUUIDs()).thenReturn(java.util.Set.of("voter-uuid"));
		Mockito.when(voteCache.getOnlineVotes("voter-uuid"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(vote)));
		Mockito.when(voteCache.updateOnlineVote("voter-uuid", vote)).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers()).thenReturn(java.util.Collections.emptyList());
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(false);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.retryPendingOnlineBroadcasts();

		assertEquals(null, vote.getHttpBroadcastDeliveryId("Server1"));
		verify(voteCache, never()).updateOnlineVote("voter-uuid", vote);
	}

	@Test
	void rejectedCarrierHttpBroadcastKeepsItsDeterministicIdentity() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote vote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "OfflineVoter", "voter-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1"),
				java.util.Collections.emptySet(), false);
		Mockito.when(voteCache.getOnlineVoteUUIDs()).thenReturn(java.util.Set.of("voter-uuid"));
		Mockito.when(voteCache.getOnlineVotes("voter-uuid"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(vote)));
		Mockito.when(voteCache.updateOnlineVote("voter-uuid", vote)).thenReturn(true);
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers()).thenReturn(java.util.Collections.emptyList());
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(false);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.retryPendingOnlineBroadcastsForTest("Server1");

		assertEquals(null, vote.getHttpBroadcastDeliveryId("Server1"));
		verify(voteCache, never()).updateOnlineVote("voter-uuid", vote);
	}

	@Test
	void timedBroadcastRetriesWhileRolloverIsStillActive() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		VoteTimeQueue vote = new VoteTimeQueue(java.util.UUID.randomUUID(), "OfflineVoter", "Service", 100L, true,
				java.util.Set.of("Server1"), java.util.Collections.emptySet(), "totals", false, "voter-uuid",
				java.util.Map.of("Server1", "stale-http-delivery-id"));
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		queue.add(vote);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers()).thenReturn(java.util.Collections.emptyList());
		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.retryPendingTimeBroadcastsForTest("Server1");

		assertEquals(java.util.Set.of("Server1"), vote.getBroadcastForwardedServers());
		assertEquals(null, vote.getHttpBroadcastDeliveryId("Server1"));
		verify(voteCache).updateTimeVote(vote);
	}

	@Test
	void timedHttpBroadcastDoesNotSendUntilItsNewDeliveryIdIsPersisted() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		VoteTimeQueue vote = new VoteTimeQueue(java.util.UUID.randomUUID(), "OfflineVoter", "Service", 100L, true,
				java.util.Set.of("Server1"), java.util.Collections.emptySet(), "totals", false, "voter-uuid");
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		queue.add(vote);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(voteCache.updateTimeVote(vote)).thenReturn(false);
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers()).thenReturn(java.util.Collections.emptyList());
		votingPluginProxy.setMethod(BungeeMethod.HTTP);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.retryPendingTimeBroadcastsForTest("Server1");

		assertTrue(vote.getHttpBroadcastDeliveryId("Server1") != null);
		assertTrue(spyProxy.getAttemptedVotePartyDeliveryIds().isEmpty());
	}

	@Test
	void timedHttpBroadcastPersistsIdBeforeSendAndReusesItAfterPostAcceptCrash() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		VoteTimeQueue vote = new VoteTimeQueue(java.util.UUID.randomUUID(), "OfflineVoter", "Service", 100L, true,
				java.util.Set.of("Server1"), java.util.Collections.emptySet(), "totals", false, "voter-uuid");
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		queue.add(vote);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers()).thenReturn(java.util.Collections.emptyList());
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		java.util.concurrent.atomic.AtomicReference<String> persistedDeliveryId = new java.util.concurrent.atomic.AtomicReference<>();
		Mockito.when(voteCache.updateTimeVote(vote)).thenAnswer(invocation -> {
			if (persistedDeliveryId.get() == null) {
				assertTrue(spyProxy.getAttemptedVotePartyDeliveryIds().isEmpty());
				persistedDeliveryId.set(vote.getHttpBroadcastDeliveryId("Server1"));
				return true;
			}
			throw new IllegalStateException("simulated crash after HTTP acceptance");
		});

		assertThrows(IllegalStateException.class, () -> spyProxy.retryPendingTimeBroadcastsForTest("Server1"));
		String deliveryId = persistedDeliveryId.get();
		assertTrue(deliveryId != null && !deliveryId.isBlank());
		assertEquals(java.util.List.of(deliveryId), spyProxy.getAttemptedVotePartyDeliveryIds());

		VoteTimeQueue restored = new VoteTimeQueue(vote.getVoteId(), vote.getName(), vote.getService(), vote.getTime(),
				vote.isProxyBroadcastHandled(), vote.getBroadcastTargets(), java.util.Collections.emptySet(),
				vote.getTotals(), vote.isProcessed(), vote.getUuid(),
				java.util.Map.of("Server1", deliveryId));
		java.util.Queue<VoteTimeQueue> restoredQueue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		restoredQueue.add(restored);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(restoredQueue);
		Mockito.when(voteCache.updateTimeVote(restored)).thenReturn(true);
		spyProxy.setVoteEnvelopeDeliveryResult(true);
		spyProxy.retryPendingTimeBroadcastsForTest("Server1");

		assertTrue(restored.getBroadcastForwardedServers().contains("Server1"));
		assertEquals(null, restored.getHttpBroadcastDeliveryId("Server1"));
		assertEquals(java.util.List.of(deliveryId, deliveryId), votingPluginProxy.getAttemptedVotePartyDeliveryIds());
	}

	@Test
	void timedHttpBroadcastPersistsEachAcceptedTargetBeforePreparingTheNext() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		VoteTimeQueue vote = new VoteTimeQueue(java.util.UUID.randomUUID(), "OfflineVoter", "Service", 100L, true,
				new java.util.LinkedHashSet<>(java.util.List.of("Server1", "Server2")),
				java.util.Collections.emptySet(), "totals", false, "voter-uuid");
		java.util.Queue<VoteTimeQueue> queue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		queue.add(vote);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(queue);
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers()).thenReturn(java.util.Collections.emptyList());
		votingPluginProxy.setMethod(BungeeMethod.HTTP);
		votingPluginProxy.setVoteEnvelopeDeliveryResult(true);

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		java.util.concurrent.atomic.AtomicReference<VoteTimeQueue> persistedBeforeSecondSend =
				new java.util.concurrent.atomic.AtomicReference<>();
		Mockito.when(voteCache.updateTimeVote(vote)).thenAnswer(invocation -> {
			if (vote.getHttpBroadcastDeliveryId("Server2") != null) {
				persistedBeforeSecondSend.set(new VoteTimeQueue(vote.getVoteId(), vote.getName(), vote.getService(),
						vote.getTime(), vote.isProxyBroadcastHandled(), vote.getBroadcastTargets(),
						vote.getBroadcastForwardedServers(), vote.getTotals(), vote.isProcessed(), vote.getUuid(),
						vote.getHttpBroadcastDeliveryIds()));
				throw new IllegalStateException("simulated crash after persisting the second target ID");
			}
			return true;
		});

		assertThrows(IllegalStateException.class, spyProxy::retryPendingTimeBroadcastsForTest);
		VoteTimeQueue restored = persistedBeforeSecondSend.get();
		assertTrue(restored.getBroadcastForwardedServers().contains("Server1"));
		assertFalse(restored.getBroadcastForwardedServers().contains("Server2"));
		String secondDeliveryId = restored.getHttpBroadcastDeliveryId("Server2");
		assertTrue(secondDeliveryId != null && !secondDeliveryId.isBlank());

		java.util.Queue<VoteTimeQueue> restoredQueue = new java.util.concurrent.ConcurrentLinkedQueue<>();
		restoredQueue.add(restored);
		Mockito.when(voteCache.getTimeChangeQueue()).thenReturn(restoredQueue);
		Mockito.when(voteCache.updateTimeVote(restored)).thenReturn(true);
		spyProxy.retryPendingTimeBroadcastsForTest();

		assertEquals(2, votingPluginProxy.getAttemptedVotePartyDeliveryIds().size());
		assertEquals(secondDeliveryId, votingPluginProxy.getAttemptedVotePartyDeliveryIds().get(1));
	}

	@Test
	void failedTimedDeliveryStatePersistenceRemainsDirtyUntilRetrySucceeds() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		VoteTimeQueue vote = new VoteTimeQueue(java.util.UUID.randomUUID(), "OfflineVoter", "Service", 100L);
		Mockito.when(voteCache.updateTimeVote(vote)).thenReturn(false, true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		assertFalse(spyProxy.persistTimeVoteDeliveryForTest(vote));
		assertTrue(vote.isDeliveryStateDirty());
		assertTrue(spyProxy.persistTimeVoteDeliveryForTest(vote));
		assertFalse(vote.isDeliveryStateDirty());
		verify(voteCache, Mockito.times(2)).updateTimeVote(vote);
	}

	@Test
	void cachedDeliveryStatePersistenceRetriesForServerAndOnlineCaches() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote serverVote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "uuid",
				"Service", 100L, true, "totals");
		OfflineBungeeVote onlineVote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "Player", "uuid",
				"Service", 101L, true, "totals");
		Mockito.when(voteCache.updateServerVote("Server1", serverVote)).thenReturn(false, true);
		Mockito.when(voteCache.updateOnlineVote("uuid", onlineVote)).thenReturn(false, true);
		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();

		assertFalse(spyProxy.persistServerVoteDeliveryForTest("Server1", serverVote));
		assertTrue(serverVote.isDeliveryStateDirty());
		assertTrue(spyProxy.persistServerVoteDeliveryForTest("Server1", serverVote));
		assertFalse(serverVote.isDeliveryStateDirty());
		assertFalse(spyProxy.persistOnlineVoteDeliveryForTest("uuid", onlineVote));
		assertTrue(onlineVote.isDeliveryStateDirty());
		assertTrue(spyProxy.persistOnlineVoteDeliveryForTest("uuid", onlineVote));
		assertFalse(onlineVote.isDeliveryStateDirty());
	}

	@Test
	void standaloneForwardingRequiresProxySideVoteValidation() {
		assertTrue(votingPluginProxy.canForwardStandaloneBroadcastForTest(true));
		assertFalse(votingPluginProxy.canForwardStandaloneBroadcastForTest(false));
	}

	@Test
	void completedBroadcastOnlyOnlineVoteIsRemovedAfterRetry() {
		VoteCacheHandler voteCache = Mockito.mock(VoteCacheHandler.class);
		OfflineBungeeVote vote = new OfflineBungeeVote(java.util.UUID.randomUUID(), "OfflineVoter", "voter-uuid",
				"Service", 100L, true, "totals", false, true, java.util.Set.of("Server1"),
				java.util.Collections.emptySet(), true);
		Mockito.when(voteCache.getOnlineVoteUUIDs()).thenReturn(java.util.Set.of("voter-uuid"));
		Mockito.when(voteCache.getOnlineVotes("voter-uuid"))
				.thenReturn(new java.util.ArrayList<>(java.util.List.of(vote)));

		votingPluginProxy.setMethod(BungeeMethod.PLUGINMESSAGING);
		Mockito.when(votingPluginProxy.getConfig().getBlockedServers())
				.thenReturn(java.util.Collections.emptyList());

		VotingPluginProxyTestImpl spyProxy = Mockito.spy(votingPluginProxy);
		Mockito.doReturn(voteCache).when(spyProxy).getVoteCacheHandler();
		spyProxy.retryPendingOnlineBroadcastsForTest("Server1");

		assertTrue(vote.isProxyBroadcastComplete());
		verify(voteCache).removeOnlineVote("voter-uuid", vote);
		verify(voteCache, never()).updateOnlineVote("voter-uuid", vote);
	}

	private static void setProxyField(VotingPluginProxy target, String name, Object value) throws Exception {
		java.lang.reflect.Field field = VotingPluginProxy.class.getDeclaredField(name);
		field.setAccessible(true);
		ReflectiveAccess.set(field, target, value);
	}

	private static Object getProxyField(VotingPluginProxy target, String name) throws Exception {
		java.lang.reflect.Field field = VotingPluginProxy.class.getDeclaredField(name);
		field.setAccessible(true);
		return field.get(target);
	}

	private static Object getField(Object target, String name) throws Exception {
		java.lang.reflect.Field field = target.getClass().getDeclaredField(name);
		field.setAccessible(true);
		return field.get(target);
	}
}
