package com.bencodez.votingplugin.tests.proxy;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyCollection;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.UUID;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.ScheduledExecutorService;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import com.bencodez.votingplugin.proxy.BungeeMethod;
import com.bencodez.votingplugin.proxy.OfflineBungeeVote;
import com.bencodez.votingplugin.proxy.ProxyMysqlUserTable;
import com.bencodez.votingplugin.proxy.VotingPluginProxy;
import com.bencodez.votingplugin.proxy.VotingPluginWire;
import com.bencodez.votingplugin.proxy.cache.VoteCacheHandler;
import com.bencodez.votingplugin.proxy.multiproxy.MultiProxyHandler;
import com.bencodez.votingplugin.tests.VotingPluginProxyTestImpl;

/** The UUID identifies a player who joins under a new Java name or Bedrock gamertag. */
class ProxyPlayerRenameTest {
	private static final UUID BEDROCK = new UUID(0L, 0x9000000001L);
	private static final UUID JAVA = UUID.fromString("11111111-2222-4333-8444-555555555555");

	private final VoteCacheHandler votes = mock(VoteCacheHandler.class);
	private final ProxyMysqlUserTable database = mock(ProxyMysqlUserTable.class);
	private VotingPluginProxyTestImpl proxy;

	@BeforeEach
	@SuppressWarnings("unchecked")
	void setUp() throws Exception {
		VotingPluginProxyTestImpl real = new VotingPluginProxyTestImpl();
		real.setMultiProxyHandler(mock(MultiProxyHandler.class));
		real.setProxyMySQL(database);
		real.setMethod(BungeeMethod.HTTP);
		real.setVoteEnvelopeDeliveryResult(true);
		when(real.getConfig().getOnlineMode()).thenReturn(true);
		when(real.getConfig().getWaitForUserOnline()).thenReturn(true);
		when(real.getConfig().getBlockedServers()).thenReturn(Collections.emptyList());
		var legacy = VotingPluginProxy.class.getDeclaredField("legacyVoteDeliveryServers");
		legacy.setAccessible(true);
		((java.util.Set<String>) legacy.get(real)).add("server1");
		proxy = spy(real);
		doReturn(votes).when(proxy).getVoteCacheHandler();
		when(votes.prepareCachedVoteBatch(anyString(), anyBoolean(), anyCollection(), anyInt())).thenReturn(true);
		when(votes.updateServerVote(anyString(), any())).thenReturn(true);
		when(votes.updateOnlineVote(anyString(), any())).thenReturn(true);
		when(votes.addServerVoteDurably(anyString(), any())).thenReturn(true);
		when(votes.addOnlineVoteDurably(anyString(), any())).thenReturn(true);
		doNothing().when(proxy).addVoteParty();
	}

	@Test
	void joiningUnderANewNameReplacesTheOldOne() {
		proxy.getUuidPlayerNameCache().put(BEDROCK, ".OldTag");
		proxy.getUuidPlayerNameCache().put(JAVA, "OldName");
		online("");
		join(".NewTag", BEDROCK);
		join("NewName", JAVA);
		assertEquals(".NewTag", proxy.getUuidPlayerNameCache().get(BEDROCK));
		assertEquals("NewName", proxy.getUuidPlayerNameCache().get(JAVA));
	}

	@Test
	void aVoteUnderTheOldNameCountsUnderTheNewName() {
		online("");
		join(".NewTag", BEDROCK);
		assertEquals(".NewTag", nameSentFor(".OldTag"));
	}

	@Test
	void aNewerNameInTheDatabaseIsUsed() {
		proxy.getUuidPlayerNameCache().put(BEDROCK, ".OldTag");
		online("");
		when(database.getUUID(".NewTag")).thenReturn(BEDROCK.toString());
		assertEquals(".NewTag", nameSentFor(".NewTag"));
		assertEquals(".NewTag", proxy.getUuidPlayerNameCache().get(BEDROCK));
	}

	@Test
	void anOnlinePlayerKeepsTheirNameWhileTheDatabaseIsBehind() {
		online(".NewTag");
		join(".NewTag", BEDROCK);
		when(database.getUUID(".OldTag")).thenReturn(BEDROCK.toString());
		nameSentFor(".OldTag");
		assertEquals(".NewTag", proxy.getUuidPlayerNameCache().get(BEDROCK));
	}

	@Test
	void aNameOnlyReportedByABackendIsNotKept() {
		proxy.getUuidPlayerNameCache().put(JAVA, "Player");
		online("Other");
		proxy.login("Other", JAVA.toString(), "Server1");
		assertEquals("Player", proxy.getUuidPlayerNameCache().get(JAVA));
	}

	@Test
	void aDedicatedProxyWaitsForTheDatabaseToConfirmAName() {
		ScheduledExecutorService scheduler = dedicated();
		proxy.getUuidPlayerNameCache().put(BEDROCK, ".OldTag");
		OfflineBungeeVote vote = queue(".OldTag");
		proxy.login(".NewTag", BEDROCK.toString(), "Server1");
		assertEquals(".OldTag", proxy.getUuidPlayerNameCache().get(BEDROCK));
		assertFalse(vote.isRewardDelivered());

		when(database.getUUID(".NewTag")).thenReturn(BEDROCK.toString());
		runScheduled(scheduler);
		assertEquals(".NewTag", proxy.getUuidPlayerNameCache().get(BEDROCK));
		assertTrue(vote.isRewardDelivered());
		assertEquals(".NewTag", proxy.getLastVoteEnvelope().getFields().get(VotingPluginWire.K_PLAYER));
	}

	@Test
	void aPlayerWhoMovedBeforeTheNameCheckGetsVotesOnTheirCurrentServer() {
		ScheduledExecutorService scheduler = dedicated();
		proxy.getUuidPlayerNameCache().put(BEDROCK, ".OldTag");
		proxy.login(".NewTag", BEDROCK.toString(), "Server1");
		proxy.getBackendPlayerPresenceTracker().playerOnline(".NewTag", BEDROCK.toString(), "Server2",
				UUID.randomUUID(), System.currentTimeMillis() + 1);
		clearInvocations(proxy);

		when(database.getUUID(".NewTag")).thenReturn(BEDROCK.toString());
		runScheduled(scheduler);
		verify(proxy).checkCachedVotes("Server2");
		verify(proxy).checkOnlineVotes(".NewTag", BEDROCK.toString(), "Server2");
		verify(proxy, never()).checkCachedVotes("Server1");
		verify(proxy, never()).checkOnlineVotes(anyString(), anyString(), eq("Server1"));
	}

	@Test
	void aDedicatedProxyIgnoresANameTheDatabaseNeverConfirms() {
		ScheduledExecutorService scheduler = dedicated();
		proxy.getUuidPlayerNameCache().put(BEDROCK, ".OldTag");
		proxy.login(".NewTag", BEDROCK.toString(), "Server1");
		for (int i = 0; i < 3; i++) runScheduled(scheduler);
		verify(scheduler, never()).schedule(any(Runnable.class), anyLong(), any());
		assertEquals(".OldTag", proxy.getUuidPlayerNameCache().get(BEDROCK));
		assertEquals(".OldTag", nameSentFor(".OldTag"));
		assertEquals(".NewTag", nameSentFor(".NewTag"));
	}

	@Test
	void aVoteWaitingForThePlayerIsHeldUntilTheNameIsConfirmed() {
		ScheduledExecutorService scheduler = dedicated();
		proxy.getUuidPlayerNameCache().put(BEDROCK, ".OldTag");
		OfflineBungeeVote vote = queueForPlayer(".OldTag");
		proxy.login(".NewTag", BEDROCK.toString(), "Server1");
		assertFalse(vote.isRewardDelivered());

		when(database.getUUID(".NewTag")).thenReturn(BEDROCK.toString());
		runScheduled(scheduler);
		assertTrue(vote.isRewardDelivered());
		assertEquals(".NewTag", proxy.getLastVoteEnvelope().getFields().get(VotingPluginWire.K_PLAYER));
	}

	@Test
	void aHeldVoteIsStillDeliveredWhenTheNameIsNeverConfirmed() {
		ScheduledExecutorService scheduler = dedicated();
		proxy.getUuidPlayerNameCache().put(BEDROCK, ".OldTag");
		OfflineBungeeVote vote = queueForPlayer(".OldTag");
		proxy.login(".NewTag", BEDROCK.toString(), "Server1");
		runScheduled(scheduler);
		runScheduled(scheduler);
		assertFalse(vote.isRewardDelivered());
		runScheduled(scheduler);
		assertTrue(vote.isRewardDelivered());
		assertEquals(".OldTag", proxy.getLastVoteEnvelope().getFields().get(VotingPluginWire.K_PLAYER));
	}

	@Test
	void aVoteIsNotHeldWithoutADatabaseToConfirmTheName() {
		ScheduledExecutorService scheduler = dedicated();
		doReturn(null).when(proxy).getProxyMySQL();
		proxy.getUuidPlayerNameCache().put(BEDROCK, ".OldTag");
		OfflineBungeeVote vote = queueForPlayer(".OldTag");
		proxy.login(".NewTag", BEDROCK.toString(), "Server1");
		assertTrue(vote.isRewardDelivered());
		verify(scheduler, never()).schedule(any(Runnable.class), eq(5L), eq(TimeUnit.SECONDS));
	}

	@Test
	void aReplacedProxyRuntimeLeavesQueuedVotesForTheNewOne() throws Exception {
		ScheduledExecutorService scheduler = dedicated();
		proxy.getUuidPlayerNameCache().put(BEDROCK, ".OldTag");
		OfflineBungeeVote vote = queueForPlayer(".OldTag");
		proxy.login(".NewTag", BEDROCK.toString(), "Server1");
		var replaced = VotingPluginProxy.class.getDeclaredField("runtimeReplacementPrepared");
		replaced.setAccessible(true);
		replaced.setBoolean(proxy, true);
		clearInvocations(proxy);

		when(database.getUUID(".NewTag")).thenReturn(BEDROCK.toString());
		runScheduled(scheduler);
		assertFalse(vote.isRewardDelivered());
		verify(proxy, never()).checkCachedVotes(anyString());
		verify(proxy, never()).checkOnlineVotes(anyString(), anyString(), anyString());
	}

	@Test
	void aNewerNameFromAnotherProxyReplacesOneSeenInASession() {
		proxy.getUuidPlayerNameCache().put(BEDROCK, ".OldTag");
		online(".NewTag");
		join(".NewTag", BEDROCK);
		leave(BEDROCK);
		when(database.getUUID(".NewestTag")).thenReturn(BEDROCK.toString());
		assertEquals(".NewestTag", nameSentFor(".NewestTag"));
		assertEquals(".NewestTag", proxy.getUuidPlayerNameCache().get(BEDROCK));
	}

	@Test
	void aPlayerCanTakeAnEarlierNameBack() {
		proxy.getUuidPlayerNameCache().put(BEDROCK, ".OldTag");
		online(".NewTag");
		join(".NewTag", BEDROCK);
		online(".OldTag");
		join(".OldTag", BEDROCK);
		leave(BEDROCK);
		assertEquals(".OldTag", nameSentFor(".NewTag"));
		assertEquals(".OldTag", nameSentFor(".OldTag"));
	}

	@Test
	void aLateVoteDoesNotBringBackANameReplacedByASession() {
		proxy.getUuidPlayerNameCache().put(BEDROCK, ".OldTag");
		online(".NewTag");
		join(".NewTag", BEDROCK);
		leave(BEDROCK);
		when(database.getUUID(".OldTag")).thenReturn(BEDROCK.toString());
		assertEquals(".NewTag", nameSentFor(".OldTag"));
		assertEquals(".NewTag", proxy.getUuidPlayerNameCache().get(BEDROCK));
	}

	private OfflineBungeeVote queueForPlayer(String name) {
		OfflineBungeeVote vote = new OfflineBungeeVote(UUID.randomUUID(), name, BEDROCK.toString(), "Service", 100L,
				true, "totals");
		when(votes.hasOnlineVotes(BEDROCK.toString())).thenReturn(true);
		when(votes.getOnlineVotes(BEDROCK.toString())).thenReturn(new ArrayList<>(List.of(vote)));
		return vote;
	}

	private ScheduledExecutorService dedicated() {
		ScheduledExecutorService scheduler = mock(ScheduledExecutorService.class);
		doReturn(scheduler).when(proxy).getScheduler();
		when(proxy.getConfig().getDedicatedVotingProxy()).thenReturn(true);
		proxy.getBackendPlayerPresenceTracker().playerOnline(".NewTag", BEDROCK.toString(), "Server1",
				UUID.randomUUID(), System.currentTimeMillis());
		return scheduler;
	}

	/** Runs the name check that is waiting, and clears it so the next one can be found. */
	private void runScheduled(ScheduledExecutorService scheduler) {
		ArgumentCaptor<Runnable> check = ArgumentCaptor.forClass(Runnable.class);
		verify(scheduler).schedule(check.capture(), eq(5L), eq(TimeUnit.SECONDS));
		clearInvocations(scheduler);
		check.getValue().run();
	}

	/** Joins with a real session on this proxy. */
	private void join(String name, UUID uuid) {
		doReturn(name).when(proxy).getProperName(eq(uuid.toString()), any());
		proxy.login(name, uuid.toString(), "Server1");
	}

	/** Without a session, the proxy has no name of its own for the player. */
	private void leave(UUID uuid) {
		online("");
		doAnswer(call -> call.getArgument(1)).when(proxy).getProperName(eq(uuid.toString()), any());
	}

	private String nameSentFor(String voteName) {
		when(proxy.getConfig().getWaitForUserOnline()).thenReturn(false);
		when(proxy.getConfig().getSendVotesToAllServers()).thenReturn(true);
		when(proxy.getConfig().getBedrockPlayerPrefix()).thenReturn(".");
		doReturn(BEDROCK.toString()).when(proxy).getUUID(voteName);
		proxy.vote(voteName, "Service", true, false, 0L, null, null);
		return proxy.getLastVoteEnvelope().getFields().get(VotingPluginWire.K_PLAYER);
	}

	@Test
	void aVoteQueuedUnderTheOldNameIsDeliveredUnderTheNewName() {
		proxy.getUuidPlayerNameCache().put(BEDROCK, ".OldTag");
		OfflineBungeeVote vote = queue(".OldTag");
		online(".NewTag");
		join(".NewTag", BEDROCK);
		assertTrue(vote.isRewardDelivered());
		assertEquals(".NewTag", proxy.getLastVoteEnvelope().getFields().get(VotingPluginWire.K_PLAYER));
		assertEquals(BEDROCK.toString(), proxy.getLastVoteEnvelope().getFields().get(VotingPluginWire.K_UUID));
	}

	@Test
	void aQueuedVoteWithoutAKnownNameKeepsItsOwn() {
		OfflineBungeeVote vote = queue("Player");
		online("Player");
		proxy.checkCachedVotes("Server1");
		assertTrue(vote.isRewardDelivered());
		assertEquals("Player", proxy.getLastVoteEnvelope().getFields().get(VotingPluginWire.K_PLAYER));
	}

	private void online(String name) {
		doReturn(false).when(proxy).isPlayerOnline(anyString());
		doReturn(true).when(proxy).isPlayerOnline(name);
	}

	private OfflineBungeeVote queue(String name) {
		OfflineBungeeVote vote = new OfflineBungeeVote(UUID.randomUUID(), name, BEDROCK.toString(), "Service", 100L,
				true, "totals");
		when(votes.hasVotes("Server1")).thenReturn(true);
		when(votes.getVotes("Server1")).thenReturn(new ArrayList<>(List.of(vote)));
		return vote;
	}
}
