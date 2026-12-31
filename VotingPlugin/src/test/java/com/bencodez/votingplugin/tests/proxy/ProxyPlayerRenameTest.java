package com.bencodez.votingplugin.tests.proxy;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyCollection;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.UUID;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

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
		proxy.login(".NewTag", BEDROCK.toString(), "Server1");
		proxy.login("NewName", JAVA.toString(), "Server1");
		assertEquals(".NewTag", proxy.getUuidPlayerNameCache().get(BEDROCK));
		assertEquals("NewName", proxy.getUuidPlayerNameCache().get(JAVA));
	}

	@Test
	void aVoteUnderTheOldNameCountsUnderTheNewName() {
		online("");
		proxy.login(".NewTag", BEDROCK.toString(), "Server1");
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
		proxy.login(".NewTag", BEDROCK.toString(), "Server1");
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
