package com.bencodez.votingplugin.tests;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;

import org.junit.jupiter.api.Test;

import com.bencodez.votingplugin.proxy.VotingPluginProxy;
import com.bencodez.votingplugin.proxy.VotingPluginProxyCommand;

public class VotingPluginProxyCommandTest {
	private final VotingPluginProxy proxy = mock(VotingPluginProxy.class);
	private final VotingPluginProxyCommand command = new VotingPluginProxyCommand(proxy);

	@Test
	void failedManualVoteIsFinishedByTheSameCommand() {
		doThrow(VotingPluginProxy.VoteRetryException.class).doNothing().when(proxy).manualVote("Player", "Service");

		assertEquals("&cVote could not be stored safely. Enter the same command again to finish it.",
				command.execute(new String[] { "vote", "Player", "Service" }));
		assertEquals("&aVote sent for Player on Service",
				command.execute(new String[] { "vote", "Player", "Service" }));
		verify(proxy, times(2)).manualVote("Player", "Service");
	}

	@Test
	void voteIdIsRefusedWithoutCountingAVote() {
		String result = command.execute(
				new String[] { "vote", "Player", "Service", "00000000-0000-0000-0000-000000000001" });

		assertTrue(result.contains("Vote IDs are not accepted"));
		verifyNoInteractions(proxy);
	}

	@Test
	void otherExtraWordsAreIgnoredAsInReleasedVersions() {
		doNothing().when(proxy).manualVote("Player", "Service");

		assertEquals("&aVote sent for Player on Service",
				command.execute(new String[] { "vote", "Player", "Service", "extra" }));
		verify(proxy).manualVote("Player", "Service");
	}
}
