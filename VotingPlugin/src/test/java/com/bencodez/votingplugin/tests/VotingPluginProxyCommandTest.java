package com.bencodez.votingplugin.tests;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.verifyNoMoreInteractions;
import static org.mockito.Mockito.when;

import java.util.List;
import java.util.UUID;

import org.junit.jupiter.api.Test;

import com.bencodez.votingplugin.proxy.VotingPluginProxy;
import com.bencodez.votingplugin.proxy.VotingPluginProxy.ManualRetryResult;
import com.bencodez.votingplugin.proxy.VotingPluginProxyCommand;

public class VotingPluginProxyCommandTest {
	private static final UUID ID = UUID.fromString("00000000-0000-0000-0000-000000000001");
	private final VotingPluginProxy proxy = mock(VotingPluginProxy.class);
	private final VotingPluginProxyCommand command = new VotingPluginProxyCommand(proxy);

	private String run(String line) {
		return command.execute(line.split(" "));
	}

	@Test
	void failedVoteNamesTheCommandThatFinishesIt() {
		when(proxy.manualVote("Player", "Service")).thenReturn(ID);
		when(proxy.retryManualVote("Player", "Service", ID)).thenReturn(ManualRetryResult.UNFINISHED,
				ManualRetryResult.FINISHED);
		String failed = "&cVote could not be stored safely. Finish it with: retryvote Player Service " + ID;

		assertEquals(failed, run("vote Player Service"));
		String retry = failed.substring(failed.indexOf("retryvote"));
		assertEquals(failed, run(retry));
		assertEquals("&aVote sent for Player on Service", run(retry));
	}

	@Test
	void refusedRetryCountsNothing() {
		when(proxy.retryManualVote("Player", "Service", ID)).thenReturn(ManualRetryResult.MISMATCH,
				ManualRetryResult.NOT_UNFINISHED);

		for (String reason : List.of("another player or site", "already finished")) {
			String reply = run("retryvote Player Service " + ID);
			assertTrue(reply.startsWith("&cNothing was counted.") && reply.contains(reason), reply);
		}
		verify(proxy, times(2)).retryManualVote("Player", "Service", ID);
		verifyNoMoreInteractions(proxy);
	}

	@Test
	void malformedRetriesAndIdsInTheVoteCommandCountNothing() {
		for (String line : List.of("retryvote", "retryvote Player Service", "retryvote Player Service 1-1-1-1-1",
				"retryvote Player Service " + ID + " extra", "vote Player Service " + ID)) {
			assertTrue(run(line).contains("retryvote <player> <site> <id>"), line);
		}
		verifyNoInteractions(proxy);
	}

	@Test
	void otherExtraWordsAreIgnoredAsInReleasedVersions() {
		assertEquals("&aVote sent for Player on Service", run("vote Player Service extra"));
		verify(proxy).manualVote("Player", "Service");
	}
}
