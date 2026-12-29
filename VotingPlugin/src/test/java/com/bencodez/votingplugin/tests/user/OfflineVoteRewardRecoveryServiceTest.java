package com.bencodez.votingplugin.tests.user;

import com.bencodez.votingplugin.user.OfflineVoteRewardRecoveryService;
import com.bencodez.votingplugin.user.VotingPluginUser;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockingDetails;
import com.bencodez.advancedcore.api.user.UserStorage;
import com.bencodez.advancedcore.core.user.storage.SqlUserStorage;
import com.bencodez.simpleapi.sql.Column;
import com.bencodez.simpleapi.sql.data.DataValueString;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.List;
import java.util.UUID;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.atomic.AtomicReference;
import java.util.logging.Logger;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import com.bencodez.votingplugin.VotingPluginMain;

class OfflineVoteRewardRecoveryServiceTest {
	private static final UUID UUID_VALUE = UUID.fromString("77163a45-d3a9-4600-827e-f475b099c846");
	private VotingPluginMain plugin;
	private VotingPluginUser user;
	private OfflineVoteRewardRecoveryService service;

	@BeforeEach
	void setUp() {
		plugin = mock(VotingPluginMain.class, org.mockito.Mockito.RETURNS_DEEP_STUBS);
		user = mock(VotingPluginUser.class);
		when(plugin.getVotingPluginUserManager().getVotingPluginUser(UUID_VALUE, false)).thenReturn(user);
		when(plugin.getLogger()).thenReturn(mock(Logger.class));
		when(user.getPendingOfflineVoteRewardBatch()).thenReturn(new ArrayList<>(List.of("Site1")));
		when(user.getOfflineVotes()).thenReturn(new ArrayList<>(List.of("Site1")));
		ScheduledExecutorService worker = mock(ScheduledExecutorService.class);
		when(plugin.getUserManager().getDataManager().getTimer()).thenReturn(worker);
		doAnswer(call -> {
			call.getArgument(0, Runnable.class).run();
			return null;
		}).when(worker).execute(any(Runnable.class));
		var manager = plugin.getUserManager().getDataManager();
		var storage = mock(SqlUserStorage.class);
		when(storage.readRow(UserStorage.SQLITE)).thenAnswer(call -> List.of(
				new Column("OfflineVotes", new DataValueString(String.join("%line%", user.getOfflineVotes()))),
				new Column("OfflineVotesRewardPending", new DataValueString(String.join("%line%", user.getPendingOfflineVoteRewardBatch()))),
				new Column("OfflineVoteJournal", new DataValueString(""))));
		doAnswer(call -> call.<java.util.function.BiFunction<UserStorage, SqlUserStorage, ?>>getArgument(1)
				.apply(UserStorage.SQLITE, storage)).when(manager).withSharedSqlBackend(eq(UUID_VALUE), any());
		service = new OfflineVoteRewardRecoveryService(plugin);
	}

	@Test
	void previewIssuesSingleUseStateBoundTokenBeforeConsoleRecovery() {
		AtomicReference<String> result = new AtomicReference<>();
		service.handle("Console", UUID_VALUE.toString(), "status", "", result::set);

		assertTrue(result.get().contains("pending=1"));
		assertTrue(result.get().contains("prefixMatches=true"));
		String marker = "delivered ";
		int start = result.get().indexOf(marker) + marker.length();
		String token = result.get().substring(start, result.get().indexOf(' ', start));
		assertEquals(36, token.length());

		service.handle("Console", UUID_VALUE.toString(), "delivered", "wrong-token", result::set);
		assertTrue(result.get().contains("Invalid or expired"));
		assertTrue(resolutions().isEmpty());

		service.handle("Console", UUID_VALUE.toString(), "delivered", token, result::set);
		assertTrue(result.get().contains("recovery applied"));
		assertEquals(List.of(List.of(List.of("Site1"), List.of("Site1"), "delivered")), resolutions());

		service.handle("Console", UUID_VALUE.toString(), "delivered", token, result::set);
		assertTrue(result.get().contains("Invalid or expired"));
	}

	@Test
	void activeDeliveryBlocksPreviewOrManualMutation() {
		when(user.isOfflineVoteRewardReplayActive()).thenReturn(true);
		AtomicReference<String> result = new AtomicReference<>();
		service.handle("Console", UUID_VALUE.toString(), "status", "", result::set);
		assertTrue(result.get().contains("delivery is active"));
		assertFalse(result.get().contains("delivered "));
		assertTrue(resolutions().isEmpty());
	}

	@Test
	void alreadyRemovedPrefixCanBeReconciledWithoutDroppingNewVotes() {
		when(user.getOfflineVotes()).thenReturn(new ArrayList<>(List.of("NewVote")));
		AtomicReference<String> result = new AtomicReference<>();
		service.handle("Console", UUID_VALUE.toString(), "status", "", result::set);
		assertTrue(result.get().contains("prefixMatches=false"));

		String marker = "delivered ";
		int start = result.get().indexOf(marker) + marker.length();
		String token = result.get().substring(start, result.get().indexOf(' ', start));
		service.handle("Console", UUID_VALUE.toString(), "already-cleared", token, result::set);
		assertEquals(List.of(List.of(List.of("Site1"), List.of("NewVote"), "already-cleared")), resolutions());
	}

	@Test
	void missingOrInvalidUuidCannotMutateStorage() {
		AtomicReference<String> result = new AtomicReference<>();
		service.handle("Console", "invalid-uuid", "retry", "token", result::set);
		assertTrue(result.get().startsWith("Invalid UUID"));
		assertTrue(resolutions().isEmpty());
	}
	@Test
	void sharedSqlRecoveryRequiresRepeatedIdenticalCommand() {
		when(plugin.getUserManager().getDataManager().hasSharedSqlBackend()).thenReturn(true);
		AtomicReference<String> result = new AtomicReference<>();
		service.handle("Console", UUID_VALUE.toString(), "status", "", result::set);
		String marker = "delivered ";
		int start = result.get().indexOf(marker) + marker.length();
		String token = result.get().substring(start, result.get().indexOf(' ', start));

		service.handle("Console", UUID_VALUE.toString(), "delivered", token, result::set);
		assertTrue(result.get().contains("ALL backend servers"));
		assertTrue(resolutions().isEmpty());

		service.handle("Console", UUID_VALUE.toString(), "delivered", token, result::set);
		assertTrue(result.get().contains("recovery applied"));
		assertEquals(List.of(List.of(List.of("Site1"), List.of("Site1"), "delivered")), resolutions());
	}

	@Test
	void sharedSqlConfirmationCannotTransferActorOrPreviewToken() {
		when(plugin.getUserManager().getDataManager().hasSharedSqlBackend()).thenReturn(true);
		AtomicReference<String> result = new AtomicReference<>();
		service.handle("Console", UUID_VALUE.toString(), "status", "", result::set);
		String token = result.get().split("delivered ")[1].split(" ")[0];
		service.handle("Console", UUID_VALUE.toString(), "delivered", token, result::set);
		service.handle("Rcon", UUID_VALUE.toString(), "delivered", token, result::set);
		assertTrue(result.get().contains("No changes made"));
		service.handle("Console", UUID_VALUE.toString(), "status", "", result::set);
		String replacement = result.get().split("delivered ")[1].split(" ")[0];
		service.handle("Console", UUID_VALUE.toString(), "delivered", token, result::set);
		assertTrue(result.get().contains("Invalid or expired"));
		service.handle("Console", UUID_VALUE.toString(), "delivered", replacement, result::set);
		assertTrue(result.get().contains("No changes made"));
		assertTrue(resolutions().isEmpty());
		service.handle("Console", UUID_VALUE.toString(), "delivered", replacement, result::set);
		assertEquals("delivered", resolutions().getFirst().get(2));
	}


	@Test
	void tokenlessPreviewRejectsChangedQueueAndRequiresSameConsole() {
		AtomicReference<String> result = new AtomicReference<>();
		service.handle("Console", UUID_VALUE.toString(), "status", "", result::set);
		service.handle("Other", UUID_VALUE.toString(), "retry", "", result::set);
		assertTrue(resolutions().isEmpty());
		when(user.getOfflineVotes()).thenReturn(new ArrayList<>(List.of("Site1", "Later")));
		service.handle("Console", UUID_VALUE.toString(), "retry", "", result::set);
		assertTrue(resolutions().isEmpty());
		service.handle("Console", UUID_VALUE.toString(), "status", "", result::set);
		service.handle("Console", UUID_VALUE.toString(), "retry", "", result::set);
		assertEquals("retry", resolutions().getFirst().get(2));
	}

	private List<List<Object>> resolutions() {
		return mockingDetails(user).getInvocations().stream()
				.filter(call -> call.getMethod().getName().equals("reconcileOfflineVoteRewardBatch"))
				.map(call -> {
					assertTrue(call.<String>getArgument(3).matches("[0-9a-f]{64}"));
					return java.util.Arrays.asList(call.getArguments()).subList(0, 3);
				}).toList();
	}

	@Test
	void listsPendingAndRejectsAmbiguousNames() {
		AtomicReference<String> result = new AtomicReference<>();
		var manager = plugin.getUserManager();
		var columns = new ArrayList<>(List.of(new Column("PlayerName", new DataValueString("Alex")),
				new Column("OfflineVotesRewardPending", new DataValueString("Site1"))));
		var duplicate = new java.util.concurrent.atomic.AtomicBoolean();
		doAnswer(call -> {
			var visitor = call.<java.util.function.BiConsumer<UUID, ArrayList<Column>>>getArgument(0);
			visitor.accept(UUID_VALUE, columns);
			if (duplicate.get()) visitor.accept(UUID.randomUUID(), columns);
			return null;
		}).when(manager).forEachUserKeys(any(), any());
		service.handle("Console", "list", "list", "", result::set);
		assertTrue(result.get().contains(UUID_VALUE + " pending=1"));
		service.handle("Console", "aLex", "status", "", result::set);
		assertTrue(result.get().contains("prefixMatches=true"));
		duplicate.set(true);
		service.handle("Console", "Alex", "retry", "", result::set);
		assertTrue(result.get().contains("ambiguous"));
		assertTrue(resolutions().isEmpty());
	}
}
