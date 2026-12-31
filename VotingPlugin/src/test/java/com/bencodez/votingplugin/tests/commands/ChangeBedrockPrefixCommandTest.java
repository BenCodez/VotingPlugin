package com.bencodez.votingplugin.tests.commands;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.contains;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.atomic.AtomicReference;

import org.bukkit.command.CommandSender;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import com.bencodez.advancedcore.api.command.CommandHandler;
import com.bencodez.simpleapi.scheduler.BukkitScheduler;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.commands.CommandLoader;
import com.bencodez.votingplugin.user.BedrockPrefixChange;

class ChangeBedrockPrefixCommandTest {
	private final VotingPluginMain plugin = mock(VotingPluginMain.class, org.mockito.Mockito.RETURNS_DEEP_STUBS);
	private final CommandSender console = mock(CommandSender.class);
	private final AtomicReference<Runnable> worker = new AtomicReference<>();
	private CommandHandler command;

	@BeforeEach
	void setUp() {
		ArrayList<CommandHandler> commands = new ArrayList<>();
		when(plugin.getAdminVoteCommand()).thenReturn(commands);
		BukkitScheduler scheduler = mock(BukkitScheduler.class);
		when(plugin.getBukkitScheduler()).thenReturn(scheduler);
		doAnswer(call -> {
			call.getArgument(1, Runnable.class).run();
			return null;
		}).when(scheduler).runTask(eq(plugin), any(Runnable.class));
		ScheduledExecutorService storage = mock(ScheduledExecutorService.class);
		when(plugin.getUserManager().getDataManager().getTimer()).thenReturn(storage);
		when(plugin.getUserManager().getDataManager().clearCacheAsyncCompletion())
				.thenReturn(CompletableFuture.completedFuture(null));
		doAnswer(call -> {
			worker.set(call.getArgument(0));
			return null;
		}).when(storage).execute(any(Runnable.class));
		CommandLoaderAccess.registerChangeBedrockPrefixCommand(new CommandLoader(plugin), "VotingPlugin.Admin");
		assertEquals(1, commands.size());
		command = commands.get(0);
	}

	@Test
	void runsOnTheStorageWorkerAndReportsTheResult() {
		assertArrayEquals(new String[] { "ChangeBedrockPrefix", "(Text)", "(Text)" }, command.getArgs());
		try (var change = mockStatic(BedrockPrefixChange.class)) {
			change.when(() -> BedrockPrefixChange.canChange("_", ".")).thenReturn(true);
			change.when(() -> BedrockPrefixChange.apply(plugin, "_", "."))
					.thenReturn(new BedrockPrefixChange.Result(3, List.of("_Taken")));
			command.execute(console, new String[] { "ChangeBedrockPrefix", "_", "." });
			change.verify(() -> BedrockPrefixChange.apply(any(), any(), any()), never());
			verify(console, never()).sendMessage(any(String.class));

			worker.get().run();

			change.verify(() -> BedrockPrefixChange.apply(plugin, "_", "."));
			verify(console).sendMessage(contains("Changed 3 Bedrock names from _ to ."));
			verify(console).sendMessage(contains("_Taken"));
		}
	}

	@Test
	void overlappingPrefixesDoNothing() {
		command.execute(console, new String[] { "ChangeBedrockPrefix", "_", "__" });
		assertEquals(null, worker.get());
		verify(console).sendMessage(contains("must be different"));
	}
}
