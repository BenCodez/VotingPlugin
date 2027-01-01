package com.bencodez.votingplugin.tests.votelog.listeners;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.contains;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.RETURNS_DEEP_STUBS;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.util.UUID;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.ScheduledExecutorService;
import java.util.logging.Logger;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.events.VoteShopPurchaseEvent;
import com.bencodez.votingplugin.user.VotingPluginUser;
import com.bencodez.votingplugin.votelog.VoteLogMysqlTable;
import com.bencodez.votingplugin.votelog.listeners.VoteShopPurchaseLoggerListener;

class VoteShopPurchaseLoggerListenerTest {
	private final VotingPluginMain plugin = mock(VotingPluginMain.class, RETURNS_DEEP_STUBS);
	private final VoteLogMysqlTable table = mock(VoteLogMysqlTable.class);
	private final ScheduledExecutorService worker = mock(ScheduledExecutorService.class);
	private final Logger logger = mock(Logger.class);
	private final VoteShopPurchaseEvent event = new VoteShopPurchaseEvent(
			UUID.fromString("00000000-0000-0000-0000-000000000001"), "Example", mock(VotingPluginUser.class), "Diamond", 3,
			false);

	@BeforeEach
	void setup() {
		when(plugin.isEnabled()).thenReturn(true);
		when(plugin.getConfigFile().isVoteLoggingEnabled()).thenReturn(true);
		when(plugin.getVoteLogMysqlTable()).thenReturn(table);
		when(plugin.getTimer()).thenReturn(worker);
		when(plugin.getLogger()).thenReturn(logger);
	}

	@Test
	void writesThePurchaseOnTheWorkerAndNotInTheEvent() {
		new VoteShopPurchaseLoggerListener(plugin).onVoteShopPurchase(event);

		verify(table, never()).logVoteShopPurchase(anyString(), anyString(), anyLong(), anyString(), anyInt());
		ArgumentCaptor<Runnable> work = ArgumentCaptor.forClass(Runnable.class);
		verify(worker).execute(work.capture());
		work.getValue().run();
		verify(table).logVoteShopPurchase(eq("00000000-0000-0000-0000-000000000001"), eq("Example"), anyLong(),
				eq("Diamond"), eq(3));
	}

	@Test
	void aWorkerThatHasStoppedDoesNotBreakThePurchase() {
		doThrow(new RejectedExecutionException()).when(worker).execute(any());

		assertDoesNotThrow(() -> new VoteShopPurchaseLoggerListener(plugin).onVoteShopPurchase(event));
		verify(logger).warning(contains("Example"));
	}

	@Test
	void nothingIsWrittenWithoutATable() {
		when(plugin.getVoteLogMysqlTable()).thenReturn(null);

		assertDoesNotThrow(() -> new VoteShopPurchaseLoggerListener(plugin).onVoteShopPurchase(event));
		verify(worker, never()).execute(any());
	}
}
