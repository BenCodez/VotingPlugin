package com.bencodez.votingplugin.tests.proxy.velocity;

import com.bencodez.votingplugin.tests.support.ReflectiveAccess;

import com.bencodez.votingplugin.proxy.velocity.VoteEventVelocity;
import com.bencodez.votingplugin.proxy.velocity.VotingPluginVelocity;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.nio.file.Path;

import org.bstats.velocity.Metrics;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.slf4j.Logger;

import com.bencodez.votingplugin.proxy.VotingPluginProxy;
import com.bencodez.votingplugin.proxy.IncomingVoteRuntimeResult;
import com.bencodez.votingplugin.proxy.PendingIncomingVote;
import com.bencodez.votingplugin.proxy.PendingIncomingVoteQueue;
import com.bencodez.votingplugin.proxy.PendingIncomingVoteJournal;
import com.velocitypowered.api.event.EventManager;
import com.velocitypowered.api.proxy.ProxyServer;

class VotingPluginVelocityInitializationTest {
	@Test
	void missingDatabaseDriverStopsBeforeRuntimeOrListenerInitialization(@TempDir Path plugins) throws Exception {
		VotingPluginVelocity plugin = spy(new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), plugins.resolve("votingplugin")));
		VotingPluginVelocityAccess.prepareDatabaseDriver(org.mockito.Mockito.doReturn(false).when(plugin));
		try {
			com.velocitypowered.api.event.EventTask task = plugin.onProxyInitialization(null);
			assertTrue(task.requiresAsync());
			assertNull(plugin.getConfig()); // Work has not run before the asynchronous lifecycle task.
			task.execute(mock(com.velocitypowered.api.event.Continuation.class));
			VotingPluginVelocityAccess.initializeFirstRuntime(verify(plugin, never()));
			assertFalse(plugin.isRuntimeOperational());
			assertNull(plugin.getVotingPluginProxy());
		} finally { plugin.getTimer().shutdownNow(); }
	}

	@Test
	void reloadAbortDrainSchedulesDurableVoteReplay(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory);
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		java.util.concurrent.CountDownLatch replayScheduled = new java.util.concurrent.CountDownLatch(1);
		setField(plugin, "votingPluginProxy", runtime);
		doAnswer(invocation -> {
			replayScheduled.countDown();
			return true;
		}).when(runtime).scheduleQueuedVoteReplay();
		java.lang.reflect.Method drain = VotingPluginVelocity.class.getDeclaredMethod(
				"drainQueuedPluginMessagesAfterReloadLock");
		drain.setAccessible(true);

		ReflectiveAccess.invoke(drain, plugin, new Object[]{});

		assertTrue(replayScheduled.await(2, java.util.concurrent.TimeUnit.SECONDS));
		plugin.getTimer().shutdownNow();
	}

	@Test
	void failedRuntimeHandoffUsesEmergencyJournal(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory);
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		java.util.concurrent.ScheduledExecutorService timer = mock(java.util.concurrent.ScheduledExecutorService.class);
		plugin.getTimer().shutdownNow();
		setField(plugin, "timer", timer);
		setField(plugin, "votingPluginProxy", runtime);
		setField(plugin, "runtimeOperational", true);
		doThrow(new java.util.concurrent.RejectedExecutionException()).when(timer).execute(any(Runnable.class));
		when(runtime.retainIncomingVoteForRestart(any(PendingIncomingVote.class))).thenReturn(false);

		plugin.acceptIncomingVote("Player", "Service");
		PendingIncomingVote pending = ((PendingIncomingVoteQueue) getField(plugin, "pendingIncomingVotes")).snapshot().get(0);
		com.bencodez.votingplugin.timequeue.VoteTimeQueue rejected =
				new com.bencodez.votingplugin.timequeue.VoteTimeQueue(pending.getVoteId(), "Player", "Service", pending.getAcceptedAt());
		rejected.markDelayRejected();
		when(runtime.snapshotIncomingVoteForRestart(pending)).thenReturn(rejected);
		doAnswer(invocation -> {
			assertTrue(new PendingIncomingVoteJournal(dataDirectory).load().get(0).isDelayRejected());
			return null;
		}).when(runtime).confirmEmergencyDelayRejectionsRetained(any());
		java.lang.reflect.Method persist = VotingPluginVelocity.class.getDeclaredMethod(
				"persistPendingIncomingVotes", VotingPluginProxy.class, String.class);
		persist.setAccessible(true);

		assertTrue((Boolean) ReflectiveAccess.invoke(persist, plugin, new Object[]{runtime, "test shutdown"}));
		assertEquals(0, ((PendingIncomingVoteQueue) getField(plugin, "pendingIncomingVotes")).size());
		assertEquals(1, new PendingIncomingVoteJournal(dataDirectory).load().size());
		verify(runtime).confirmEmergencyDelayRejectionsRetained(eq(java.util.List.of(rejected)));
	}

	@Test
	void failedPrimaryEmergencyJournalUsesSiblingRescue(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory);
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		PendingIncomingVoteQueue queue = (PendingIncomingVoteQueue) getField(plugin, "pendingIncomingVotes");
		PendingIncomingVote pending = queue.admit("Player", "Service");
		com.bencodez.votingplugin.timequeue.VoteTimeQueue rejected =
				new com.bencodez.votingplugin.timequeue.VoteTimeQueue(pending.getVoteId(), "Player", "Service", pending.getAcceptedAt());
		rejected.markDelayRejected();
		when(runtime.snapshotIncomingVoteForRestart(pending)).thenReturn(rejected);
		PendingIncomingVoteJournal primary = mock(PendingIncomingVoteJournal.class);
		PendingIncomingVoteJournal rescue = mock(PendingIncomingVoteJournal.class);
		setField(plugin, "votingPluginProxy", runtime);
		setField(plugin, "pendingIncomingVoteJournal", primary);
		setField(plugin, "pendingIncomingVoteRescueJournal", rescue);
		when(runtime.retainIncomingVoteForRestart(any(PendingIncomingVote.class))).thenReturn(false);
		doThrow(new java.io.IOException("primary unavailable")).when(primary).merge(any());
		doThrow(new java.io.IOException("rescue unavailable")).doNothing().when(rescue).merge(any());
		java.lang.reflect.Method persist = VotingPluginVelocity.class.getDeclaredMethod(
				"persistPendingIncomingVotes", VotingPluginProxy.class, String.class);
		persist.setAccessible(true);

		assertFalse((Boolean) ReflectiveAccess.invoke(persist, plugin, new Object[]{runtime, "test shutdown"}));
		assertEquals(1, queue.size());
		verify(runtime, never()).confirmEmergencyDelayRejectionsRetained(any());

		assertTrue((Boolean) ReflectiveAccess.invoke(persist, plugin, new Object[]{runtime, "test shutdown"}));
		assertEquals(0, queue.size());
		org.mockito.InOrder order = org.mockito.Mockito.inOrder(rescue, runtime);
		order.verify(rescue, org.mockito.Mockito.times(2)).merge(any());
		order.verify(runtime).confirmEmergencyDelayRejectionsRetained(eq(java.util.List.of(rejected)));
		plugin.getTimer().shutdownNow();
	}

	@Test
	void freshInitializationDoesNotCreateADisposableRuntimeBeforeFullLoad(@TempDir Path dataDirectory) {
		TestVelocity plugin = new TestVelocity(dataDirectory);
		try {
			VotingPluginVelocityAccess.initializeFirstRuntime(plugin);

			assertEquals(1, plugin.reloadCalls);
		} finally {
			plugin.getTimer().shutdownNow();
		}
	}


	@Test
	void failedInitialReloadLeavesRuntimeNonOperational(@TempDir Path dataDirectory) {
		TestVelocity plugin = new TestVelocity(dataDirectory);
		try {
			VotingPluginVelocityAccess.initializeFirstRuntime(plugin);
			assertFalse(plugin.isRuntimeOperational());
		} finally {
			plugin.getTimer().shutdownNow();
		}
	}

	@Test
	void votifierRegistrationFailureDoesNotReportReady(@TempDir Path dataDirectory) throws Exception {
		ProxyServer server = mock(ProxyServer.class);
		Logger logger = mock(Logger.class);
		VotingPluginVelocity plugin =
				new VotingPluginVelocity(server, logger, mock(Metrics.Factory.class), dataDirectory);
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		when(runtime.isVotifierEnabled()).thenReturn(true);
		EventManager eventManager = mock(EventManager.class);
		when(server.getEventManager()).thenReturn(eventManager);
		doThrow(new RuntimeException("registration failed")).when(eventManager)
				.register(eq(plugin), any(VoteEventVelocity.class));
		java.lang.reflect.Field runtimeField = VotingPluginVelocity.class.getDeclaredField("votingPluginProxy");
		runtimeField.setAccessible(true);
		ReflectiveAccess.set(runtimeField, plugin, runtime);
		try {
			assertFalse(VotingPluginVelocityAccess.initVotifierListenerIfNeeded(plugin));
			assertFalse(plugin.isRuntimeOperational());
		} finally {
			plugin.getTimer().shutdownNow();
		}
	}

	@Test
	void absentVotifierIsAnIntentionalNoListenerState(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = spy(new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory));
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		setField(plugin, "votingPluginProxy", runtime);
		VotingPluginVelocityAccess.requireVotifierEventClass(doThrow(new ClassNotFoundException("absent")).when(plugin));
		try {
			assertTrue(VotingPluginVelocityAccess.initVotifierListenerIfNeeded(plugin));
			verify(runtime).setVotifierEnabled(false);
			VotingPluginVelocityAccess.createVotifierListener(verify(plugin, never()));
		} finally {
			plugin.getTimer().shutdownNow();
		}
	}

	@Test
	void disabledVotifierDoesNotRequireAListener(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = spy(new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory));
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		setField(plugin, "votingPluginProxy", runtime);
		when(runtime.isVotifierEnabled()).thenReturn(false);
		try {
			assertTrue(VotingPluginVelocityAccess.initVotifierListenerIfNeeded(plugin));
			VotingPluginVelocityAccess.createVotifierListener(verify(plugin, never()));
		} finally {
			plugin.getTimer().shutdownNow();
		}
	}

	@Test
	void successfulVotifierRegistrationPublishesListener(@TempDir Path dataDirectory) throws Exception {
		ProxyServer server = mock(ProxyServer.class);
		EventManager eventManager = mock(EventManager.class);
		when(server.getEventManager()).thenReturn(eventManager);
		VotingPluginVelocity plugin = spy(new VotingPluginVelocity(server, mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory));
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		VoteEventVelocity listener = mock(VoteEventVelocity.class);
		setField(plugin, "votingPluginProxy", runtime);
		when(runtime.isVotifierEnabled()).thenReturn(true);
		when(VotingPluginVelocityAccess.createVotifierListener(plugin)).thenReturn(listener);
		try {
			assertTrue(VotingPluginVelocityAccess.initVotifierListenerIfNeeded(plugin));
			verify(eventManager).register(plugin, listener);
			assertSame(listener, getField(plugin, "voteEventVelocity"));
		} finally {
			plugin.getTimer().shutdownNow();
		}
	}

	@Test
	void capturedReceiptIsPassedSeparatelyFromNormalProcessingTime() throws Exception {
		VotingPluginVelocity plugin = mock(VotingPluginVelocity.class, org.mockito.Mockito.CALLS_REAL_METHODS);
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		setField(plugin, "reloadLock", new Object());
		setField(plugin, "votingPluginProxy", runtime);
		setField(plugin, "runtimeOperational", true);
		java.util.UUID voteId = java.util.UUID.randomUUID();
		long receivedAt = 1_609_459_199_999L;
		assertSame(IncomingVoteRuntimeResult.PROCESSED,
				plugin.processIncomingVote("TestPlayer", "synthetic-service", voteId, receivedAt));
		verify(runtime).vote("TestPlayer", "synthetic-service", true, false, 0,
				null, null, voteId, receivedAt);
		org.mockito.Mockito.verifyNoMoreInteractions(runtime);
	}

	@Test
	void liveVoteAdmissionIsFencedToThePublishedRuntime(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory);
		VotingPluginProxy predecessor = mock(VotingPluginProxy.class);
		VotingPluginProxy replacement = mock(VotingPluginProxy.class);
		setField(plugin, "votingPluginProxy", predecessor);
		java.util.UUID voteId = java.util.UUID.randomUUID();
		try {
			setField(plugin, "reloading", true);
			assertSame(IncomingVoteRuntimeResult.RETRY_AFTER_RELOAD,
					plugin.processIncomingVote("Player", "Service", voteId));
			setField(plugin, "votingPluginProxy", replacement);
			setField(plugin, "runtimeOperational", true);
			setField(plugin, "reloading", false);
			assertSame(IncomingVoteRuntimeResult.PROCESSED,
					plugin.processIncomingVote("Player", "Service", voteId));
			verify(replacement).vote("Player", "Service", true, false, 0, null, null, voteId);
			org.mockito.Mockito.verifyNoInteractions(predecessor);

			setField(plugin, "runtimeOperational", false);
			assertSame(IncomingVoteRuntimeResult.RUNTIME_UNAVAILABLE,
					plugin.processIncomingVote("Player", "Service", voteId));
			org.mockito.Mockito.verifyNoMoreInteractions(replacement);
		} finally {
			plugin.getTimer().shutdownNow();
		}
	}

	@Test
	void rejectedExecutorAdmissionLeavesVoteOwnedUntilDurableHandoff(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory);
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		java.util.concurrent.ScheduledExecutorService rejected = mock(java.util.concurrent.ScheduledExecutorService.class);
		plugin.getTimer().shutdownNow();
		setField(plugin, "timer", rejected);
		setField(plugin, "votingPluginProxy", runtime);
		setField(plugin, "runtimeOperational", true);
		doThrow(new java.util.concurrent.RejectedExecutionException("stopped")).when(rejected).execute(any(Runnable.class));
		when(runtime.retainIncomingVoteForRestart(any(PendingIncomingVote.class))).thenReturn(true);

		plugin.acceptIncomingVote("Player", "Service");

		PendingIncomingVoteQueue pending = (PendingIncomingVoteQueue) getField(plugin, "pendingIncomingVotes");
		assertEquals(1, pending.size());
		java.lang.reflect.Method persist = VotingPluginVelocity.class.getDeclaredMethod(
				"persistPendingIncomingVotes", VotingPluginProxy.class, String.class);
		persist.setAccessible(true);
		assertTrue((Boolean) ReflectiveAccess.invoke(persist, plugin, new Object[]{runtime, "test shutdown"}));
		org.mockito.ArgumentCaptor<PendingIncomingVote> retained =
				org.mockito.ArgumentCaptor.forClass(PendingIncomingVote.class);
		verify(runtime).retainIncomingVoteForRestart(retained.capture());
		assertEquals("Player", retained.getValue().getPlayer());
		assertEquals(0, pending.size());
	}

	@Test
	void failedDurableHandoffSchedulesAnotherAttempt(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory);
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		java.util.concurrent.ScheduledExecutorService timer = mock(java.util.concurrent.ScheduledExecutorService.class);
		PendingIncomingVoteQueue queue = (PendingIncomingVoteQueue) getField(plugin, "pendingIncomingVotes");
		PendingIncomingVote pending = queue.admit("Player", "Service");
		java.util.concurrent.atomic.AtomicReference<Runnable> retry = new java.util.concurrent.atomic.AtomicReference<>();
		plugin.getTimer().shutdownNow();
		setField(plugin, "timer", timer);
		setField(plugin, "votingPluginProxy", runtime);
		when(runtime.retainIncomingVoteForRestart(pending)).thenReturn(false, true);
		doAnswer(invocation -> {
			retry.set(invocation.getArgument(0));
			return mock(java.util.concurrent.ScheduledFuture.class);
		}).when(timer).schedule(any(Runnable.class), eq(5L), eq(java.util.concurrent.TimeUnit.SECONDS));
		java.lang.reflect.Method persist = VotingPluginVelocity.class.getDeclaredMethod(
				"persistTerminalPendingVote", PendingIncomingVote.class);
		persist.setAccessible(true);

		ReflectiveAccess.invoke(persist, plugin, new Object[]{pending});

		assertEquals(1, queue.size());
		assertTrue(retry.get() != null);
		retry.get().run();
		assertEquals(0, queue.size());
		verify(runtime, org.mockito.Mockito.times(2)).retainIncomingVoteForRestart(pending);
	}

	@Test
	void voteIsOwnedBeforeAFullReloadReleasesTheLifecycleLock(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory);
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		java.util.concurrent.ScheduledExecutorService timer = mock(java.util.concurrent.ScheduledExecutorService.class);
		plugin.getTimer().shutdownNow();
		setField(plugin, "timer", timer);
		setField(plugin, "votingPluginProxy", runtime);
		setField(plugin, "reloading", true);
		when(runtime.retainIncomingVoteForRestart(any(PendingIncomingVote.class))).thenReturn(true);
		Object reloadLock = getField(plugin, "reloadLock");
		PendingIncomingVoteQueue pending = (PendingIncomingVoteQueue) getField(plugin, "pendingIncomingVotes");
		java.util.concurrent.CountDownLatch returned = new java.util.concurrent.CountDownLatch(1);

		synchronized (reloadLock) {
			Thread callback = new Thread(() -> {
				plugin.acceptIncomingVote("Player", "Service");
				returned.countDown();
			});
			callback.start();
			assertTrue(returned.await(2, java.util.concurrent.TimeUnit.SECONDS));
			assertEquals(1, pending.size());
			java.util.UUID admittedId = pending.snapshot().get(0).getVoteId();
			pending.closeAdmission();
			java.lang.reflect.Method persist = VotingPluginVelocity.class.getDeclaredMethod(
					"persistPendingIncomingVotes", VotingPluginProxy.class, String.class);
			persist.setAccessible(true);
			assertTrue((Boolean) ReflectiveAccess.invoke(persist, plugin, new Object[]{runtime, "test shutdown"}));
			org.mockito.ArgumentCaptor<PendingIncomingVote> retained =
					org.mockito.ArgumentCaptor.forClass(PendingIncomingVote.class);
			verify(runtime).retainIncomingVoteForRestart(retained.capture());
			assertEquals(admittedId, retained.getValue().getVoteId());
		}

		assertEquals(0, pending.snapshot().size());
	}

	@Test
	void acceptedVoteCompletesOnceWithItsOriginalId(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory);
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		java.util.concurrent.ScheduledExecutorService timer = mock(java.util.concurrent.ScheduledExecutorService.class);
		java.util.concurrent.atomic.AtomicReference<Runnable> task = new java.util.concurrent.atomic.AtomicReference<>();
		plugin.getTimer().shutdownNow();
		setField(plugin, "timer", timer);
		setField(plugin, "votingPluginProxy", runtime);
		setField(plugin, "runtimeOperational", true);
		doAnswer(invocation -> {
			task.set(invocation.getArgument(0));
			return null;
		}).when(timer).execute(any(Runnable.class));

		plugin.acceptIncomingVote("Player", "Service");
		PendingIncomingVote pending = ((PendingIncomingVoteQueue) getField(plugin, "pendingIncomingVotes"))
				.snapshot().get(0);
		task.get().run();

		verify(runtime).vote("Player", "Service", true, false, 0, null, null, pending.getVoteId(), pending.getAcceptedAt());
		assertEquals(0, ((PendingIncomingVoteQueue) getField(plugin, "pendingIncomingVotes")).size());
	}

	@Test
	void reloadWaitingKeepsStableIdWithoutConsumingStorageAttempts(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory);
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		java.util.concurrent.ScheduledExecutorService timer = mock(java.util.concurrent.ScheduledExecutorService.class);
		java.util.concurrent.atomic.AtomicReference<Runnable> initial = new java.util.concurrent.atomic.AtomicReference<>();
		java.util.concurrent.atomic.AtomicReference<Runnable> retry = new java.util.concurrent.atomic.AtomicReference<>();
		plugin.getTimer().shutdownNow();
		setField(plugin, "timer", timer);
		setField(plugin, "votingPluginProxy", runtime);
		setField(plugin, "runtimeOperational", true);
		setField(plugin, "reloading", true);
		doAnswer(invocation -> {
			initial.set(invocation.getArgument(0));
			return null;
		}).when(timer).execute(any(Runnable.class));
		doAnswer(invocation -> {
			retry.set(invocation.getArgument(0));
			return null;
		}).when(timer).schedule(any(Runnable.class), eq(1L), eq(java.util.concurrent.TimeUnit.SECONDS));

		plugin.acceptIncomingVote("Player", "Service");
		PendingIncomingVote pending = ((PendingIncomingVoteQueue) getField(plugin, "pendingIncomingVotes"))
				.snapshot().get(0);
		initial.get().run();

		assertEquals(0, pending.getStorageAttempts());
		assertTrue(((PendingIncomingVoteQueue) getField(plugin, "pendingIncomingVotes")).contains(pending.getVoteId()));
		setField(plugin, "reloading", false);
		retry.get().run();
		verify(runtime).vote("Player", "Service", true, false, 0, null, null, pending.getVoteId(), pending.getAcceptedAt());
		assertEquals(0, ((PendingIncomingVoteQueue) getField(plugin, "pendingIncomingVotes")).size());
	}

	@Test
	void terminalReplacementFailureRetiresInternalRuntimeWork(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory);
		VotingPluginProxy runtime = mock(VotingPluginProxy.class);
		setField(plugin, "votingPluginProxy", runtime);
		java.lang.reflect.Method retire = VotingPluginVelocity.class
				.getDeclaredMethod("retireFailedReplacementRuntime");
		retire.setAccessible(true);
		try {
			ReflectiveAccess.invoke(retire, plugin, new Object[]{});
			verify(runtime).onDisable();
			assertFalse(plugin.isRuntimeOperational());
		} finally {
			plugin.getTimer().shutdownNow();
		}
	}

	@Test
	void successfulSoftReloadTaskRetryRestoresRetainedRuntimeReadiness(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory);
		setField(plugin, "runtimeInitialized", true);
		setField(plugin, "runtimeOperational", false);
		try {
			VotingPluginVelocityAccess.publishRetainedRuntimeOperational(plugin);
			assertTrue(plugin.isRuntimeOperational());
		} finally {
			plugin.getTimer().shutdownNow();
		}
	}

	@Test
	void softReloadCannotPublishAnIncompleteRuntime(@TempDir Path dataDirectory) throws Exception {
		VotingPluginVelocity plugin = new VotingPluginVelocity(mock(ProxyServer.class), mock(Logger.class),
				mock(Metrics.Factory.class), dataDirectory);
		setField(plugin, "runtimeInitialized", false);
		setField(plugin, "runtimeOperational", true);
		try {
			VotingPluginVelocityAccess.publishRetainedRuntimeOperational(plugin);
			assertFalse(plugin.isRuntimeOperational());
		} finally {
			plugin.getTimer().shutdownNow();
		}
	}

	private static void setField(Object target, String name, Object value) throws Exception {
		java.lang.reflect.Field field = VotingPluginVelocity.class.getDeclaredField(name);
		field.setAccessible(true);
		ReflectiveAccess.set(field, target, value);
	}

	private static Object getField(Object target, String name) throws Exception {
		java.lang.reflect.Field field = VotingPluginVelocity.class.getDeclaredField(name);
		field.setAccessible(true);
		return field.get(target);
	}

	private static final class TestVelocity extends VotingPluginVelocity {
		private int reloadCalls;

		private TestVelocity(Path dataDirectory) {
			super(mock(ProxyServer.class), mock(Logger.class), mock(Metrics.Factory.class), dataDirectory);
		}

		@Override
		public void reloadAllInternal(boolean loadMysql) {
			assertNull(getVotingPluginProxy());
			reloadCalls++;
		}
	}
}
