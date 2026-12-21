package com.bencodez.votingplugin.tests;

import com.bencodez.votingplugin.tests.support.ReflectiveAccess;

import com.bencodez.votingplugin.BungeeHandler;
import com.bencodez.votingplugin.VotingPluginMain;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doCallRealMethod;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import org.bukkit.configuration.file.FileConfiguration;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.bencodez.advancedcore.AdvancedCoreConfigOptions;
import com.bencodez.votingplugin.backendproxy.BackendProxyHandler;
import com.bencodez.votingplugin.config.BungeeSettings;
import com.bencodez.votingplugin.config.Config;
import com.bencodez.votingplugin.proxy.BungeeMethod;

class VotingPluginMainBackendProxyPublicationTest {
	@Test
	void ordinaryBackendSecurityReloadCallsActiveHandler() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler active = mock(BackendProxyHandler.class);
		BungeeSettings settings = mock(BungeeSettings.class);
		setBackendProxyHandler(plugin, active);
		setField(plugin, "bungeeSettings", settings);
		when(settings.isUseBungeecoord()).thenReturn(true);

		VotingPluginMainAccess.reloadBackendProxyRuntime(plugin, true, false);

		verify(active).reloadSharedTransportSecurity();
		verify(active).reloadPresenceReporting();
	}

	@Test
	void failedControlReplacementKeepsPreviousTransportSecurityPolicy() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		BungeeSettings settings = mock(BungeeSettings.class);
		setBackendProxyHandler(plugin, previous);
		setField(plugin, "bungeeSettings", settings);
		when(settings.isUseBungeecoord()).thenReturn(true);
		doThrow(new IllegalStateException("handoff failed")).when(previous).completeHttpHandoff(replacement);

		// Full-editor Control preparation reloads settings before this replacement
		// can be validated or published. It must not reconfigure the live handler.
		VotingPluginMainAccess.reloadBackendProxyRuntime(plugin, false, false);
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement);
		assertThrows(IllegalStateException.class, () -> plugin.completeBackendProxyHandlerRestart(restart));

		assertSame(previous, plugin.getBackendProxyHandler());
		verify(previous, never()).reloadPresenceReporting();
		verify(previous, never()).reloadSharedTransportSecurity();
	}

	@Test
	void controlPreparationDoesNotStartUnpublishedBackendRuntime() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BungeeSettings settings = mock(BungeeSettings.class);
		setField(plugin, "bungeeSettings", settings);
		when(settings.isUseBungeecoord()).thenReturn(true);

		VotingPluginMainAccess.reloadBackendProxyRuntime(plugin, false, false);

		assertNull(plugin.getBackendProxyHandler());
	}

	@Test
	@SuppressWarnings("deprecation")
	void legacyGetterSharesThePublishedHandler(@TempDir Path directory) throws Exception {
		Method getter = VotingPluginMain.class.getMethod("getBungeeHandler");
		assertSame(BungeeHandler.class, getter.getReturnType());
		assertTrue(getter.isAnnotationPresent(Deprecated.class));
		assertTrue(BungeeHandler.class.isAnnotationPresent(Deprecated.class));
		BungeeHandler.class.getConstructor(VotingPluginMain.class);

		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		AdvancedCoreConfigOptions options = mock(AdvancedCoreConfigOptions.class);
		when(plugin.getDataFolder()).thenReturn(directory.toFile());
		when(plugin.getOptions()).thenReturn(options);
		when(options.getServer()).thenReturn("backend-1");
		assertNull(plugin.getBungeeHandler());
		Method load = VotingPluginMain.class.getDeclaredMethod("loadBungeeHandler");
		load.setAccessible(true);
		try (var handlers = org.mockito.Mockito.mockConstruction(BungeeHandler.class)) {
			ReflectiveAccess.invoke(load, plugin, new Object[]{});
			BungeeHandler active = handlers.constructed().get(0);
			verify(active).load();
			assertSame(active, plugin.getBackendProxyHandler());
			assertSame(active, plugin.getBungeeHandler());
		}
	}

	@Test
	void malformedReceiptStoreDisablesOnlyBackendProxyTransport(@TempDir Path directory) throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		AdvancedCoreConfigOptions options = mock(AdvancedCoreConfigOptions.class);
		when(plugin.getDataFolder()).thenReturn(directory.toFile());
		when(plugin.getOptions()).thenReturn(options);
		when(options.getServer()).thenReturn("backend-1");
		when(plugin.getLogger()).thenReturn(java.util.logging.Logger.getLogger("receipt-store-load-test"));
		Files.writeString(directory.resolve("BackendProcessedVotes.dat"), "malformed");
		Method load = VotingPluginMain.class.getDeclaredMethod("loadBungeeHandler");
		load.setAccessible(true);

		assertDoesNotThrow(() -> ReflectiveAccess.invoke(load, plugin, new Object[]{}));
		assertNull(plugin.getBackendProxyHandler());
	}

	@Test
	void deferredSameMethodRestartPreparesBeforeLoadingReplacement() throws Exception {
		for (BungeeMethod method : new BungeeMethod[] { BungeeMethod.SOCKETS, BungeeMethod.MQTT }) {
			VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
			BackendProxyHandler previous = mock(BackendProxyHandler.class);
			BungeeSettings settings = mock(BungeeSettings.class);
			setBackendProxyHandler(plugin, previous);
			setField(plugin, "bungeeSettings", settings);
			when(settings.isUseBungeecoord()).thenReturn(true);
			when(settings.getBungeeMethod()).thenReturn(method.name());
			when(previous.getMethod()).thenReturn(method);
			when(previous.prepareForReplacement(org.mockito.ArgumentMatchers.eq(method),
					org.mockito.ArgumentMatchers.anyLong())).thenReturn(true);
			try (var constructed = org.mockito.Mockito.mockConstruction(BungeeHandler.class)) {
				VotingPluginMain.BackendProxyRestart restart = plugin.prepareBackendProxyHandlerRestart();
				BackendProxyHandler replacement = constructed.constructed().get(0);
				verify(replacement, never()).loadForReplacement();
				plugin.validateBackendProxyHandlerRestart(restart, System.nanoTime() + 1_000_000_000L);
				verify(previous).prepareForReplacement(org.mockito.ArgumentMatchers.eq(method),
						org.mockito.ArgumentMatchers.anyLong());
				verify(replacement).loadForReplacement();
				assertTrue(restart.requiresWorkerRollback());
			}
		}
	}

	@Test
	void proxyMethodControlPreparationReloadsOnlyNarrowSettingsBeforeReturningTheStagedRestart() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class);
		doCallRealMethod().when(plugin).prepareBackendProxyMethodRestartFromControl();
		BungeeSettings settings = mock(BungeeSettings.class);
		AdvancedCoreConfigOptions options = mock(AdvancedCoreConfigOptions.class);
		VotingPluginMain.BackendProxyRestart restart = mock(VotingPluginMain.BackendProxyRestart.class);
		setField(plugin, "bungeeSettings", settings);
		when(settings.getServer()).thenReturn("backend-1");
		when(plugin.getOptions()).thenReturn(options);
		when(plugin.prepareBackendProxyHandlerRestart()).thenReturn(restart);

		assertSame(restart, plugin.prepareBackendProxyMethodRestartFromControl());

		verify(settings).reloadData();
		verify(options).setServer("backend-1");
		verify(plugin).updateAdvancedCoreHook();
		verify(plugin).prepareBackendProxyHandlerRestart();
		verify(plugin, never()).reloadFromControl();
	}

	@Test
	void publishesReplacementBeforeOpeningItsTransportGate() {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		doAnswer(invocation -> {
			assertSame(replacement, plugin.getBackendProxyHandler(),
					"inbound callbacks must not open before the replacement is published");
			return null;
		}).when(replacement).activatePresenceReporting();

		VotingPluginMainAccess.publishBackendProxyHandler(plugin, null, replacement);

		assertSame(replacement, plugin.getBackendProxyHandler());
	}

	@Test
	void restoresPreviousHandlerWhenActivationFails() {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		doAnswer(invocation -> { throw new IllegalStateException("activation failed"); })
				.when(replacement).activatePresenceReporting();

		org.junit.jupiter.api.Assertions.assertThrows(IllegalStateException.class,
				() -> VotingPluginMainAccess.publishBackendProxyHandler(plugin, previous, replacement));

		assertSame(previous, plugin.getBackendProxyHandler());
		verify(replacement).abortStagedInboundTo(previous);
	}

	@Test
	void orderedVoteHandoffCommitsOnlyAfterValidationAndBeforeInboundActivation() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		Config config = mock(Config.class);
		when(config.getData()).thenReturn(mock(FileConfiguration.class));
		when(plugin.getConfigFile()).thenReturn(config);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement);

		plugin.validateBackendProxyHandlerRestart(restart, System.nanoTime() + TimeUnit.SECONDS.toNanos(1));
		plugin.completeBackendProxyHandlerRestart(restart);

		org.mockito.InOrder order = org.mockito.Mockito.inOrder(previous, replacement);
		order.verify(previous).pauseOrderedVoteDispatchForReplacement(org.mockito.ArgumentMatchers.anyLong());
		order.verify(replacement).activatePresenceReporting();
		order.verify(previous).completeHttpHandoff(replacement);
		order.verify(previous).completeVotePartyHandoff(replacement);
		order.verify(previous).completeOrderedVoteHandoff(replacement);
		order.verify(previous).completeGlobalDataHandoff(replacement);
		order.verify(replacement).activateInboundMessages();
	}

	@Test
	void keepsPreparedHttpQueueWithPreviousHandlerUntilPublicationSucceeds() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		doAnswer(invocation -> { throw new IllegalStateException("activation failed"); })
				.when(replacement).activatePresenceReporting();
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement);

		org.junit.jupiter.api.Assertions.assertThrows(IllegalStateException.class,
				() -> plugin.completeBackendProxyHandlerRestart(restart));

		verify(previous, never()).completeHttpHandoff(replacement);
		verify(previous, never()).completeRedisHandoff(replacement);
		assertSame(previous, plugin.getBackendProxyHandler());
	}

	@Test
	void failsRedisRetirementDuringWorkerValidationBeforeBukkitPublication() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		when(previous.requiresRedisHandoff(replacement)).thenReturn(true);
		doAnswer(invocation -> { throw new IllegalStateException("promotion failed"); })
				.when(previous).completeRedisHandoff(replacement);

		org.junit.jupiter.api.Assertions.assertThrows(IllegalStateException.class,
				() -> plugin.validateBackendProxyHandlerRestart(restart(previous, replacement),
						System.nanoTime() + 1_000_000_000L));

		assertSame(previous, plugin.getBackendProxyHandler());
		verify(previous, never()).completeHttpHandoff(replacement);
		verify(previous, never()).close();
		verify(replacement, never()).abortStagedInboundTo(previous);
		verify(replacement, never()).close();
		verify(previous, never()).refreshPresenceAfterFailedReplacement();
	}

	@Test
	void preparesRedisBeforePublishingAndRetiresItOffTheBukkitThread() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		when(previous.requiresRedisRetirement()).thenReturn(true);
		when(previous.requiresRedisHandoff(replacement)).thenReturn(false);
		when(replacement.getMethod()).thenReturn(BungeeMethod.HTTP);
		when(previous.prepareForReplacement(org.mockito.ArgumentMatchers.eq(BungeeMethod.HTTP),
				org.mockito.ArgumentMatchers.anyLong())).thenReturn(true);
		CountDownLatch closed = new CountDownLatch(1);
		java.util.concurrent.atomic.AtomicReference<String> closeThread = new java.util.concurrent.atomic.AtomicReference<>();
		doAnswer(invocation -> {
			closeThread.set(Thread.currentThread().getName());
			closed.countDown();
			return null;
		}).when(previous).close();
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement, true);

		plugin.validateBackendProxyHandlerRestart(restart, System.nanoTime() + TimeUnit.SECONDS.toNanos(1));

		org.mockito.InOrder retirement = org.mockito.Mockito.inOrder(previous);
		retirement.verify(previous).prepareForReplacement(org.mockito.ArgumentMatchers.eq(BungeeMethod.HTTP),
				org.mockito.ArgumentMatchers.anyLong());
		verify(previous, never()).close();

		VotingPluginMainAccess.closePublishedPreviousBackendProxyHandler(plugin, previous, "after publication");
		assertTrue(closed.await(1, TimeUnit.SECONDS));
		assertTrue(closeThread.get().startsWith("VotingPlugin-Retired-Backend"));
	}

	@Test
	void loadsDeferredSocketReplacementAfterPredecessorPreparation() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		when(replacement.getMethod()).thenReturn(BungeeMethod.SOCKETS);
		when(previous.prepareForReplacement(org.mockito.ArgumentMatchers.eq(BungeeMethod.SOCKETS),
				org.mockito.ArgumentMatchers.anyLong())).thenReturn(true);
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement, true);
		setRestartField(restart, "replacementLoadDeferred", true);

		plugin.validateBackendProxyHandlerRestart(restart, System.nanoTime() + TimeUnit.SECONDS.toNanos(1));

		org.mockito.InOrder order = org.mockito.Mockito.inOrder(previous, replacement);
		order.verify(previous).prepareForReplacement(org.mockito.ArgumentMatchers.eq(BungeeMethod.SOCKETS),
				org.mockito.ArgumentMatchers.anyLong());
		order.verify(replacement).loadForReplacement();
		order.verify(replacement).validateTransport(org.mockito.ArgumentMatchers.anyLong());
	}

	@Test
	void loadsDeferredMqttReplacementAfterPredecessorPreparation() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		when(replacement.getMethod()).thenReturn(BungeeMethod.MQTT);
		when(previous.prepareForReplacement(org.mockito.ArgumentMatchers.eq(BungeeMethod.MQTT),
				org.mockito.ArgumentMatchers.anyLong())).thenReturn(true);
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement, true);
		setRestartField(restart, "replacementLoadDeferred", true);

		plugin.validateBackendProxyHandlerRestart(restart, System.nanoTime() + TimeUnit.SECONDS.toNanos(1));

		org.mockito.InOrder order = org.mockito.Mockito.inOrder(previous, replacement);
		order.verify(previous).prepareForReplacement(org.mockito.ArgumentMatchers.eq(BungeeMethod.MQTT),
				org.mockito.ArgumentMatchers.anyLong());
		order.verify(replacement).loadForReplacement();
		order.verify(replacement).validateTransport(org.mockito.ArgumentMatchers.anyLong());
	}

	@Test
	void retiresNonRedisNetworkTransportOffTheBukkitThread() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		when(previous.getMethod()).thenReturn(BungeeMethod.MQTT);
		CountDownLatch closeStarted = new CountDownLatch(1);
		CountDownLatch releaseClose = new CountDownLatch(1);
		java.util.concurrent.atomic.AtomicReference<String> closeThread = new java.util.concurrent.atomic.AtomicReference<>();
		doAnswer(invocation -> {
			closeThread.set(Thread.currentThread().getName());
			closeStarted.countDown();
			releaseClose.await(1, TimeUnit.SECONDS);
			return null;
		}).when(previous).close();

		try {
			org.junit.jupiter.api.Assertions.assertTimeoutPreemptively(java.time.Duration.ofMillis(250),
					() -> VotingPluginMainAccess.closePublishedPreviousBackendProxyHandler(plugin, previous, "after publication"));
			assertTrue(closeStarted.await(1, TimeUnit.SECONDS));
			assertTrue(closeThread.get().startsWith("VotingPlugin-Retired-Backend"));
		} finally {
			releaseClose.countDown();
		}
		verify(previous, org.mockito.Mockito.timeout(1_000)).close();
	}

	@Test
	void preparesRedisBeforePublishingDisabledState() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		when(previous.requiresRedisRetirement()).thenReturn(true);
		when(previous.prepareForReplacement(org.mockito.ArgumentMatchers.isNull(),
				org.mockito.ArgumentMatchers.anyLong())).thenReturn(true);
		VotingPluginMain.BackendProxyRestart restart = restart(previous, null, true);

		plugin.validateBackendProxyHandlerRestart(restart, System.nanoTime() + TimeUnit.SECONDS.toNanos(1));

		org.mockito.InOrder retirement = org.mockito.Mockito.inOrder(previous);
		retirement.verify(previous).prepareForReplacement(org.mockito.ArgumentMatchers.isNull(),
				org.mockito.ArgumentMatchers.anyLong());
		verify(previous, never()).close();
	}

	@Test
	void restoresWorkerRetiredRedisListenerWhenPublicationIsAborted() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		when(previous.requiresRedisHandoff(replacement)).thenReturn(true);
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement);

		plugin.validateBackendProxyHandlerRestart(restart, System.nanoTime() + 1_000_000_000L);
		plugin.abortBackendProxyHandlerRestart(restart);

		verify(previous).completeRedisHandoff(replacement);
		verify(replacement, org.mockito.Mockito.timeout(1_000).times(1)).close();
		verify(previous).restoreAfterFailedReplacement(replacement);
	}

	@Test
	void controlWorkerRollbackRestoresPreparedPredecessorAfterStagedCloseFailure() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		when(previous.getMethod()).thenReturn(BungeeMethod.MQTT);
		when(replacement.getMethod()).thenReturn(BungeeMethod.MQTT);
		doThrow(new IllegalStateException("candidate close failed")).when(replacement).close();
		AtomicReference<String> restoreThread = new AtomicReference<>();
		doAnswer(ignored -> {
			restoreThread.set(Thread.currentThread().getName());
			return null;
		}).when(previous).restoreAfterFailedReplacement();
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement, true);
		setRestartField(restart, "previousPrepared", true);
		assertTrue(restart.requiresWorkerRollback());
		AtomicReference<RuntimeException> failure = new AtomicReference<>();
		Thread controlWorker = new Thread(() -> {
			try {
				plugin.abortBackendProxyHandlerRestart(restart);
			} catch (RuntimeException expected) {
				failure.set(expected);
			}
		}, "votingplugin-control-backend");

		controlWorker.start();
		controlWorker.join(TimeUnit.SECONDS.toMillis(1));

		assertFalse(controlWorker.isAlive());
		assertTrue(failure.get() instanceof IllegalStateException);
		verify(replacement).close();
		verify(previous).restoreAfterFailedReplacement();
		assertTrue(restoreThread.get().startsWith("votingplugin-control-backend"));
	}

	@Test
	void exclusiveHandoffFailureDefersRollbackNetworkWorkToControlWorker() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		when(previous.getMethod()).thenReturn(BungeeMethod.SOCKETS);
		when(replacement.getMethod()).thenReturn(BungeeMethod.SOCKETS);
		doThrow(new IllegalStateException("handoff admission failed"))
				.when(previous).completeHttpHandoff(replacement);
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement, true);
		setRestartField(restart, "previousPrepared", true);

		assertThrows(IllegalStateException.class, () -> plugin.completeBackendProxyHandlerRestart(restart));

		verify(replacement).abortStagedInboundTo(previous);
		verify(replacement, never()).close();
		verify(previous, never()).restoreAfterFailedReplacement();
		AtomicReference<String> restoreThread = new AtomicReference<>();
		doAnswer(ignored -> {
			restoreThread.set(Thread.currentThread().getName());
			return null;
		}).when(previous).restoreAfterFailedReplacement();
		Thread controlWorker = new Thread(() -> plugin.abortBackendProxyHandlerRestart(restart),
				"votingplugin-control-backend");
		controlWorker.start();
		controlWorker.join(TimeUnit.SECONDS.toMillis(1));

		assertFalse(controlWorker.isAlive());
		verify(replacement).close();
		verify(previous).restoreAfterFailedReplacement();
		assertTrue(restoreThread.get().startsWith("votingplugin-control-backend"));
	}

	@Test
	void rollbackRestoresPromotedRedisReplayBeforeClosingReplacement() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		when(previous.requiresRedisHandoff(replacement)).thenReturn(true);
		doThrow(new IllegalStateException("publication admission failed"))
				.when(previous).completeHttpHandoff(replacement);
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement);
		plugin.validateBackendProxyHandlerRestart(restart, System.nanoTime() + TimeUnit.SECONDS.toNanos(1));

		assertThrows(IllegalStateException.class, () -> plugin.completeBackendProxyHandlerRestart(restart));

		org.mockito.InOrder rollback = org.mockito.Mockito.inOrder(previous, replacement);
		rollback.verify(previous).restoreAfterFailedReplacement(replacement);
		rollback.verify(replacement, org.mockito.Mockito.timeout(1_000).times(1)).close();
	}

	@Test
	void refusesRedisPublicationUntilWorkerHandoffWasValidated() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		when(previous.requiresRedisHandoff(replacement)).thenReturn(true);

		assertThrows(IllegalStateException.class,
				() -> plugin.completeBackendProxyHandlerRestart(restart(previous, replacement)));

		assertSame(previous, plugin.getBackendProxyHandler());
		verify(previous, never()).completeRedisHandoff(replacement);
		verify(replacement, never()).activateInboundMessages();
	}

	@Test
	void abortWaitsForInProgressRedisHandoffAndRestoresItAfterValidation() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		when(previous.requiresRedisHandoff(replacement)).thenReturn(true);
		CountDownLatch entered = new CountDownLatch(1);
		CountDownLatch release = new CountDownLatch(1);
		doAnswer(invocation -> {
			entered.countDown();
			assertTrue(release.await(1, TimeUnit.SECONDS));
			return null;
		}).when(previous).completeRedisHandoff(replacement);
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement);
		Thread validation = new Thread(() -> plugin.validateBackendProxyHandlerRestart(restart,
				System.nanoTime() + TimeUnit.SECONDS.toNanos(1)));
		validation.start();
		assertTrue(entered.await(1, TimeUnit.SECONDS));

		plugin.abortBackendProxyHandlerRestart(restart);
		verify(replacement, never()).close();
		release.countDown();
		validation.join(TimeUnit.SECONDS.toMillis(1));
		assertFalse(validation.isAlive(), "validation must finish and perform the requested rollback");

		verify(replacement, org.mockito.Mockito.timeout(1_000).times(1)).close();
		verify(previous).restoreAfterFailedReplacement(replacement);
	}

	@Test
	void stagedRedisAbortFencesOnBukkitButClosesTheReplacementOffThread() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement);
		Field completed = VotingPluginMain.BackendProxyRestart.class.getDeclaredField("redisHandoffCompleted");
		completed.setAccessible(true);
		completed.setBoolean(restart, true);
		CountDownLatch closeStarted = new CountDownLatch(1);
		CountDownLatch releaseClose = new CountDownLatch(1);
		java.util.concurrent.atomic.AtomicReference<String> closeThread = new java.util.concurrent.atomic.AtomicReference<>();
		doAnswer(invocation -> {
			closeThread.set(Thread.currentThread().getName());
			closeStarted.countDown();
			releaseClose.await(1, TimeUnit.SECONDS);
			return null;
		}).when(replacement).close();

		try {
			org.junit.jupiter.api.Assertions.assertTimeoutPreemptively(java.time.Duration.ofMillis(250),
					() -> plugin.abortBackendProxyHandlerRestart(restart));
			assertTrue(closeStarted.await(1, TimeUnit.SECONDS));
			assertTrue(closeThread.get().startsWith("VotingPlugin-Staged-Redis-Rollback"));
		} finally {
			releaseClose.countDown();
		}
		verify(replacement, org.mockito.Mockito.timeout(1_000)).close();
	}

	@Test
	void stagedRedisAbortBeforeHandoffClosesTheReplacementOffThread() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		when(replacement.getMethod()).thenReturn(BungeeMethod.REDIS);
		setBackendProxyHandler(plugin, previous);
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement);
		CountDownLatch closeStarted = new CountDownLatch(1);
		CountDownLatch releaseClose = new CountDownLatch(1);
		java.util.concurrent.atomic.AtomicReference<String> closeThread = new java.util.concurrent.atomic.AtomicReference<>();
		doAnswer(invocation -> {
			closeThread.set(Thread.currentThread().getName());
			closeStarted.countDown();
			releaseClose.await(1, TimeUnit.SECONDS);
			return null;
		}).when(replacement).close();

		try {
			org.junit.jupiter.api.Assertions.assertTimeoutPreemptively(java.time.Duration.ofMillis(250),
					() -> plugin.abortBackendProxyHandlerRestart(restart));
			assertTrue(closeStarted.await(1, TimeUnit.SECONDS));
			assertTrue(closeThread.get().startsWith("VotingPlugin-Staged-Redis-Rollback"));
		} finally {
			releaseClose.countDown();
		}
		verify(replacement, org.mockito.Mockito.timeout(1_000)).close();
	}

	@Test
	void restoresPreviousHandlerWhenPreparedDeliveryAdmissionFails() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		doThrow(new IllegalStateException("handoff admission failed"))
				.when(previous).completeHttpHandoff(replacement);

		assertThrows(IllegalStateException.class,
				() -> plugin.completeBackendProxyHandlerRestart(restart(previous, replacement)));

		assertSame(previous, plugin.getBackendProxyHandler());
		verify(replacement).close();
		verify(previous).restoreAfterFailedReplacement();
		verify(previous).refreshPresenceAfterFailedReplacement();
		verify(previous, never()).close();
	}

	@Test
	void predecessorCleanupFailureDoesNotRollBackPublishedReplacement() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		when(plugin.getLogger()).thenReturn(mock(java.util.logging.Logger.class));
		Config config = mock(Config.class);
		when(config.getData()).thenReturn(mock(FileConfiguration.class));
		when(plugin.getConfigFile()).thenReturn(config);
		doAnswer(invocation -> null).when(plugin).debug(org.mockito.ArgumentMatchers.any(Throwable.class));
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		BackendProxyHandler replacement = mock(BackendProxyHandler.class);
		setBackendProxyHandler(plugin, previous);
		doThrow(new IllegalStateException("listener did not stop")).when(previous).close();
		VotingPluginMain.BackendProxyRestart restart = restart(previous, replacement);

		assertDoesNotThrow(() -> plugin.completeBackendProxyHandlerRestart(restart));

		assertSame(replacement, plugin.getBackendProxyHandler());
		assertFalse(plugin.requestBackendProxyHandlerRestartAbandonment(restart),
				"published runtime state must not be treated as rollbackable");
		verify(previous, org.mockito.Mockito.timeout(1_000)).close();
		org.mockito.InOrder publication = org.mockito.Mockito.inOrder(previous, replacement);
		publication.verify(previous).completeHttpHandoff(replacement);
		publication.verify(replacement).activateInboundMessages();
		publication.verify(replacement).replayRedisAfterHandoffPublication();
		publication.verify(previous).close();
	}

	@Test
	void disablingBungeeCoordinationDrainsActiveHttpTransportBeforeClose() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BungeeSettings settings = mock(BungeeSettings.class);
		when(settings.isUseBungeecoord()).thenReturn(false);
		setField(plugin, "bungeeSettings", settings);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		when(previous.getMethod()).thenReturn(BungeeMethod.HTTP);
		when(previous.requiresPreparationForReplacement()).thenReturn(true);
		when(previous.prepareForReplacement(org.mockito.ArgumentMatchers.isNull(),
				org.mockito.ArgumentMatchers.anyLong())).thenReturn(true);
		when(previous.commitPreparedDisable()).thenReturn(true);
		setBackendProxyHandler(plugin, previous);
		VotingPluginMain.BackendProxyRestart restart = plugin.prepareBackendProxyHandlerRestart();

		plugin.validateBackendProxyHandlerRestart(restart, System.nanoTime() + 1_000_000_000L);
		plugin.completeBackendProxyHandlerRestart(restart);

		verify(previous, org.mockito.Mockito.timeout(1_000)).close();
		org.mockito.InOrder disable = org.mockito.Mockito.inOrder(previous);
		disable.verify(previous).preparePresenceForDisable(org.mockito.ArgumentMatchers.anyLong());
		disable.verify(previous).prepareForReplacement(org.mockito.ArgumentMatchers.isNull(),
				org.mockito.ArgumentMatchers.anyLong());
		disable.verify(previous).commitPreparedDisable();
		disable.verify(previous).close();
		assertNull(plugin.getBackendProxyHandler());
	}

	@Test
	void disablingKeepsPreviousHandlerWhenPreparationAcceptedAnotherDelivery() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BungeeSettings settings = mock(BungeeSettings.class);
		when(settings.isUseBungeecoord()).thenReturn(false);
		setField(plugin, "bungeeSettings", settings);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		when(previous.requiresPreparationForReplacement()).thenReturn(true);
		when(previous.prepareForReplacement(org.mockito.ArgumentMatchers.isNull(),
				org.mockito.ArgumentMatchers.anyLong())).thenReturn(true);
		when(previous.commitPreparedDisable()).thenReturn(false);
		setBackendProxyHandler(plugin, previous);
		VotingPluginMain.BackendProxyRestart restart = plugin.prepareBackendProxyHandlerRestart();

		plugin.validateBackendProxyHandlerRestart(restart, System.nanoTime() + 1_000_000_000L);
		assertThrows(IllegalStateException.class, () -> plugin.completeBackendProxyHandlerRestart(restart));
		plugin.abortBackendProxyHandlerRestart(restart);

		assertSame(previous, plugin.getBackendProxyHandler());
		verify(previous, never()).close();
		verify(previous).restoreAfterFailedReplacement();
		verify(previous).restorePresenceAfterFailedDisablePreparation();
	}

	@Test
	void disablingMqttTransportPreparesPresenceOffTheBukkitPublicationPath() throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
		BungeeSettings settings = mock(BungeeSettings.class);
		when(settings.isUseBungeecoord()).thenReturn(false);
		setField(plugin, "bungeeSettings", settings);
		BackendProxyHandler previous = mock(BackendProxyHandler.class);
		when(previous.getMethod()).thenReturn(BungeeMethod.MQTT);
		when(previous.commitPreparedDisable()).thenReturn(true);
		setBackendProxyHandler(plugin, previous);
		VotingPluginMain.BackendProxyRestart restart = plugin.prepareBackendProxyHandlerRestart();

		plugin.validateBackendProxyHandlerRestart(restart, System.nanoTime() + 1_000_000_000L);
		plugin.completeBackendProxyHandlerRestart(restart);

		verify(previous, org.mockito.Mockito.timeout(1_000)).close();
		org.mockito.InOrder disable = org.mockito.Mockito.inOrder(previous);
		disable.verify(previous).preparePresenceForDisable(org.mockito.ArgumentMatchers.anyLong());
		verify(previous, never()).preparePresenceForDisable();
		verify(previous, never()).prepareForReplacement(org.mockito.ArgumentMatchers.isNull(),
				org.mockito.ArgumentMatchers.anyLong());
		disable.verify(previous).commitPreparedDisable();
		disable.verify(previous).close();
		assertNull(plugin.getBackendProxyHandler());
	}

	private VotingPluginMain.BackendProxyRestart restart(BackendProxyHandler previous,
			BackendProxyHandler replacement) throws Exception {
		return restart(previous, replacement, false);
	}

	private VotingPluginMain.BackendProxyRestart restart(BackendProxyHandler previous,
			BackendProxyHandler replacement, boolean previousRequiresPreparation) throws Exception {
		Constructor<VotingPluginMain.BackendProxyRestart> constructor = VotingPluginMain.BackendProxyRestart.class
				.getDeclaredConstructor(BackendProxyHandler.class, BackendProxyHandler.class, boolean.class, boolean.class);
		constructor.setAccessible(true);
		return ReflectiveAccess.newInstance(constructor, new Object[]{previous, replacement, replacement == null, previousRequiresPreparation});
	}

	private void setBackendProxyHandler(VotingPluginMain plugin, BackendProxyHandler handler) throws Exception {
		setField(plugin, "backendProxyHandler", handler);
	}

	private void setField(VotingPluginMain plugin, String name, Object value) throws Exception {
		Field field = VotingPluginMain.class.getDeclaredField(name);
		field.setAccessible(true);
		ReflectiveAccess.set(field, plugin, value);
	}

	private void setRestartField(VotingPluginMain.BackendProxyRestart restart, String name, Object value)
			throws Exception {
		Field field = VotingPluginMain.BackendProxyRestart.class.getDeclaredField(name);
		field.setAccessible(true);
		ReflectiveAccess.set(field, restart, value);
	}
}
