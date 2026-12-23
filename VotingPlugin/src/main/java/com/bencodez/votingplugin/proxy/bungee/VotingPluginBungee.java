package com.bencodez.votingplugin.proxy.bungee;

import java.io.ByteArrayInputStream;
import java.io.DataInputStream;
import java.io.File;
import java.io.InputStreamReader;
import java.io.Reader;
import java.io.IOException;
import java.net.URL;
import java.security.CodeSource;
import java.util.Collection;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.Locale;
import java.util.Map.Entry;
import java.util.Queue;
import java.util.List;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.function.BooleanSupplier;
import java.util.zip.ZipEntry;
import java.util.zip.ZipInputStream;

import com.bencodez.simpleapi.sql.mysql.config.MysqlConfig;
import com.bencodez.simpleapi.sql.mysql.config.MysqlConfigBungee;
import com.bencodez.votingplugin.proxy.IncomingVoteRuntimeResult;
import com.bencodez.votingplugin.proxy.PendingIncomingVote;
import com.bencodez.votingplugin.proxy.PendingIncomingVoteQueue;
import com.bencodez.votingplugin.proxy.PendingIncomingVoteJournal;
import com.bencodez.votingplugin.proxy.ProxyRuntimeReplacementLifecycle;
import com.bencodez.votingplugin.proxy.VotingPluginProxy;
import com.bencodez.votingplugin.proxy.VotingPluginProxyConfig;
import com.bencodez.votingplugin.proxy.VotingPluginProxy.VoteRetryException;
import com.bencodez.votingplugin.util.MinecraftUsernameValidator;
import com.bencodez.votingplugin.util.ServiceSiteValidator;
import com.bencodez.votingplugin.timequeue.VoteTimeQueue;

import lombok.Getter;
import net.md_5.bungee.api.ChatColor;
import net.md_5.bungee.api.chat.TextComponent;
import net.md_5.bungee.api.connection.ProxiedPlayer;
import net.md_5.bungee.api.connection.Server;
import net.md_5.bungee.api.event.PluginMessageEvent;
import net.md_5.bungee.api.plugin.Listener;
import net.md_5.bungee.api.plugin.Plugin;
import net.md_5.bungee.api.scheduler.ScheduledTask;
import net.md_5.bungee.config.Configuration;
import net.md_5.bungee.config.ConfigurationProvider;
import net.md_5.bungee.event.EventHandler;

/**
 * VotingPlugin proxy implementation for BungeeCord.
 * 
 * Supports a true hot reload (no proxy restart required) by:
 * <ul>
 * <li>Stopping the old {@link VotingPluginProxy} runtime</li>
 * <li>Reloading configuration</li>
 * <li>Re-registering the plugin message channel if it changed</li>
 * <li>Creating a fresh {@link VotingPluginProxy} instance (constructor-time
 * state refreshed)</li>
 * <li>Re-initializing caches and rescheduling tasks</li>
 * </ul>
 * 
 */
public class VotingPluginBungee extends Plugin implements Listener {

    static Collection<String> installedPluginNames(Collection<Plugin> plugins) {
        return plugins.stream().map(plugin -> plugin.getDescription().getName())
                .filter(name -> name != null && !name.isBlank()).limit(128).toList();
    }

	@Getter
	private BungeeConfig config;

	private BungeeJsonNonVotedPlayersCache nonVotedPlayersCache;
	private BungeeJsonVoteCache voteCacheFile;

	private String buildNumber = "NOTSET";

	/**
	 * Votifier listener (registered only once).
	 */
	private VoteEventBungee voteEventBungee;

	@Getter
	private volatile VotingPluginProxy votingPluginProxy;

	@Getter
	private ScheduledExecutorService timer;

	private ScheduledTask voteCheckTask;
	private ScheduledTask cacheSaveTask;

	/**
	 * Reload synchronization lock.
	 */
	private final Object reloadLock = new Object();

	/**
	 * True while reload is in progress.
	 */
	private volatile boolean reloading = false;

	/**
	 * True only after the proxy runtime and required Votifier listener are ready.
	 * This prevents a partially initialized plugin from advertising normal service.
	 */
	private volatile boolean runtimeOperational = false;
	/** True once shared runtime state loaded, even if platform tasks need a retry. */
	private volatile boolean runtimeInitialized = false;

	/**
	 * Plugin messages received during reload are queued and replayed after reload.
	 */
	private final Queue<QueuedPluginMessage> queuedPluginMessages = new ConcurrentLinkedQueue<>();
	private final PendingIncomingVoteQueue pendingIncomingVotes = new PendingIncomingVoteQueue();
	private PendingIncomingVoteJournal pendingIncomingVoteJournal;
	private PendingIncomingVoteJournal pendingIncomingVoteRescueJournal;

	/**
	 * Logs debug output if enabled in config.
	 *
	 * @param msg message to log
	 */
	public void debug(String msg) {
		if (config != null && config.getDebug()) {
			getLogger().info("Debug: " + msg);
		}
	}

	/**
	 * Alias for debug for existing call sites.
	 *
	 * @param msg message to log
	 */
	public void debug2(String msg) {
		debug(msg);
	}

	/**
	 * Gets servers eligible for proxy operations.
	 *
	 * @return server names
	 */
	public Set<String> getAvailableAllServers() {
		Set<String> servers = new HashSet<String>();
		if (config.getWhiteListedServers().isEmpty()) {
			for (String s : getProxy().getServers().keySet()) {
				if (!config.getBlockedServers().contains(s)) {
					servers.add(s);
				}
			}
		} else {
			servers.addAll(config.getWhiteListedServers());
		}
		return servers;
	}

	/**
	 * Gets proper player name if online, otherwise returns stored name.
	 *
	 * @param uuid        uuid string
	 * @param currentName current name
	 * @return proper name if online
	 */
	public String getProperPlayerName(String uuid, String currentName) {
		ProxiedPlayer p = getProxy().getPlayer(UUID.fromString(uuid));
		if (p != null && p.isConnected()) {
			return p.getName();
		}
		return currentName;
	}

	/**
	 * Loads votingpluginversion.yml from jar if present.
	 *
	 * @return configuration or null
	 */
	private Configuration getVersionFile() {
		try {
			CodeSource src = this.getClass().getProtectionDomain().getCodeSource();
			if (src != null) {
				URL jar = src.getLocation();
				ZipInputStream zip = new ZipInputStream(jar.openStream());
				while (true) {
					ZipEntry e = zip.getNextEntry();
					if (e != null) {
						if ("votingpluginversion.yml".equals(e.getName())) {
							Reader defConfigStream = new InputStreamReader(zip);
							if (defConfigStream != null) {
								Configuration conf = ConfigurationProvider
										.getProvider(net.md_5.bungee.config.YamlConfiguration.class)
										.load(defConfigStream);
								defConfigStream.close();
								return conf;
							}
						}
					}
				}
			}
		} catch (Exception e) {
			// ignore
		}
		return null;
	}

	/**
	 * Loads build number from embedded version file.
	 */
	public void loadVersionFile() {
		Configuration conf = getVersionFile();
		if (conf != null) {
			buildNumber = conf.getString("buildnumber", "NOTSET");
		}
	}

	@Override
	public void onEnable() {
		timer = Executors.newScheduledThreadPool(1);

		getProxy().getPluginManager().registerListener(this, this);

		config = new BungeeConfig(this);
		config.load();
		ensureCommunicationSecret();

		getProxy().getPluginManager().registerCommand(this, new VotingPluginBungeeCommand(this));

		// Ensure channel registered
		try {
			getProxy().registerChannel(config.getPluginMessageChannel());
		} catch (Exception ignored) {
		}

		initializeFirstRuntime();
		if (!runtimeOperational) {
			getLogger().severe("VotingPlugin proxy runtime failed to initialize; votes are NOT being processed.");
			throw new IllegalStateException("VotingPlugin proxy runtime failed to initialize");
		}

		loadVersionFile();
		getLogger().info("VotingPlugin loaded, using method: " + getVotingPluginProxy().getMethod().toString());
		if (!"NOTSET".equals(buildNumber)) {
			getLogger().info("Detected using dev build number: " + buildNumber);
		}
	}

	@Override
	public void onDisable() {
		synchronized (reloadLock) {
			pendingIncomingVotes.closeAdmission();
			// Shutdown is terminal. A live event must fail after this lock is released
			// rather than scheduling a retry against a timer that is being stopped.
			reloading = false;
			runtimeOperational = false;
			runtimeInitialized = false;
			if (!persistPendingIncomingVotes(votingPluginProxy, "proxy shutdown")) {
				getLogger().severe("Proxy shutdown cannot safely continue because accepted votes could not be journaled");
				return;
			}

			cancelPlatformTasks();

			try {
				if (votingPluginProxy != null) {
					votingPluginProxy.onDisable();
				}
			} catch (Exception ignored) {
			}

			try {
				if (voteCacheFile != null) {
					voteCacheFile.save();
				}
			} catch (Exception ignored) {
			}
			try {
				if (nonVotedPlayersCache != null) {
					nonVotedPlayersCache.save();
				}
			} catch (Exception ignored) {
			}

			try {
				if (timer != null) {
					timer.shutdownNow();
				}
			} catch (Exception ignored) {
			}

		}

		getLogger().info("VotingPlugin disabled");
	}

	/**
	 * Handles plugin messages from backend servers.
	 *
	 * @param ev plugin message event
	 */
	@EventHandler
	public void onPluginMessage(PluginMessageEvent ev) {
		if (config == null) {
			return;
		}

		if (!ev.getTag().equalsIgnoreCase(getConfig().getPluginMessageChannel())) {
			return;
		}

		ev.setCancelled(true);

		if (!(ev.getSender() instanceof Server)) {
			debug("Ignore plugin message (not from server)");
			return;
		}
		String sourceServer = ((Server) ev.getSender()).getInfo().getName();

		// Check before and under the lifecycle lock. The second check closes the
		// window where teardown could otherwise dispose the runtime after this event
		// observed reloading=false.
		if (reloading) {
			queuePluginMessage(sourceServer, ev.getData());
			return;
		}
		synchronized (reloadLock) {
			if (reloading) {
				queuePluginMessage(sourceServer, ev.getData());
				return;
			}
			if (!runtimeOperational || votingPluginProxy == null) {
				getLogger().severe("Plugin message received while VotingPlugin proxy runtime is not operational; message was not processed");
				return;
			}
			handlePluginMessageBytes(sourceServer, ev.getData());
		}
	}

	/**
	 * Hot-reloads the proxy runtime.
	 *
	 * <p>
	 * Two modes:
	 * </p>
	 * <ul>
	 * <li><b>Soft reload</b> ({@code loadMysql=false}): keeps the existing
	 * {@link VotingPluginProxy} instance (and its MySQL pool) alive. Only reloads
	 * config/channel and applies runtime-only changes via
	 * {@link VotingPluginProxy#reload()}.</li>
	 * <li><b>Full reload</b> ({@code loadMysql=true}): fully tears down the old
	 * runtime (including MySQL), recreates the proxy instance, reconnects MySQL
	 * from config, then calls
	 * {@link VotingPluginProxy#load(com.bencodez.votingplugin.proxy.cache.IVoteCache, com.bencodez.votingplugin.proxy.cache.nonvoted.INonVotedPlayersStorage)}.</li>
	 * </ul>
	 *
	 * @param loadMysql true to fully reinitialize MySQL and rebuild the proxy
	 *                  runtime, false for a config/runtime-only reload
	 */
	public void reloadPlugin(boolean loadMysql) {
		synchronized (reloadLock) {
			final boolean retainedRuntimeWasOperational = runtimeOperational;
			reloading = true;
			final String oldChannel = config != null ? config.getPluginMessageChannel() : null;
			cancelPlatformTasks();

			try {
				config.load();
			} catch (Exception e) {
				getLogger().severe("Failed to reload bungeeconfig.yml");
				e.printStackTrace();
			}

			try {
				String newChannel = config.getPluginMessageChannel();
				if (oldChannel != null && newChannel != null && !oldChannel.equalsIgnoreCase(newChannel)) {
					try {
						getProxy().unregisterChannel(oldChannel);
					} catch (Exception ignored) {
					}
				}
				if (newChannel != null && !newChannel.isEmpty()) {
					getProxy().registerChannel(newChannel);
				}
			} catch (Exception e) {
				e.printStackTrace();
			}

			if (!loadMysql) {
				boolean softReloadApplied = true;
				try {
					if (votingPluginProxy != null) votingPluginProxy.reload();
				} catch (Throwable t) {
					softReloadApplied = false;
					getLogger().severe("Error while applying soft reload");
					t.printStackTrace();
				}
				try {
					schedulePlatformTasks();
					if (softReloadApplied) publishRetainedRuntimeOperational();
					else runtimeOperational = retainedRuntimeWasOperational;
				} catch (Exception taskFailure) {
					runtimeOperational = false;
					getLogger().severe("VotingPlugin could not restart proxy tasks; votes are NOT being processed.");
					taskFailure.printStackTrace();
				}
				reloading = false;
				drainQueuedPluginMessagesAfterReloadLock();
				return;
			}

			try {
				if (votingPluginProxy != null
						&& votingPluginProxy.requiresHttpRetentionCheckBeforeRuntimeReplacement()) {
					votingPluginProxy.reload();
					if (votingPluginProxy.isRetainingHttpTransportForDeferredReconciliation()) {
						schedulePlatformTasks();
						publishRetainedRuntimeOperational();
						reloading = false;
						drainQueuedPluginMessagesAfterReloadLock();
						return;
					}
				}
			} catch (Throwable retentionFailure) {
				getLogger().severe("Reload aborted while checking retained HTTP delivery state; the existing runtime remains active");
				retentionFailure.printStackTrace();
				try {
					schedulePlatformTasks();
					runtimeOperational = retainedRuntimeWasOperational;
				} catch (Exception taskFailure) {
					retentionFailure.addSuppressed(taskFailure);
					runtimeOperational = false;
					getLogger().severe("VotingPlugin could not restart proxy tasks; votes are NOT being processed.");
				}
				reloading = false;
				drainQueuedPluginMessagesAfterReloadLock();
				return;
			}

			try {
				if (voteCacheFile != null) voteCacheFile.save();
			} catch (Exception ignored) {
			}
			try {
				if (nonVotedPlayersCache != null) nonVotedPlayersCache.save();
			} catch (Exception ignored) {
			}

			if (!persistPendingIncomingVotes(votingPluginProxy, "runtime replacement")) {
				getLogger().severe("Reload aborted because accepted votes could not be durably retained");
				try {
					schedulePlatformTasks();
					runtimeOperational = retainedRuntimeWasOperational;
				} catch (Exception taskFailure) {
					runtimeOperational = false;
					getLogger().severe("VotingPlugin could not restart proxy tasks; votes are NOT being processed.");
				}
				reloading = false;
				drainQueuedPluginMessagesAfterReloadLock();
				return;
			}
			try {
				ProxyRuntimeReplacementLifecycle.prepare(votingPluginProxy);
			} catch (Exception shutdownFailure) {
				getLogger().severe("Reload aborted because hosted Control did not stop safely");
				shutdownFailure.printStackTrace();
				try {
					schedulePlatformTasks();
					runtimeOperational = retainedRuntimeWasOperational;
				} catch (Exception taskFailure) {
					shutdownFailure.addSuppressed(taskFailure);
					runtimeOperational = false;
					getLogger().severe("VotingPlugin could not restart proxy tasks; votes are NOT being processed.");
				}
				reloading = false;
				drainQueuedPluginMessagesAfterReloadLock();
				return;
			}
			try {
				ProxyRuntimeReplacementLifecycle.complete(votingPluginProxy);
			} catch (Exception cleanupFailure) {
				getLogger().severe("Old proxy runtime cleanup was incomplete; replacement will continue");
				cleanupFailure.printStackTrace();
			}
			runtimeOperational = false;
			runtimeInitialized = false;

			try {
				votingPluginProxy = createProxyRuntime();
			} catch (Throwable creationFailure) {
				getLogger().severe("Reload aborted while creating the replacement proxy runtime");
				creationFailure.printStackTrace();
				reloading = false;
				return;
			}

			try {
				if (config.hasDatabaseConfigured()) {
					votingPluginProxy.loadMysql(getMysqlConfig(), getGlobalDataMysqlConfig());
				} else {
					getLogger().severe("MySQL settings not set in bungeeconfig.yml");
					votingPluginProxy.setProxyMySQL(null);
				}
			} catch (Throwable t) {
				getLogger().severe("Failed to initialize MySQL during reload");
				t.printStackTrace();
				votingPluginProxy.setProxyMySQL(null);
			}
			if (votingPluginProxy.getProxyMySQL() == null) {
				getLogger().severe("Reload aborted: Proxy MySQL is not initialized (see logs above).");
				getLogger().severe("VotingPlugin proxy runtime is NOT processing incoming votes.");
				retireFailedReplacementRuntime();
				reloading = false;
				return;
			}

			try {
				if (voteCacheFile == null) voteCacheFile = new BungeeJsonVoteCache(this);
				if (nonVotedPlayersCache == null) {
					nonVotedPlayersCache = new BungeeJsonNonVotedPlayersCache(
							new File(getDataFolder(), "nonvotedplayerscache.json"));
				}
				votingPluginProxy.load(voteCacheFile, nonVotedPlayersCache);
				if (!recoverEmergencyIncomingVotes(votingPluginProxy)) {
					throw new IllegalStateException("Emergency pending votes could not be adopted");
				}
				votingPluginProxy.reload();
				runtimeInitialized = true;
			} catch (Throwable t) {
				getLogger().severe("Reload aborted while loading proxy state");
				getLogger().severe("VotingPlugin proxy runtime is NOT processing incoming votes.");
				t.printStackTrace();
				retireFailedReplacementRuntime();
				reloading = false;
				return;
			}

			try {
				schedulePlatformTasks();
			} catch (Exception taskFailure) {
				getLogger().severe("Reload aborted while scheduling proxy tasks");
				taskFailure.printStackTrace();
				retireFailedReplacementRuntime();
				reloading = false;
				return;
			}
			if (!initVotifierListenerIfNeeded()) {
				getLogger().severe("VotingPlugin Votifier listener failed to initialize; votes are NOT being processed.");
				retireFailedReplacementRuntime();
				reloading = false;
				return;
			}

			// Publish a completely ready runtime before clearing the reload fence.
			runtimeOperational = true;
			reloading = false;
		}

		drainQueuedPluginMessages();
		if (votingPluginProxy != null) votingPluginProxy.scheduleQueuedVoteReplay();
		retryPendingIncomingVotes();
		try {
			getVotingPluginProxy().sendServerNameMessage();
		} catch (Exception ignored) {
		}
	}
	private void ensureCommunicationSecret() {
		try {
			boolean created = com.bencodez.votingplugin.proxy.security.SharedSecretKeyFile
					.ensure(getDataFolder().toPath().resolve("secretkey.key"));
			if (created) getLogger().info("Created secretkey.key for VotingPlugin communication security");
			if (!config.getCommunicationEncryption()) getLogger().warning(
					"CommunicationEncryption is disabled. Copy this proxy's secretkey.key to every VotingPlugin node, enable CommunicationEncryption everywhere, and restart (recommended).");
		} catch (java.io.IOException failure) {
			boolean required = config.getCommunicationEncryption()
					|| com.bencodez.votingplugin.proxy.security.SharedTransportEnvelopeAuthenticator.Mode
							.parse(config.getSharedTransportAuthentication())
							== com.bencodez.votingplugin.proxy.security.SharedTransportEnvelopeAuthenticator.Mode.REQUIRED;
			if (required) throw new IllegalStateException(
					"Unable to prepare required VotingPlugin communication secretkey.key", failure);
			getLogger().warning("Unable to create optional secretkey.key; continuing with legacy plaintext/unsigned communication. Fix the data-folder permissions before enabling communication security.");
		}
	}

	void initializeFirstRuntime() {
		// Full initialization creates the first runtime; there is no old runtime to retire.
		reloadPlugin(true);
	}

	public boolean isRuntimeOperational() {
		return runtimeOperational;
	}

	/** Returns whether a runtime replacement is currently in progress. */
	public boolean isReloading() {
		return reloading;
	}

	/**
	 * Admits a Votifier vote against one runtime generation. The reload lock keeps
	 * teardown from disposing the selected runtime until the vote call returns.
	 */
	public IncomingVoteRuntimeResult processIncomingVote(String player, String service, UUID voteId) {
		if (reloading) return IncomingVoteRuntimeResult.RETRY_AFTER_RELOAD;
		synchronized (reloadLock) {
			if (reloading) return IncomingVoteRuntimeResult.RETRY_AFTER_RELOAD;
			VotingPluginProxy runtime = votingPluginProxy;
			if (!runtimeOperational || runtime == null) return IncomingVoteRuntimeResult.RUNTIME_UNAVAILABLE;
			runtime.vote(player, service, true, true, 0, null, null, voteId);
			return IncomingVoteRuntimeResult.PROCESSED;
		}
	}

	/** Captured ingress survives scheduler/reload/identity-resolution delays. */
	public IncomingVoteRuntimeResult processIncomingVote(String player, String service, UUID voteId, long occurredAt) {
		if (reloading) return IncomingVoteRuntimeResult.RETRY_AFTER_RELOAD;
		synchronized (reloadLock) {
			if (reloading) return IncomingVoteRuntimeResult.RETRY_AFTER_RELOAD;
			VotingPluginProxy runtime = votingPluginProxy;
			if (!runtimeOperational || runtime == null) return IncomingVoteRuntimeResult.RUNTIME_UNAVAILABLE;
			runtime.vote(player, service, true, true, 0, null, null, voteId, occurredAt);
			return IncomingVoteRuntimeResult.PROCESSED;
		}
	}

	/** Owns a Votifier event before any fallible scheduler handoff. */
	public void acceptIncomingVote(String player, String service) {
		PendingIncomingVote pending = pendingIncomingVotes.admit(player, service);
		if (pending == null) {
			if (!pendingIncomingVotes.isAccepting()) {
				getLogger().severe("Vote received after VotingPlugin proxy shutdown began; vote was not accepted for "
						+ MinecraftUsernameValidator.sanitizeForLog(player));
				return;
			}
			synchronized (reloadLock) {
				if (!pendingIncomingVotes.isAccepting()) {
					getLogger().severe("Vote received after VotingPlugin proxy shutdown began; vote was not accepted for "
							+ MinecraftUsernameValidator.sanitizeForLog(player));
					return;
				}
				pending = new PendingIncomingVote(UUID.randomUUID(), player, service, System.currentTimeMillis());
				if (votingPluginProxy == null || !votingPluginProxy.retainIncomingVoteForRestart(pending)) {
					getLogger().severe("Pending vote admission is full and durable overflow failed; vote was not accepted for "
							+ MinecraftUsernameValidator.sanitizeForLog(player));
					return;
				}
				votingPluginProxy.scheduleQueuedVoteReplay();
				getLogger().warning("Pending vote admission is full; accepted vote was handed directly to durable recovery");
				return;
			}
		}
		retryPendingIncomingVotes();
	}

	private void schedulePendingIncomingVote(PendingIncomingVote pending, long delaySeconds) {
		if (!pendingIncomingVotes.contains(pending.getVoteId()) || !pending.beginScheduling()) return;
		Runnable wakeup = () -> {
			pending.endScheduling();
			processPendingIncomingVote(pending);
		};
		try {
			ScheduledTask accepted;
			if (delaySeconds == 0) {
				accepted = getProxy().getScheduler().runAsync(this, wakeup);
			} else {
				accepted = getProxy().getScheduler().schedule(this, wakeup, delaySeconds,
						TimeUnit.SECONDS);
			}
			if (accepted == null) {
				pending.endScheduling();
				getLogger().warning("Proxy scheduler declined pending vote processing; the accepted vote remains retained for lifecycle recovery");
			}
		} catch (RuntimeException rejected) {
			pending.endScheduling();
			getLogger().warning("Unable to schedule pending vote processing; the accepted vote remains retained for lifecycle recovery");
		}
	}

	private void processPendingIncomingVote(PendingIncomingVote pending) {
		if (!pendingIncomingVotes.contains(pending.getVoteId()) || !pending.beginProcessing()) return;
		try {
			IncomingVoteRuntimeResult result;
			synchronized (reloadLock) {
				// The lifecycle handoff may have finished while this callback waited for the lock.
				if (!pendingIncomingVotes.contains(pending.getVoteId())) return;
				result = processIncomingVote(pending.getPlayer(), pending.getService(), pending.getVoteId(), pending.getAcceptedAt());
				if (result == IncomingVoteRuntimeResult.PROCESSED) pendingIncomingVotes.complete(pending);
			}
			if (result == IncomingVoteRuntimeResult.PROCESSED) {
				getLogger().info("Vote received " + MinecraftUsernameValidator.sanitizeForLog(pending.getPlayer())
						+ " from service site " + ServiceSiteValidator.sanitizeForLog(pending.getService()));
				return;
			}
			if (result == IncomingVoteRuntimeResult.RETRY_AFTER_RELOAD) {
				schedulePendingIncomingVote(pending, 1);
				return;
			}
			persistTerminalPendingVote(pending);
		} catch (VoteRetryException retryable) {
			if (pending.incrementStorageAttempts() < 12) {
				getLogger().warning("Vote processing is waiting for durable storage; retrying shortly");
				schedulePendingIncomingVote(pending, 5);
			} else {
				persistTerminalPendingVote(pending);
			}
		} finally {
			pending.endProcessing();
		}
	}

	private void persistTerminalPendingVote(PendingIncomingVote pending) {
		synchronized (reloadLock) {
			if (!pendingIncomingVotes.contains(pending.getVoteId())) return;
			VotingPluginProxy runtime = votingPluginProxy;
			if (runtime != null && runtime.retainIncomingVoteForRestart(pending)) {
				pendingIncomingVotes.complete(pending);
				runtime.scheduleQueuedVoteReplay();
				getLogger().warning("Vote processing was handed to durable restart recovery for "
						+ MinecraftUsernameValidator.sanitizeForLog(pending.getPlayer()));
				return;
			}
		}
		getLogger().severe("Unable to durably retain accepted vote for "
				+ MinecraftUsernameValidator.sanitizeForLog(pending.getPlayer())
				+ "; keeping it in process memory and retrying the durable handoff");
		schedulePendingDurableHandoff(pending, pending.nextDurableHandoffDelaySeconds());
	}

	private void schedulePendingDurableHandoff(PendingIncomingVote pending, long delaySeconds) {
		if (!pendingIncomingVotes.contains(pending.getVoteId()) || !pending.beginScheduling()) return;
		Runnable wakeup = () -> {
			pending.endScheduling();
			if (!pendingIncomingVotes.contains(pending.getVoteId()) || !pending.beginProcessing()) return;
			try {
				persistTerminalPendingVote(pending);
			} finally {
				pending.endProcessing();
			}
		};
		try {
			ScheduledTask accepted = getProxy().getScheduler().schedule(this, wakeup, delaySeconds,
					TimeUnit.SECONDS);
			if (accepted == null) {
				pending.endScheduling();
				getLogger().warning("Proxy scheduler declined durable vote-handoff retry; the vote remains owned for lifecycle recovery");
			}
		} catch (RuntimeException rejected) {
			pending.endScheduling();
			getLogger().warning("Unable to schedule durable vote-handoff retry; the vote remains owned for lifecycle recovery");
		}
	}

	private boolean persistPendingIncomingVotes(VotingPluginProxy runtime, String reason) {
		boolean retained = true;
		List<PendingIncomingVote> emergencyPending = new ArrayList<>();
		List<VoteTimeQueue> emergencyVotes = new ArrayList<>();
		for (PendingIncomingVote pending : pendingIncomingVotes.snapshot()) {
			if (runtime != null && runtime.retainIncomingVoteForRestart(pending)) {
				pendingIncomingVotes.complete(pending);
			} else {
				retained = false;
				emergencyPending.add(pending);
				VoteTimeQueue recovery = runtime == null
						? new VoteTimeQueue(pending.getVoteId(), pending.getPlayer(), pending.getService(), pending.getAcceptedAt())
						: runtime.snapshotIncomingVoteForRestart(pending);
				if (recovery == null) recovery = new VoteTimeQueue(pending.getVoteId(), pending.getPlayer(),
						pending.getService(), pending.getAcceptedAt());
				emergencyVotes.add(recovery);
				getLogger().severe("Unable to retain accepted vote during " + reason + " for "
						+ MinecraftUsernameValidator.sanitizeForLog(pending.getPlayer()));
			}
		}
		if (!emergencyVotes.isEmpty()) {
			try {
				pendingIncomingVoteJournal().merge(emergencyVotes);
				if (runtime != null) runtime.confirmEmergencyDelayRejectionsRetained(emergencyVotes);
				for (PendingIncomingVote pending : emergencyPending) pendingIncomingVotes.complete(pending);
				retained = true;
				getLogger().warning("Accepted votes were preserved in the emergency lifecycle journal during " + reason);
			} catch (IOException | RuntimeException journalFailure) {
				getLogger().severe("Unable to write the primary emergency pending-vote journal: " + journalFailure.getMessage());
				try {
					pendingIncomingVoteRescueJournal().merge(emergencyVotes);
					if (runtime != null) runtime.confirmEmergencyDelayRejectionsRetained(emergencyVotes);
					for (PendingIncomingVote pending : emergencyPending) pendingIncomingVotes.complete(pending);
					retained = true;
					getLogger().warning("Accepted votes were preserved in the sibling rescue journal during " + reason);
				} catch (IOException | RuntimeException rescueFailure) {
					getLogger().severe("Unable to write the sibling pending-vote rescue journal: "
							+ rescueFailure.getMessage());
				}
			}
		}
		return retained;
	}

	private PendingIncomingVoteJournal pendingIncomingVoteJournal() {
		if (pendingIncomingVoteJournal == null) {
			pendingIncomingVoteJournal = new PendingIncomingVoteJournal(getDataFolder().toPath());
		}
		return pendingIncomingVoteJournal;
	}

	private PendingIncomingVoteJournal pendingIncomingVoteRescueJournal() {
		if (pendingIncomingVoteRescueJournal == null) {
			pendingIncomingVoteRescueJournal = PendingIncomingVoteJournal.rescue(getDataFolder().toPath());
		}
		return pendingIncomingVoteRescueJournal;
	}

	private boolean recoverEmergencyIncomingVotes(VotingPluginProxy runtime) {
		boolean primaryRecovered = recoverEmergencyIncomingVotes(runtime, pendingIncomingVoteJournal());
		boolean rescueRecovered = recoverEmergencyIncomingVotes(runtime, pendingIncomingVoteRescueJournal());
		return primaryRecovered && rescueRecovered;
	}

	private boolean recoverEmergencyIncomingVotes(VotingPluginProxy runtime, PendingIncomingVoteJournal journal) {
		try {
			List<VoteTimeQueue> remaining = new ArrayList<>();
			for (VoteTimeQueue vote : journal.load()) {
				if (!runtime.retainIncomingVoteForRestart(vote)) remaining.add(vote);
			}
			journal.replace(remaining);
			return remaining.isEmpty();
		} catch (IOException failure) {
			getLogger().severe("Unable to recover the emergency pending-vote journal: " + failure.getMessage());
			return false;
		}
	}

	private void retryPendingIncomingVotes() {
		for (PendingIncomingVote pending : pendingIncomingVotes.snapshot()) {
			schedulePendingIncomingVote(pending, 0);
		}
	}

	/** Stops every partially initialized replacement component after a terminal load failure. */
	private void retireFailedReplacementRuntime() {
		runtimeOperational = false;
		runtimeInitialized = false;
		cancelPlatformTasks();
		try {
			if (votingPluginProxy != null) votingPluginProxy.onDisable();
		} catch (Exception cleanupFailure) {
			getLogger().severe("Failed replacement runtime cleanup was incomplete");
			cleanupFailure.printStackTrace();
		}
	}

	/** Restores readiness only for a retained runtime whose shared state finished loading. */
	void publishRetainedRuntimeOperational() {
		if (!runtimeInitialized) {
			runtimeOperational = false;
			getLogger().severe("Soft reload cannot make an incomplete proxy runtime operational; run a full reload.");
			return;
		}
		runtimeOperational = true;
	}

	/** The retention branch returns from inside reloadLock; drain only after that lock is released. */
	private void drainQueuedPluginMessagesAfterReloadLock() {
		Thread drain = new Thread(() -> {
			synchronized (reloadLock) {
				// Acquire/release establishes that the returning reload has left its lock.
			}
			drainQueuedPluginMessages();
			if (votingPluginProxy != null) votingPluginProxy.scheduleQueuedVoteReplay();
			retryPendingIncomingVotes();
		}, "VotingPlugin-Bungee-Reload-Queue-Drain");
		drain.setDaemon(true);
		drain.start();
	}

	/** Runs a scheduled deferred replacement only if it is still current while holding reloadLock. */
	private void reloadPluginIfCurrent(boolean loadMysql, BooleanSupplier stillCurrent) {
		synchronized (reloadLock) {
			if (!stillCurrent.getAsBoolean()) return;
			reloadPlugin(loadMysql);
		}
	}

	/**
	 * Creates a new VotingPluginProxy instance wired to this platform.
	 *
	 * @return new proxy runtime
	 */
	private VotingPluginProxy createProxyRuntime() {
		return new VotingPluginProxy() {

			@Override
			public void broadcast(String message) {
				getProxy().broadcast(new TextComponent(ChatColor.translateAlternateColorCodes('&', message)));
			}

			@Override
			public void debug(String str) {
				debug2(str);
			}

			@Override
			public Set<String> getAllAvailableServers() {
				return getAvailableAllServers();
			}

			@Override
			public Set<String> getAllConfiguredServers() {
				return new HashSet<>(getProxy().getServers().keySet());
			}

			@Override
			public VotingPluginProxyConfig getConfig() {
				return config;
			}

			@Override
			public String getProxyPlatform() {
				return "BUNGEECORD";
			}

			@Override
			public Collection<String> getInstalledPluginNames() {
				return installedPluginNames(getProxy().getPluginManager().getPlugins());
			}

			@Override
			public Collection<Object> getDiagnosticProviders() {
				return new ArrayList<>(getProxy().getPluginManager().getPlugins());
			}

			@Override
			public String getCurrentPlayerServer(String player) {
				ProxiedPlayer p = getProxy().getPlayer(player);
				if (p != null && p.getServer() != null) {
					return p.getServer().getInfo().getName();
				}
				return "";
			}

			@Override
			public File getDataFolderPlugin() {
				return getDataFolder();
			}

			@Override
			public String getProperName(String uuid, String playerName) {
				return getProperPlayerName(uuid, playerName);
			}

			@Override
			public String getUUID(String playerName) {
				if (playerName == null || playerName.isEmpty() || "null".equalsIgnoreCase(playerName)) {
					return "";
				}

				if (!config.getOnlineMode()) {
					return UUID.nameUUIDFromBytes(("OfflinePlayer:" + playerName.toLowerCase(Locale.ROOT).trim())
							.getBytes(java.nio.charset.StandardCharsets.UTF_8)).toString();
				}

				ProxiedPlayer p = getProxy().getPlayer(playerName);
				if (p != null && p.isConnected()) {
					playerName = p.getName();
				}

				for (Entry<UUID, String> entry : getVotingPluginProxy().getUuidPlayerNameCache().entrySet()) {
					String cachedName = entry.getValue();
					if (cachedName != null && cachedName.equalsIgnoreCase(playerName)) {
						playerName = cachedName;
						break;
					}
				}

				if (p != null && p.isConnected()) {
					return p.getUniqueId().toString();
				}

				for (Entry<UUID, String> entry : getVotingPluginProxy().getUuidPlayerNameCache().entrySet()) {
					if (entry.getValue() != null && entry.getValue().equalsIgnoreCase(playerName)) {
						return entry.getKey().toString();
					}
				}

				if (getVotingPluginProxy().getProxyMySQL() != null) {
					String str = getVotingPluginProxy().getProxyMySQL().getUUID(playerName);
					if (str != null) {
						return str;
					}
				}

				return getVotingPluginProxy().getNonVotedPlayersCache().getUUID(playerName);
			}

			@Override
			public String getPluginVersion() {
				return getDescription().getVersion();
			}

			@Override
			public int getVoteCacheCurrentVotePartyVotes() {
				return voteCacheFile.getVotePartyCurrentVotes();
			}

			@Override
			public long getVoteCacheLastUpdated() {
				return voteCacheFile.getLong("Time.LastUpdated", 0L);
			}

			@Override
			public int getVoteCachePrevDay() {
				return voteCacheFile.getInt("Time.Day", 0);
			}

			@Override
			public String getVoteCachePrevMonth() {
				return voteCacheFile.getString("Time.Month", "");
			}

			@Override
			public int getVoteCachePrevWeek() {
				return voteCacheFile.getInt("Time.Week", 0);
			}

			@Override
			public int getVoteCacheVotePartyIncreaseVotesRequired() {
				return voteCacheFile.getVotePartyInreaseVotesRequired();
			}

			@Override
			public Collection<String> getVoteCachePendingVotePartyServers() {
				return voteCacheFile.getPendingVotePartyRewardServers();
			}

			@Override
			public Collection<String> getVoteCachePendingVotePartyRewardIds(String server) {
				return voteCacheFile.getPendingVotePartyRewardIds(server);
			}

			@Override
			public com.bencodez.votingplugin.proxy.cache.PendingVotePartyProxyEffects getVoteCachePendingVotePartyProxyEffects() {
				return voteCacheFile.getPendingVotePartyProxyEffects();
			}

			@Override
			public com.bencodez.votingplugin.proxy.cache.PendingVotePartyProxyEffects getVoteCacheQuarantinedVotePartyProxyEffects() {
				return voteCacheFile.getQuarantinedVotePartyProxyEffects();
			}

			@Override
			public boolean isPlayerOnline(String playerName) {
				ProxiedPlayer player = getProxy().getPlayer(playerName);
				return player != null && player.isConnected();
			}

			@Override
			public boolean isServerValid(String server) {
				return getProxy().getServerInfo(server) != null;
			}

			@Override
			public boolean isSomeoneOnlineServer(String server) {
				return getProxy().getServerInfo(server) != null
						&& !getProxy().getServerInfo(server).getPlayers().isEmpty();
			}

			@Override
			public boolean isVoteCacheIgnoreTime() {
				return voteCacheFile.getBoolean("Time.IgnoreTime", false);
			}

			@Override
			public void log(String message) {
				getLogger().info(message);
			}

			@Override
			public void logSevere(String message) {
				getLogger().severe(message);
			}

			@Override
			public void runAsync(Runnable run) {
				runAsyncNow(run);
			}

			@Override
			public void runConsoleCommand(String command) {
				getProxy().getPluginManager().dispatchCommand(getProxy().getConsole(), command);
			}

			@Override
			protected java.util.concurrent.CompletableFuture<Void> runVotePartyConsoleCommand(String command) {
				if (!getProxy().getPluginManager().dispatchCommand(getProxy().getConsole(), command)) {
					return java.util.concurrent.CompletableFuture.failedFuture(
							new IllegalStateException("Bungee declined the vote-party proxy command"));
				}
				return java.util.concurrent.CompletableFuture.completedFuture(null);
			}

			@Override
			public void saveVoteCacheFile() {
				voteCacheFile.save();
			}

			@Override
			public void saveVotePartyStateDurably() throws java.io.IOException {
				com.bencodez.votingplugin.proxy.cache.VotePartyCacheDurability.saveAndVerify(
						new File(getDataFolder(), "votecache.json").toPath(), voteCacheFile);
			}

			@Override
			public boolean sendPluginMessageData(String server, String channel, byte[] data, boolean queue) {
				if (getProxy().getServerInfo(server) != null) {
					return getProxy().getServerInfo(server).sendData(channel, data, queue);
				}
				return false;
			}

			@Override
			public void setVoteCacheLastUpdated() {
				voteCacheFile.setLong("Time.LastUpdated", System.currentTimeMillis());
				voteCacheFile.save();
			}

			@Override
			public void setVoteCachePrevDay(int day) {
				voteCacheFile.setInt("Time.Day", day);
				voteCacheFile.save();
			}

			@Override
			public void setVoteCachePrevMonth(String text) {
				voteCacheFile.setString("Time.Month", text);
				voteCacheFile.save();
			}

			@Override
			public void setVoteCachePrevWeek(int week) {
				voteCacheFile.setInt("Time.Week", week);
				voteCacheFile.save();
			}

			@Override
			public void setVoteCacheVoteCacheIgnoreTime(boolean ignore) {
				voteCacheFile.setBoolean("Time.IgnoreTime", ignore);
				voteCacheFile.save();
			}

			@Override
			public void setVoteCacheVotePartyCurrentVotes(int votes) {
				voteCacheFile.setVotePartyCurrentVotes(votes);
			}

			@Override
			public void setVoteCacheVotePartyIncreaseVotesRequired(int votes) {
				voteCacheFile.setVotePartyInreaseVotesRequired(votes);
			}

			@Override
			public void setVoteCachePendingVotePartyReward(String server, String deliveryId, boolean pending) {
				voteCacheFile.setPendingVotePartyReward(server, deliveryId, pending);
			}

			@Override
			public void setVoteCachePendingVotePartyProxyEffects(
					com.bencodez.votingplugin.proxy.cache.PendingVotePartyProxyEffects effects) {
				voteCacheFile.setPendingVotePartyProxyEffects(effects);
			}

			@Override
			public void setVoteCacheQuarantinedVotePartyProxyEffects(
					com.bencodez.votingplugin.proxy.cache.PendingVotePartyProxyEffects effects) {
				voteCacheFile.setQuarantinedVotePartyProxyEffects(effects);
			}

			@Override
			public void warn(String message) {
				getLogger().warning(message);
			}

			@Override
			public void reloadCore(boolean mysql) {
				// mysql==true should do full reloadall behavior on the platform
				reloadPlugin(mysql);
			}

			@Override
			protected void reloadDeferredHttpTransportCore(long generation) {
				reloadPluginIfCurrent(true, () -> isDeferredHttpTransportGenerationCurrent(generation));
			}

			@Override
			public void reloadControlConfiguration() throws Exception {
				config.loadControlConfiguration();
				reloadFromControl();
			}

			@Override
			public ScheduledExecutorService getScheduler() {
				return timer;
			}

			@Override
			public MysqlConfig getVoteCacheMySQLConfig() {
				return new MysqlConfigBungee(config.getData().getSection("VoteCache"));
			}

			@Override
			public MysqlConfig getNonVotedCacheMySQLConfig() {
				return new MysqlConfigBungee(config.getData().getSection("NonVotedCache"));
			}

			@Override
			public MysqlConfig getVoteLoggingMySQLConfig() {
				return new MysqlConfigBungee(config.getData().getSection("VoteLogging"));
			}

			@Override
			public void loadTaskTimer(Runnable runnable, long delaySeconds, long repeatSeconds) {
				timer.scheduleAtFixedRate(runnable, delaySeconds, repeatSeconds, TimeUnit.SECONDS);
			}

		};
	}

	/**
	 * Gets the MySQL configuration for Bungee.
	 *
	 * <p>
	 * Prefers the "Database" section if it exists and contains keys; otherwise
	 * falls back to legacy root keys.
	 * </p>
	 *
	 * @return mysql config (never null)
	 */
	public MysqlConfig getMysqlConfig() {
		Configuration data = config.getData();
		Configuration db = config.sectionOrNull(data, "Database");

		if (isMissingOrEmptySection(db)) {
			// legacy root keys
			return new MysqlConfigBungee(data);
		}

		return new MysqlConfigBungee(db);
	}

	/**
	 * Checks whether a configuration section is missing or empty.
	 *
	 * @param section config section (may be null)
	 * @return true if null or contains no keys
	 */
	private static boolean isMissingOrEmptySection(Configuration section) {
		if (section == null) {
			return true;
		}
		return section.getKeys() == null || section.getKeys().isEmpty();
	}

	public MysqlConfig getGlobalDataMysqlConfig() {
		return new MysqlConfigBungee(config.getData().getSection("GlobalData"));
	}

	/**
	 * Initializes the Votifier listener when Votifier is present and enabled.
	 * The listener field is published only after platform registration succeeds so
	 * a later reload can retry a failed registration.
	 *
	 * @return true when vote receipt is intentionally unavailable or ready
	 */
	boolean initVotifierListenerIfNeeded() {
		try {
			requireVotifierEventClass();
		} catch (ClassNotFoundException e) {
			getVotingPluginProxy().setVotifierEnabled(false);
			return true;
		} catch (LinkageError incompatible) {
			getLogger().severe("Votifier is present but its event API could not be loaded");
			if (getConfig().getDebug()) incompatible.printStackTrace();
			return false;
		}

		if (!getVotingPluginProxy().isVotifierEnabled() || voteEventBungee != null) return true;
		try {
			VoteEventBungee candidate = createVotifierListener();
			getProxy().getPluginManager().registerListener(this, candidate);
			voteEventBungee = candidate;
			return true;
		} catch (RuntimeException | LinkageError e) {
			getLogger().severe("Unable to register the Votifier listener: " + e.getMessage());
			if (getConfig().getDebug()) e.printStackTrace();
			return false;
		}
	}

	void requireVotifierEventClass() throws ClassNotFoundException {
		Class.forName("com.vexsoftware.votifier.bungee.events.VotifierEvent");
	}

	VoteEventBungee createVotifierListener() {
		return new VoteEventBungee(this);
	}

	/**
	 * Cancels Bungee scheduled tasks owned by this plugin.
	 */
	private void cancelPlatformTasks() {
		try {
			if (voteCheckTask != null) {
				voteCheckTask.cancel();
				voteCheckTask = null;
			}
		} catch (Exception ignored) {
		}
		try {
			if (cacheSaveTask != null) {
				cacheSaveTask.cancel();
				cacheSaveTask = null;
			}
		} catch (Exception ignored) {
		}
	}

	/**
	 * Schedules platform periodic tasks.
	 */
	private void schedulePlatformTasks() {
		voteCheckTask = getProxy().getScheduler().schedule(this, new Runnable() {
			@Override
			public void run() {
				getVotingPluginProxy().retryPendingOnlineBroadcasts();
				for (String server : getVotingPluginProxy().getVoteCacheHandler().getCachedVotesServers()) {
					getVotingPluginProxy().checkCachedVotes(server);
				}
				for (ProxiedPlayer player : getProxy().getPlayers()) {
					getVotingPluginProxy().checkOnlineVotes(player.getName(), player.getUniqueId().toString(), null);
				}
			}
		}, 120L, 60L, TimeUnit.SECONDS);

		cacheSaveTask = getProxy().getScheduler().schedule(this, new Runnable() {
			@Override
			public void run() {
				if (nonVotedPlayersCache != null) {
					debug("Checking nonvotedplayerscache...");
					getVotingPluginProxy().getNonVotedPlayersCache().check();
				}
				if (voteCacheFile != null) {
					voteCacheFile.save();
				}
			}
		}, 1L, 60L, TimeUnit.MINUTES);
	}

	/**
	 * Runs a task asynchronously on the Bungee scheduler.
	 *
	 * @param runnable task
	 */
	private void runAsyncNow(Runnable runnable) {
		getProxy().getScheduler().runAsync(this, runnable);
	}

	/**
	 * Parses and handles a plugin message payload.
	 *
	 * @param data payload bytes
	 */
	private void handlePluginMessageBytes(String sourceServer, byte[] data) {
		ByteArrayInputStream instream = new ByteArrayInputStream(data);
		DataInputStream in = new DataInputStream(instream);
		try {
			getVotingPluginProxy().onPluginMessageReceived(in, sourceServer);
		} catch (Exception e) {
			e.printStackTrace();
		}
	}

	private void queuePluginMessage(String sourceServer, byte[] data) {
		byte[] copy = new byte[data.length];
		System.arraycopy(data, 0, copy, 0, data.length);
		queuedPluginMessages.add(new QueuedPluginMessage(sourceServer, copy));
	}

	/**
	 * Replays queued plugin messages after reload completes.
	 */
	private void drainQueuedPluginMessages() {
		while (true) {
			synchronized (reloadLock) {
				if (reloading || !runtimeOperational || votingPluginProxy == null) return;
				QueuedPluginMessage msg = queuedPluginMessages.poll();
				if (msg == null) return;
				try {
					handlePluginMessageBytes(msg.sourceServer(), msg.data());
				} catch (Exception e) {
					e.printStackTrace();
				}
			}
		}
	}

	private record QueuedPluginMessage(String sourceServer, byte[] data) { }
}
