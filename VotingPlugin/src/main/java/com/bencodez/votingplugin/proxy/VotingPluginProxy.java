package com.bencodez.votingplugin.proxy;

import java.io.ByteArrayOutputStream;
import java.io.DataInputStream;
import java.io.DataOutputStream;
import java.io.File;
import java.io.IOException;
import java.net.InetSocketAddress;
import java.net.Socket;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.file.Files;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.Base64;
import java.sql.SQLException;
import java.time.Duration;
import java.time.Instant;
import java.time.LocalDateTime;
import java.time.ZoneId;
import java.time.ZoneOffset;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Queue;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

import javax.net.ssl.SSLParameters;

import org.eclipse.paho.client.mqttv3.MqttException;

import com.bencodez.advancedcore.api.time.TimeType;
import com.bencodez.advancedcore.bungeeapi.globaldata.GlobalDataHandlerProxy;
import com.bencodez.advancedcore.bungeeapi.globaldata.GlobalMySQL;
import com.bencodez.advancedcore.bungeeapi.time.BungeeTimeChecker;
import com.bencodez.simpleapi.encryption.EncryptionHandler;
import com.bencodez.simpleapi.json.JsonParser;
import com.bencodez.simpleapi.servercomm.codec.JsonEnvelope;
import com.bencodez.simpleapi.servercomm.codec.JsonEnvelopeCodec;
import com.bencodez.simpleapi.servercomm.global.GlobalMessageListener;
import com.bencodez.simpleapi.servercomm.global.GlobalMessageProxyHandler;
import com.bencodez.simpleapi.servercomm.http.HttpEnrollmentAuthority;
import com.bencodez.simpleapi.servercomm.http.HttpEnvelopeWireCodec;
import com.bencodez.simpleapi.servercomm.http.HttpProxyTransportServer;
import com.bencodez.simpleapi.servercomm.http.HttpTlsIdentity;
import com.bencodez.simpleapi.servercomm.mqtt.MqttHandler;
import com.bencodez.simpleapi.servercomm.mqtt.MqttServerComm;
import com.bencodez.simpleapi.servercomm.mysql.MySqlMessenger;
import com.bencodez.simpleapi.servercomm.redis.RedisHandler;
import com.bencodez.simpleapi.servercomm.redis.RedisListener;
import com.bencodez.simpleapi.servercomm.sockets.ClientHandler;
import com.bencodez.simpleapi.servercomm.sockets.SocketHandler;
import com.bencodez.simpleapi.servercomm.sockets.SocketReceiver;
import com.bencodez.simpleapi.sql.Column;
import com.bencodez.simpleapi.sql.DataType;
import com.bencodez.simpleapi.sql.data.DataValue;
import com.bencodez.simpleapi.sql.data.DataValueBoolean;
import com.bencodez.simpleapi.sql.data.DataValueInt;
import com.bencodez.simpleapi.sql.data.DataValueString;
import com.bencodez.simpleapi.sql.mysql.config.MysqlConfig;
import com.bencodez.votingplugin.control.ControlEnrollmentAuthenticator;
import com.bencodez.votingplugin.proxy.broadcast.ProxyBroadcastDecider;
import com.bencodez.votingplugin.proxy.cache.IVoteCache;
import com.bencodez.votingplugin.proxy.cache.PendingVotePartyProxyEffects;
import com.bencodez.votingplugin.proxy.cache.PendingPluginMessageVotePartyRewards;
import com.bencodez.votingplugin.proxy.cache.VoteCacheHandler;
import com.bencodez.votingplugin.proxy.cache.nonvoted.INonVotedPlayersStorage;
import com.bencodez.votingplugin.proxy.cache.nonvoted.NonVotedPlayersCache;
import com.bencodez.votingplugin.proxy.control.ControlConnector;
import com.bencodez.votingplugin.proxy.control.HostedControlManager;
import com.bencodez.votingplugin.proxy.multiproxy.MultiProxyHandler;
import com.bencodez.votingplugin.proxy.multiproxy.MultiProxyMethod;
import com.bencodez.votingplugin.proxy.multiproxy.MultiProxyServerSocketConfiguration;
import com.bencodez.votingplugin.proxy.multiproxy.MultiProxyServerSocketConfigurationBungee;
import com.bencodez.votingplugin.proxy.presence.BackendPlayerPresenceTracker;
import com.bencodez.votingplugin.proxy.presence.PlayerPresence;
import com.bencodez.votingplugin.proxy.redis.VotingPluginRedisChannels;
import com.bencodez.votingplugin.proxy.security.SharedTransportEnvelopeAuthenticator;
import com.bencodez.votingplugin.proxy.security.ProxyOriginEnvelopeSignature;
import com.bencodez.votingplugin.proxy.security.SharedTransportEnvelopeAuthenticator.Domain;
import com.bencodez.votingplugin.proxy.security.SharedTransportEnvelopeAuthenticator.Mode;
import com.bencodez.votingplugin.proxy.security.TransportEnvelopeEncryption;
import com.bencodez.votingplugin.proxy.security.TransportEnvelopeHttpCodec;
import com.bencodez.votingplugin.timequeue.VoteTimeQueue;
import com.bencodez.votingplugin.topvoter.TopVoter;
import com.bencodez.votingplugin.util.DurableFiles;
import com.bencodez.votingplugin.util.MinecraftUsernameValidator;
import com.bencodez.votingplugin.util.ServiceSiteValidator;
import com.bencodez.votingplugin.votelog.VoteLogMysqlTable;
import com.bencodez.votingplugin.votelog.VoteLogMysqlTable.VoteLogStatus;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;

import redis.clients.jedis.DefaultJedisClientConfig;
import redis.clients.jedis.HostAndPort;
import redis.clients.jedis.Jedis;
import redis.clients.jedis.JedisPool;

import lombok.Getter;
import lombok.Setter;

public abstract class VotingPluginProxy {
	public static final class VoteRetryException extends IllegalStateException {
		private static final long serialVersionUID = 1L;

		private VoteRetryException() {
			super("Vote processing could not be made durable; retry is required");
		}
	}
	private static final long PRESENCE_HANDOFF_TIMEOUT_MILLIS = TimeUnit.MINUTES.toMillis(2);
	private static final long PRESENCE_STARTUP_RESYNC_DELAY_SECONDS = 5L;
	private static final int MAX_LIVE_VOTE_RETRIES = 1024;
	private static final int MAX_MULTI_PROXY_VOTE_ATTEMPTS = 12;
	private static final int MAX_MULTI_PROXY_VOTE_RETRIES = 1024;
	private static final int MAX_COMPLETED_MULTI_PROXY_VOTES = 4096;
	private static final String FORWARDED_QUEUE_TOTALS_PREFIX = "\u0000VP-FWD:";
	private static final int FINAL_SHUTDOWN_PERSISTENCE_ATTEMPTS = 3;
	private static final String REWARD_JOURNAL_TARGET_PREFIX = "__vp_reward_target__:";
	private TotalsRevisionSequence totalsRevisions;
	private final Map<UUID, LiveVoteRetryState> liveVoteRetries = new LinkedHashMap<>();
	/** Failed votes from the vote command. `started` means that this vote already had effects or a queue row. */
	private record UnfinishedManualVote(String requestIdentity, boolean started) { }
	private final Map<UUID, UnfinishedManualVote> unfinishedManualVotes = new LinkedHashMap<>();
	private final Map<UUID, MultiProxyVoteRetry> multiProxyVoteRetries = new LinkedHashMap<>();
	private final LinkedHashMap<UUID, Boolean> completedMultiProxyVotes = new LinkedHashMap<>();
	private final Set<String> reliableVoteDeliveryServers = ConcurrentHashMap.newKeySet();
	private final Set<String> reliableVoteDelayRejectionServers = ConcurrentHashMap.newKeySet();
	private final Set<String> legacyVoteDeliveryServers = ConcurrentHashMap.newKeySet();
	private final Set<String> rejectedLegacyVoteDeliveries = ConcurrentHashMap.newKeySet();
	private final Map<String, Long> voteDeliveryCapabilityProbes = new ConcurrentHashMap<>();
	private ReliableVoteDeliveryOutbox reliableVoteDeliveryOutbox;
	private final Map<String, long[]> outboxRejectionReports = new ConcurrentHashMap<>();
	private boolean pluginMessageStopped;
	private boolean pluginMessageBackpressureReported;
	private long pluginMessageBackpressureReportTime;
	private final PluginMessageDispatcher pluginMessageDispatcher = new PluginMessageDispatcher(
			this::pluginMessageNanoTime, this::getScheduler, this::retryPluginMessageOwners);
	// Set only after all replacement gates have succeeded. Vote entry points are
	// synchronized, so no new side-effecting vote can race the handoff window.
	private boolean runtimeReplacementPrepared;

	private static final String ACCEPTED_REWARD_PREFIX = VotingPluginWire.ACCEPTED_REWARD_TARGET_PREFIX;
    private static final String ACCEPTED_UPDATE_PREFIX = VotingPluginWire.REWARD_QUEUE_METADATA_PREFIX + "update:";

	private static final class LiveVoteRetryState {
		private String requestIdentity;
		private VoteTotalsSnapshot totals;
		private boolean votePartyApplied;
		private boolean totalsApplied;
		private boolean localProxyOrigin;
		private final Set<String> broadcastForwardedServers = new LinkedHashSet<>();
		private final Set<String> deliveredRewardServers = new LinkedHashSet<>();
		private final Map<String, OfflineBungeeVote> rewardStates = new LinkedHashMap<>();
		private Set<String> rewardServers;
		private boolean sendVotesToAllServers;
        private boolean pluginMessageRouting;
		private boolean rewardJournalsDurable;
		private JsonEnvelope voteUpdateEnvelope;
		private Set<String> voteUpdateTargets;
		private final Set<String> retainedVoteUpdateTargets = new LinkedHashSet<>();
		private boolean voteUpdatesAdmitted;
		private boolean multiProxyForwardingHandled;
		private OfflineBungeeVote standaloneBroadcastState;
		private OfflineBungeeVote rewardJournalOwner;
		private OfflineBungeeVote pendingOnlineRewardState;
		private VoteTimeQueue queuedVote;
		private String player;
		private String service;
		private String uuid;
		private long time;
		private long canonicalOccurrenceTime;
		private boolean realVote;
		private boolean playerOnline;
		private boolean delayValidated;
		private boolean delayValidationKnown;
		private VoteTimeQueue delayRejection;

	}

	private final class MultiProxyVoteRetry implements Runnable {
		private enum Phase {
			EXECUTE,
			PERSIST_DEFERRED_RECEIPT,
			PERSIST_COMPLETION
		}

		private final String player;
		private final String service;
		private final boolean realVote;
		private final boolean timeQueue;
		private final long queueTime;
		private final long canonicalOccurrenceTime;
		private final VoteTotalsSnapshot totals;
		private final String uuid;
		private final UUID voteId;
		private final String origin;
		private final boolean delayValidated;
		private final boolean delayValidationKnown;
		private int attempts;
		private boolean scheduled;
		private Phase phase = Phase.EXECUTE;
		private boolean legacyWithoutSender;

		private MultiProxyVoteRetry(String player, String service, boolean realVote, boolean timeQueue, long queueTime,
				VoteTotalsSnapshot totals, String uuid, UUID voteId, String origin, boolean delayValidated,
				boolean delayValidationKnown, long canonicalOccurrenceTime) {
			this.canonicalOccurrenceTime = canonicalOccurrenceTime;
			this.player = player;
			this.service = service;
			this.realVote = realVote;
			this.timeQueue = timeQueue;
			this.queueTime = queueTime;
			this.totals = totals;
			this.uuid = uuid;
			this.voteId = voteId;
			this.origin = origin == null ? "" : origin;
			this.delayValidated = delayValidated;
			this.delayValidationKnown = delayValidationKnown;
		}

		@Override
		public void run() {
			attemptMultiProxyVote(this);
		}
	}
	private static final long PRESENCE_MAINTENANCE_INTERVAL_SECONDS = 30L;
	private static final long VOTE_DELIVERY_CAPABILITY_PROBE_SECONDS = 60L;
	private static final long PRESENCE_BACKEND_TIMEOUT_MILLIS = TimeUnit.SECONDS.toMillis(90);
	private static final long CONTROL_ENROLLMENT_MIN_INTERVAL_NANOS = TimeUnit.SECONDS.toNanos(10);
	private static final long CONTROL_ENROLLMENT_CHALLENGE_TTL_NANOS = TimeUnit.MINUTES.toNanos(1);
	private static final int MAX_PENDING_VOTE_PARTY_REWARDS = 1024;
	private static final long HTTP_TRANSPORT_RECONCILIATION_DELAY_MILLIS = 100L;
	// Acks run before SimpleAPI removes an entry. Keep one bounded, single-flight
	// poll armed while a replacement is deferred so state cleared after an ack (or
	// from the durable cache) cannot strand the old HTTP runtime indefinitely.
	private static final long HTTP_TRANSPORT_RECONCILIATION_POLL_MILLIS = 1_000L;
	private static final String HTTP_RETAINED_LISTENER_MAGIC = "VotingPlugin HTTP retained listener v1";
	private static final Map<Path, PreparedHttpTransport> PREPARED_HTTP_TRANSPORTS = new ConcurrentHashMap<>();

	@Getter
	@Setter
	private int votePartyVotes = 0;

	@Getter
	@Setter
	private int currentVotePartyVotesRequired = 0;

	@Getter
	@Setter
	private ProxyMysqlUserTable proxyMySQL;

	private EncryptionHandler encryptionHandler;

	private HashMap<String, ClientHandler> clientHandles;
	private volatile Map<String, SharedTransportEnvelopeAuthenticator> socketAuthenticators = Map.of();
	private Map<String, ProxyOriginEnvelopeSignature> proxyOriginSigners = Map.of();
	private String installedProxyName;
	// A shared-key ingress cannot later lend its admitted work proxy-only authority.
	// Retain this history across soft reloads, including disabling the listener.
	private boolean sharedMultiProxyIngressSeen;

	private SocketHandler socketHandler;
	private HttpProxyTransportServer httpTransportServer;
	private HttpEnrollmentAuthority httpEnrollmentAuthority;
	private String liveHttpHost;
	private String liveHttpPublicEndpoint;
	private int liveHttpPort;
	private HttpListenerSettings retainedHttpStartupSettings;

	private static final class HttpListenerSettings {
		private final String host;
		private final int port;
		private final String publicEndpoint;

		private HttpListenerSettings(String host, int port, String publicEndpoint) {
			this.host = host;
			this.port = port;
			this.publicEndpoint = publicEndpoint;
		}
	}

	private static final class PreparedHttpTransport {
		private final HttpProxyTransportServer server;
		private final HttpEnrollmentAuthority authority;
		private final AtomicReference<VotingPluginProxy> owner;
		private final String host;
		private final int port;
		private final String publicEndpoint;

		private PreparedHttpTransport(HttpProxyTransportServer server, HttpEnrollmentAuthority authority,
				AtomicReference<VotingPluginProxy> owner, String host, int port, String publicEndpoint) {
			this.server = server;
			this.authority = authority;
			this.owner = owner;
			this.host = host;
			this.port = port;
			this.publicEndpoint = publicEndpoint;
		}

		private boolean matches(VotingPluginProxyConfig config) {
			return java.util.Objects.equals(host, config.getHttpHost()) && port == config.getHttpPort()
					&& java.util.Objects.equals(publicEndpoint, config.getHttpPublicEndpoint());
		}

		private void close() {
			owner.set(null);
			server.close();
		}
	}

	@Getter
	@Setter
	private boolean votifierEnabled = true;

	@Getter
	private ConcurrentHashMap<UUID, String> uuidPlayerNameCache = new ConcurrentHashMap<>();
	/** Known players whose reported new name is not in the shared database yet. */
	private final ConcurrentHashMap<UUID, String> unconfirmedNames = new ConcurrentHashMap<>();
	/** Names a player dropped, seen by a join on this proxy. The database can still hold one of them. */
	private final ConcurrentHashMap<UUID, Set<String>> replacedNames = new ConcurrentHashMap<>();

	@Getter
	@Setter
	private GlobalDataHandlerProxy globalDataHandler;

	@Getter
	private RedisHandler redisHandler;
	private JedisPool redisPublisherPool;
	private volatile SharedTransportEnvelopeAuthenticator sharedTransportAuthenticator;
	private volatile TransportEnvelopeEncryption communicationEncryption;
	private final Object transportSecurityLock = new Object();
	private final AtomicBoolean communicationEncryptionFailureLogged = new AtomicBoolean();
	private final AtomicBoolean sharedTransportAuthenticationFailureLogged = new AtomicBoolean();
	private final AtomicBoolean sharedTransportCompatibilityWarningLogged = new AtomicBoolean();
	private volatile long redisPublisherRetryAfter;
	private boolean timeVoteRetryScheduled;
	private boolean delayRejectionRetryScheduled;
	private boolean timeVoteDeliveryRetryScheduled;
	private boolean cachedVoteDeliveryRetryScheduled;
	private boolean votePartyDeliveryRetryScheduled;
    private final Map<UUID, Boolean> pluginPartyOutcomes = new LinkedHashMap<>();
    private final Set<UUID> reportedPluginPartyFences = new HashSet<>();
	private boolean deferredHttpTransportReconciliation;
	/**
	 * Remembers that retained HTTP state could not be started in this runtime.
	 * This prevents an undeletable retained-listener file from immediately
	 * re-selecting HTTP on the next reload.
	 */
	private boolean retainedHttpUnstartable;
	private boolean httpTransportReconciliationScheduled;
	private boolean httpTransportReconciliationRunning;
	private long httpTransportReconciliationGeneration;
	private long votePartyProxyCommandAttemptSequence;
	private long votePartyProxyCommandInFlight;
	private volatile CompletableFuture<Void> votePartyProxyCommandExecution;
	private boolean votePartyProxyCommandCompletedUnpersisted;

	private boolean enabled;

	@Getter
	@Setter
	private MultiProxyHandler multiProxyHandler;

	@Getter
	private BungeeTimeChecker bungeeTimeChecker;

	@Getter
	@Setter
	private BungeeMethod method;

	@Getter
	private MqttHandler mqttHandler;

	@Getter
	private GlobalMessageProxyHandler globalMessageProxyHandler;

	@Getter
	@Setter
	private MySqlMessenger proxyMysqlMessenger;

	@Getter
	private VoteCacheHandler voteCacheHandler;

	@Getter
	private NonVotedPlayersCache nonVotedPlayersCache;

	@Getter
	private final BackendPlayerPresenceTracker backendPlayerPresenceTracker = new BackendPlayerPresenceTracker();
	private final Map<UUID, PendingPresenceHandoff> pendingPresenceHandoffs = new HashMap<>();
	private final Set<String> pendingBackendRecoverySnapshots = ConcurrentHashMap.newKeySet();
	private final Map<String, Long> controlEnrollmentNextAllowed = new ConcurrentHashMap<>();
	private final Map<String, ControlEnrollmentChallenge> controlEnrollmentChallenges = new ConcurrentHashMap<>();
	private volatile ControlEnrollmentAuthenticator controlEnrollmentAuthenticator;
	private final Map<UUID, PendingCommunicationTest> pendingCommunicationTests = new ConcurrentHashMap<>();
	private volatile ControlConnector controlConnector;
	private volatile HostedControlManager hostedControlManager;
	private final Object controlLifecycleLock = new Object();
	private final AtomicLong controlServicesGeneration = new AtomicLong();
	private final ExecutorService controlLifecycleExecutor = Executors.newSingleThreadExecutor(task -> {
		Thread thread = new Thread(task, "votingplugin-control-lifecycle");
		thread.setDaemon(true);
		return thread;
	});

	public VotingPluginProxy() {
		enabled = true;

		bungeeTimeChecker = new BungeeTimeChecker(getConfig().getTimeZone(), getConfig().getTimeHourOffSet(),
				getConfig().getTimeWeekOffSet()) {

			@Override
			public void debug(String text) {
				debug2(text);
			}

			@Override
			public long getLastUpdated() {
				return getVoteCacheLastUpdated();
			}

			@Override
			public int getPrevDay() {
				return getVoteCachePrevDay();
			}

			@Override
			public String getPrevMonth() {
				return getVoteCachePrevMonth();
			}

			@Override
			public int getPrevWeek() {
				return getVoteCachePrevWeek();
			}

			@Override
			public void info(String text) {
				log(text);
			}

			@Override
			public boolean isEnabled() {
				return enabled;
			}

			@Override
			public boolean isIgnoreTime() {
				return isVoteCacheIgnoreTime();
			}

			@Override
			public void setIgnoreTime(boolean ignore) {
				setVoteCacheVoteCacheIgnoreTime(ignore);
			}

			@Override
			public void setLastUpdated() {
				setVoteCacheLastUpdated();
			}

			@Override
			public void setPrevDay(int day) {
				setVoteCachePrevDay(day);
			}

			@Override
			public void setPrevMonth(String text) {
				setVoteCachePrevMonth(text);
			}

			@Override
			public void setPrevWeek(int week) {
				setVoteCachePrevWeek(week);
			}

			@Override
			public void timeChanged(TimeType type, boolean fake, boolean pre, boolean post) {
				if (getConfig().getVoteCacheTime() > 0) {
                    synchronized (VotingPluginProxy.this) {
                        getVoteCacheHandler().checkVoteCacheTime(getConfig().getVoteCacheTime());
                    }
				}
				if (!fake && !isAutomaticTimeChangeEnabled(type)) {
					log("Automatic " + type + " time changes are disabled; advancing the local marker without processing");
					return;
				}
				if (!getConfig().getGlobalDataEnabled()) {
					warn("Global data not enabled, ignoring time change event");
					return;
				}
				int delay = 1;
				for (String s : getAllAvailableServers()) {
					if (getGlobalDataHandler().getGlobalMysql().containsKey(s)) {
						String lastOnlineStr = getGlobalDataHandler().getString(s, "LastOnline");
						long lastOnline = 0;
						try {
							lastOnline = Long.valueOf(lastOnlineStr);
						} catch (NumberFormatException e) {
							// ignore
						}

						if (LocalDateTime.now().atZone(ZoneOffset.UTC).toInstant().toEpochMilli() - lastOnline < 1000
								* 60 * 60 * 12) {
							HashMap<String, DataValue> dataToSet = new HashMap<>();
							dataToSet.put("LastUpdated", new DataValueString(
									"" + LocalDateTime.now().atZone(ZoneOffset.UTC).toInstant().toEpochMilli()));
							dataToSet.put("FinishedProcessing", new DataValueBoolean(false));
							dataToSet.put(type.toString(), new DataValueBoolean(true));
							getGlobalDataHandler().setData(s, dataToSet);

							globalMessageProxyHandler.sendMessage(s, delay, VotingPluginWire.bungeeTimeChange());
							delay++;
						} else {
							warn("Server " + s + " hasn't been online recently");
						}
					} else {
						warn("Server " + s + " global data handler disabled?");
					}
				}
				globalDataHandler.onTimeChange(type);
			}

			@Override
			public void warning(String text) {
				warn(text);
			}
		};
	}

	public boolean isAutomaticTimeChangeEnabled(TimeType type) {
		if (type == null) return true;
		return switch (type) {
		case DAY -> getConfig().getAutomaticTimeChangeDay();
		case WEEK -> getConfig().getAutomaticTimeChangeWeek();
		case MONTH -> getConfig().getAutomaticTimeChangeMonth();
		default -> true;
		};
	}

	public void onTimeChangedFailed(String srv, TimeType type) {
		getGlobalDataHandler().setBoolean(srv, type.toString(), false);
		getGlobalDataHandler().setBoolean(srv, "FinishedProcessing", true);
		getGlobalDataHandler().setBoolean(srv, "Processing", false);
	}

	public void onTimeChangedFinished(TimeType type) {
		if (type.equals(TimeType.MONTH)) {
			getProxyMySQL().copyColumnData(TopVoter.Monthly.getColumnName(), "LastMonthTotal");
		}
		getProxyMySQL().wipeColumnData(TopVoter.of(type).getColumnName(), DataType.INTEGER);

		if (!getConfig().getGlobalDataEnabled()) {
			return;
		}
		for (String s : getAllAvailableServers()) {
			HashMap<String, DataValue> forceUpdate = new HashMap<>();
			forceUpdate.put("ForceUpdate", new DataValueBoolean(true));
			forceUpdate.put("ForceUpdateId", new DataValueString(UUID.randomUUID().toString()));
			getGlobalDataHandler().setData(s, forceUpdate);
			getGlobalMessageProxyHandler().sendMessage(s, 1, VotingPluginWire.bungeeTimeChange());
		}
		processQueue();
	}

	/**
	 * Load MySQL + global data handler.
	 */
	public void loadMysql(MysqlConfig mysqlConfig, MysqlConfig globalDataMysqlConfig) {
		if (mysqlConfig.getHostName().isEmpty() || mysqlConfig.getDatabase().isEmpty()) {
			logSevere("MySQL is not configured correctly. " + "Missing host/database. host=" + mysqlConfig.getHostName()
					+ " db=" + mysqlConfig.getDatabase());
			setProxyMySQL(null);
			return;
		}

		setProxyMySQL(new ProxyMysqlUserTable("VotingPlugin_Users", mysqlConfig, getConfig().getDebug()) {

			@Override
			public void debug(SQLException e) {
				if (getConfig().getDebug()) {
					e.printStackTrace();
				}
			}

			@Override
			public void logSevere(String string) {
				VotingPluginProxy.this.logSevere(string);
			}

			@Override
			public void logInfo(String string) {
				VotingPluginProxy.this.logInfo(string);
			}

			@Override
			public void debug(Throwable t) {
				if (getConfig().getDebug()) {
					t.printStackTrace();
				}
			}

			@Override
			public void debug(String str) {
				debug2(str);
			}
		});

		ArrayList<String> servers = new ArrayList<String>(getAllAvailableServers());

		if (getConfig().getGlobalDataEnabled()) {
			if (getConfig().getGlobalDataUseMainMySQL()) {
				setGlobalDataHandler(new GlobalDataHandlerProxy(
						new GlobalMySQL("VotingPlugin_GlobalData", getProxyMySQL().getMysql()) {

							@Override
							public void debugEx(Exception e) {
								if (getConfig().getDebug()) {
									e.printStackTrace();
								}
							}

							@Override
							public void debugLog(String text) {
								debug(text);
							}

							@Override
							public void info(String text) {
								logInfo(text);
							}

							@Override
							public void logSevere(String text) {
								VotingPluginProxy.this.logSevere(text);
							}

							@Override
							public void warning(String text) {
								warn(text);
							}
						}, servers) {

					@Override
					public void onTimeChangedFailed(String srv, TimeType type) {
						VotingPluginProxy.this.onTimeChangedFailed(srv, type);
					}

					@Override
					public void onTimeChangedFinished(TimeType type) {
						VotingPluginProxy.this.onTimeChangedFinished(type);
					}
				});
			} else {
				setGlobalDataHandler(
						new GlobalDataHandlerProxy(new GlobalMySQL("VotingPlugin_GlobalData", globalDataMysqlConfig) {

							@Override
							public void debugEx(Exception e) {
								if (getConfig().getDebug()) {
									e.printStackTrace();
								}
							}

							@Override
							public void debugLog(String text) {
								debug(text);
							}

							@Override
							public void info(String text) {
								logInfo(text);
							}

							@Override
							public void logSevere(String text) {
								VotingPluginProxy.this.logSevere(text);
							}

							@Override
							public void warning(String text) {
								warn(text);
							}
						}, servers) {

							@Override
							public void onTimeChangedFailed(String srv, TimeType type) {
								VotingPluginProxy.this.onTimeChangedFailed(srv, type);
							}

							@Override
							public void onTimeChangedFinished(TimeType type) {
								VotingPluginProxy.this.onTimeChangedFinished(type);
							}
						});
			}

			// update global schema columns (unchanged from original)
			getGlobalDataHandler().getGlobalMysql().alterColumnType("IgnoreTime", "VARCHAR(5)");
			getGlobalDataHandler().getGlobalMysql().alterColumnType("MONTH", "VARCHAR(5)");
			getGlobalDataHandler().getGlobalMysql().alterColumnType("WEEK", "VARCHAR(5)");
			getGlobalDataHandler().getGlobalMysql().alterColumnType("DAY", "VARCHAR(5)");
			getGlobalDataHandler().getGlobalMysql().alterColumnType("FinishedProcessing", "VARCHAR(5)");
			getGlobalDataHandler().getGlobalMysql().alterColumnType("Processing", "VARCHAR(5)");
			getGlobalDataHandler().getGlobalMysql().alterColumnType("ForceUpdate", "VARCHAR(5)");
			getGlobalDataHandler().getGlobalMysql().alterColumnType("ForceUpdateId", "VARCHAR(36)");
			getGlobalDataHandler().getGlobalMysql().alterColumnType("LastUpdated", "MEDIUMTEXT");
		}

		// column types (unchanged from original)
		getProxyMySQL().alterColumnType("TopVoterIgnore", "VARCHAR(5)");
		getProxyMySQL().alterColumnType("CheckWorld", "VARCHAR(5)");
		getProxyMySQL().alterColumnType("Reminded", "VARCHAR(5)");
		getProxyMySQL().alterColumnType("DisableBroadcast", "VARCHAR(5)");
		getProxyMySQL().alterColumnType("LastOnline", "VARCHAR(20)");
		getProxyMySQL().alterColumnType("PlayerName", "VARCHAR(30)");
		getProxyMySQL().alterColumnType("DailyTotal", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("WeeklyTotal", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("DayVoteStreak", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("BestDayVoteStreak", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("WeekVoteStreak", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("BestWeekVoteStreak", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("VotePartyVotes", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("MonthVoteStreak", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("Points", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("HighestDailyTotal", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("AllTimeTotal", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("HighestMonthlyTotal", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("MonthTotal", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("HighestWeeklyTotal", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("LastMonthTotal", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("LastWeeklyTotal", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("LastDailyTotal", "INT DEFAULT '0'");
		getProxyMySQL().alterColumnType("OfflineRewards", "MEDIUMTEXT");
		getProxyMySQL().alterColumnType("DayVoteStreakLastUpdate", "MEDIUMTEXT");

		if (getConfig().getStoreMonthTotalsWithDate()) {
			getProxyMySQL().alterColumnType(getMonthTotalsWithDatePath(LocalDateTime.now()), "INT DEFAULT '0'");
			getProxyMySQL().alterColumnType(getMonthTotalsWithDatePath(LocalDateTime.now().plusMonths(1)),
					"INT DEFAULT '0'");
			getProxyMySQL().alterColumnType(getMonthTotalsWithDatePath(LocalDateTime.now().plusMonths(2)),
					"INT DEFAULT '0'");
		}
	}

	public synchronized void addCurrentVotePartyVotes(int amount) {
		votePartyVotes += amount;
		setVoteCacheVotePartyCurrentVotes(votePartyVotes);
		debug("Current vote party total: " + votePartyVotes);
	}

	public void addNonVotedPlayer(String uuid, String playerName) {
		nonVotedPlayersCache.addPlayer(uuid, playerName);
	}

	public synchronized void addVoteParty() {
		if (getConfig().getVotePartyEnabled()) {
			addCurrentVotePartyVotes(1);
			checkVoteParty();
		}
	}

	public abstract void broadcast(String message);

	private Set<String> sendProxyBroadcast(Set<String> targets, String uuid, String player, String service, long time,
			String text, boolean wasOnline) {
		return sendProxyBroadcast(targets, uuid, player, service, time, text, wasOnline,
				(OfflineBungeeVote) null);
	}

	private Set<String> sendProxyBroadcast(Set<String> targets, String uuid, String player, String service, long time,
			String text, boolean wasOnline, OfflineBungeeVote cachedVote) {
		Set<String> forwarded = new LinkedHashSet<>();
		for (String targetServer : targets) {
			JsonEnvelope envelope = VotingPluginWire.voteBroadcast(uuid, player, service, time, text, wasOnline);
			boolean accepted = method == BungeeMethod.HTTP
					? sendHttpBroadcastEnvelopeWithRecovery(targetServer, envelope, cachedVote)
					: sendProxyBroadcastEnvelopeNow(targetServer, envelope);
			if (accepted) {
				forwarded.add(targetServer);
			}
		}
		return forwarded;
	}

	private Set<String> sendProxyBroadcast(Set<String> targets, String uuid, String player, String service, long time,
			String text, boolean wasOnline, VoteTimeQueue cachedVote) {
		Set<String> forwarded = new LinkedHashSet<>();
		for (String targetServer : targets) {
			// A timed vote can survive a proxy restart. Persist its HTTP delivery ID before
			// publication so a crash after the transport accepts it replays with the same
			// ID rather than creating a second backend broadcast.
			if (method == BungeeMethod.HTTP && !prepareTimedHttpBroadcastDelivery(targetServer, cachedVote)) {
				continue;
			}
			JsonEnvelope envelope = VotingPluginWire.voteBroadcast(uuid, player, service, time, text, wasOnline);
			boolean accepted = method == BungeeMethod.HTTP
					? sendHttpBroadcastEnvelopeWithRecovery(targetServer, envelope, cachedVote)
					: sendProxyBroadcastEnvelopeNow(targetServer, envelope);
			if (accepted) {
				forwarded.add(targetServer);
				if (method == BungeeMethod.HTTP) {
					cachedVote.getBroadcastForwardedServers().add(targetServer);
					// Persist completion before preparing another target. Otherwise persisting
					// that target's ID could leave this accepted target looking pending after a
					// crash, and it would be replayed under a newly generated ID.
					if (!persistTimeVoteDelivery(cachedVote)) break;
				} else if (cachedVote.getHttpBroadcastDeliveryId(targetServer) != null) {
					cachedVote.setHttpBroadcastDeliveryId(targetServer, null);
					cachedVote.setDeliveryStateDirty(true);
				}
			}
		}
		return forwarded;
	}

	private boolean prepareTimedHttpBroadcastDelivery(String server, VoteTimeQueue vote) {
		if (vote.getHttpBroadcastDeliveryId(server) != null) return true;
		vote.setHttpBroadcastDeliveryId(server, UUID.randomUUID().toString());
		vote.setDeliveryStateDirty(true);
		return persistTimeVoteDelivery(vote);
	}

	protected boolean sendHttpBroadcastEnvelopeWithRecovery(String server, JsonEnvelope envelope,
			OfflineBungeeVote cachedVote) {
		String persistedId = cachedVote == null ? null : cachedVote.getHttpBroadcastDeliveryId(server);
		String stableId = persistedId != null ? persistedId
				: stableCachedHttpDeliveryId("broadcast", server, envelope, cachedVote);
		try {
			boolean accepted = stableId == null ? sendProxyBroadcastEnvelopeNow(server, envelope)
					: sendHttpEnvelope(server, stableId, envelope);
			if (accepted && persistedId != null) {
				cachedVote.setHttpBroadcastDeliveryId(server, null);
				cachedVote.setDeliveryStateDirty(true);
			}
			return accepted;
		} catch (HttpProxyTransportServer.DeliveryRetryException failure) {
			if (cachedVote != null) {
				cachedVote.setHttpBroadcastDeliveryId(server, failure.deliveryId());
				cachedVote.setDeliveryStateDirty(true);
				// Let the caller persist the recovered ID before retrying. Retrying here
				// would create a crash window after acceptance but before durable cache state.
				return false;
			}
			try {
				boolean accepted = sendHttpEnvelope(server, failure.deliveryId(), envelope);
				return accepted;
			} catch (RuntimeException retryFailure) {
				debug("Unable to recover HTTP standalone delivery " + failure.deliveryId() + ": "
						+ retryFailure.getMessage());
				return false;
			}
		} catch (RuntimeException failure) {
			debug("Unable to send HTTP standalone delivery: " + failure.getMessage());
			return false;
		}
	}

	private boolean sendHttpBroadcastEnvelopeWithRecovery(String server, JsonEnvelope envelope,
			VoteTimeQueue cachedVote) {
		String stableId = cachedVote.getHttpBroadcastDeliveryId(server);
		if (stableId == null) {
			debug("Skipping HTTP timed broadcast without a persisted delivery ID for " + server);
			return false;
		}
		try {
			boolean accepted = sendHttpEnvelope(server, stableId, envelope);
			if (accepted) {
				cachedVote.setHttpBroadcastDeliveryId(server, null);
				cachedVote.setDeliveryStateDirty(true);
			}
			return accepted;
		} catch (RuntimeException failure) {
			debug("Unable to send HTTP timed broadcast delivery: " + failure.getMessage());
			return false;
		}
	}

	/**
	 * Sends a standalone proxy broadcast through the selected transport and reports
	 * whether that transport accepted the message.
	 *
	 * @param server target backend server
	 * @param envelope standalone broadcast envelope
	 * @return true only when the transport accepted the message
	 */
	protected boolean sendProxyBroadcastEnvelopeNow(String server, JsonEnvelope envelope) {
		switch (method) {
		case MQTT:
			return sendMqttEnvelopeServer(server, envelope);
		case MYSQL:
			return sendMysqlEnvelopeServer(server, envelope);
		case PLUGINMESSAGING:
			return sendPluginMessageServerNow(server, envelope);
		case REDIS:
			return sendRedisEnvelopeServer(server, envelope, true);
		case SOCKETS:
			// Standalone broadcasts use the same initialized client as normal
			// envelopes. This preserves the socket connection and its delivery
			// acknowledgement instead of creating a second short-lived socket.
			return sendSocketEnvelope(server, envelope);
		case HTTP:
			return sendHttpEnvelope(server, envelope);
		default:
			return false;
		}
	}

	/**
	 * Logs a rejected outbox admission at most once per server every five minutes. Rejected
	 * votes stay cached and are retried on every cache pass, so logging each attempt floods the
	 * console while a backend stays unreachable.
	 */
	private void reportOutboxRejection(String server) {
		long now = System.currentTimeMillis();
		String backend = server == null ? "<unknown>" : server.trim().toLowerCase(Locale.ROOT);
		long[] state = outboxRejectionReports.computeIfAbsent(backend, key -> new long[] { 0L, 0L });
		long suppressed;
		synchronized (state) {
			if (state[0] != 0L && now - state[0] < TimeUnit.MINUTES.toMillis(5)) {
				state[1]++;
				return;
			}
			suppressed = state[1];
			state[0] = now;
			state[1] = 0L;
		}
		logSevere("Unable to durably queue vote delivery for " + server + "; the vote stays cached for retry"
				+ (suppressed > 0 ? " (" + suppressed + " similar rejections in the last 5 minutes)" : ""));
	}

	/**
	 * Sends a reward-bearing vote envelope and reports whether the selected
	 * transport accepted it. Known legacy backends retain their existing
	 * asynchronous semantics. Backends whose capability is not known yet are
	 * journaled until negotiation completes. HTTP exposes its bounded-queue result
	 * so a vote is never discarded when the queue is full.
	 */
	protected synchronized boolean sendVoteEnvelopeAccepted(String server, int delay, JsonEnvelope envelope) {
		return sendVoteEnvelopeAccepted(server, delay, envelope, null);
	}

	protected synchronized boolean sendVoteEnvelopeAccepted(String server, int delay, JsonEnvelope envelope,
			OfflineBungeeVote cachedVote) {
		boolean reliable = supportsReliableVoteDelivery(server, envelope.getSubChannel());
		boolean legacy = isLegacyVoteDelivery(server, envelope.getSubChannel());
		if (reliable || !legacy) {
			ReliableVoteDeliveryOutbox outbox = reliableVoteDeliveryOutbox;
			if (outbox == null || !outbox.offer(server, envelope)) {
				reportOutboxRejection(server);
				return false;
			}
			if (!reliable) {
				debug("Vote delivery remains queued until backend capability negotiation completes for " + server);
				probeUnknownVoteDeliveryCapability(server);
				return true;
			}
			JsonEnvelope requested = VotingPluginWire.requestVoteDeliveryAcknowledgement(envelope);
			try {
				UUID voteId = UUID.fromString(envelope.getFields().get(VotingPluginWire.K_VOTE_ID));
				if (!sendReliableVoteDelivery(server, delay, "vote", voteId, envelope.getSubChannel(), requested)) {
					debug("Vote delivery remains queued after the immediate send was rejected for " + server);
				}
			} catch (RuntimeException failure) {
				debug("Vote delivery remains queued after the immediate send failed for " + server);
			}
			return true;
		}
		if (method == BungeeMethod.HTTP) {
			return sendHttpEnvelopeWithRecovery(server, envelope, cachedVote);
		}
		if (method == BungeeMethod.PLUGINMESSAGING) return sendPluginMessageServerNow(server, envelope);
		GlobalMessageProxyHandler handler = globalMessageProxyHandler;
		if (handler == null) return false;
		boolean signedTarget;
		synchronized (transportSecurityLock) { signedTarget = proxyOriginSigners.containsKey(server); }
		if (signedTarget) {
			// The legacy router has a void contract. Preserve the actual final
			// publisher's refusal rather than retiring the only cached owner.
			switch (method) {
			case MYSQL: return sendMysqlEnvelopeServer(server, envelope);
			case REDIS: return sendRedisEnvelopeServer(server, envelope);
			case MQTT: return sendMqttEnvelopeServer(server, envelope);
			default: break;
			}
		}
		handler.sendMessage(server, delay, envelope);
		return true;
	}

	private boolean supportsReliableVoteDelivery(String server) {
		return server != null && reliableVoteDeliveryServers.contains(server.trim().toLowerCase(Locale.ROOT));
	}

	private boolean supportsReliableVoteDelivery(String server, String subChannel) {
		// VoteUpdate has no negotiated backend receipt protocol. Preserve its
		// one-way transport semantics even when reward votes support receipts.
		if (VotingPluginWire.SUB_VOTE_UPDATE.equals(subChannel)) return false;
		if (!supportsReliableVoteDelivery(server)) return false;
		return !VotingPluginWire.SUB_VOTE_DELAY_REJECTED.equals(subChannel)
				|| reliableVoteDelayRejectionServers.contains(server.trim().toLowerCase(Locale.ROOT));
	}

	private boolean isLegacyVoteDelivery(String server) {
		return server != null && legacyVoteDeliveryServers.contains(server.trim().toLowerCase(Locale.ROOT));
	}

	private boolean isLegacyVoteDelivery(String server, String subChannel) {
		if (VotingPluginWire.SUB_VOTE_UPDATE.equals(subChannel))
			return method == BungeeMethod.PLUGINMESSAGING;
		return isLegacyVoteDelivery(server)
				|| (VotingPluginWire.SUB_VOTE_DELAY_REJECTED.equals(subChannel)
						&& supportsReliableVoteDelivery(server)
						&& !supportsReliableVoteDelivery(server, subChannel));
	}

	private synchronized void updateReliableVoteDeliveryCapability(String server, JsonEnvelope message) {
		if (server == null || server.isBlank() || !isServerValid(server)) return;
		String key = server.trim().toLowerCase(Locale.ROOT);
		boolean authenticatedSocket = method == BungeeMethod.SOCKETS && socketAuthenticators.containsKey(key);
		boolean supportsReliableDelivery = authenticatedSocket
				? VotingPluginWire.advertisesAuthenticatedSocketVoteDelivery(message)
				: VotingPluginWire.advertisesVoteDeliveryAcknowledgement(message);
		if (supportsReliableDelivery) {
			legacyVoteDeliveryServers.remove(key);
			reliableVoteDeliveryServers.add(key);
		} else {
			reliableVoteDeliveryServers.remove(key);
			legacyVoteDeliveryServers.add(key);
		}
		if (VotingPluginWire.advertisesVoteDelayRejectionAcknowledgement(message)) {
			reliableVoteDelayRejectionServers.add(key);
		} else {
			reliableVoteDelayRejectionServers.remove(key);
		}
		retryReliableVoteDeliveries(server);
	}

	private void retryReliableVoteDeliveries() {
		retryReliableVoteDeliveries(null);
	}

	private synchronized void retryReliableVoteDeliveries(String onlyServer) {
        if (onlyServer == null) retryPluginMessageVotePartyRewards(null);
		ReliableVoteDeliveryOutbox outbox = reliableVoteDeliveryOutbox;
		if (outbox == null) return;
        // The ready window follows usable carriers; durable deferred ownership does
        // not consume send slots needed by a different backend.
        for (ReliableVoteDeliveryOutbox.Entry entry : outbox.snapshot()) {
            if (VotingPluginWire.SUB_VOTE_UPDATE.equals(entry.envelope().getSubChannel())
                    && !entry.deferredUpdate() && !entry.legacyDeliveryFenced() && !entry.awaitingReceiptRelease()
                    && (method != BungeeMethod.PLUGINMESSAGING || !isSomeoneOnlineServerForVoteRouting(entry.server()))) {
                outbox.setUpdateReady(entry.server(), UUID.fromString(
                        entry.envelope().getFields().get(VotingPluginWire.K_VOTE_ID)), false);
            }
        }
		int delay = 1;
		for (ReliableVoteDeliveryOutbox.Entry entry : outbox.snapshot()) {
			if (onlyServer != null && !entry.server().equalsIgnoreCase(onlyServer)) continue;
			if (VotingPluginWire.SUB_VOTE_UPDATE.equals(entry.envelope().getSubChannel())
					&& !entry.legacyDeliveryFenced()
					&& (method != BungeeMethod.PLUGINMESSAGING
							|| !isSomeoneOnlineServerForVoteRouting(entry.server()))) continue;
			try {
				String voteId = entry.envelope().getFields().get(VotingPluginWire.K_VOTE_ID);
				UUID parsedVoteId = UUID.fromString(voteId);
                if (VotingPluginWire.SUB_VOTE_UPDATE.equals(entry.envelope().getSubChannel())
                        && !entry.legacyDeliveryFenced()) {
                    if (!outbox.isFirstPendingUpdate(entry.server(), parsedVoteId)
                            || !pluginMessageDispatcher.hasBudget(entry.server(), null, false)
                            || entry.deferredUpdate() && !outbox.setUpdateReady(entry.server(), parsedVoteId, true)) continue;
                }
				String deliveryKey = legacyDeliveryKey(entry.server(), parsedVoteId,
						entry.envelope().getSubChannel());
				if (entry.awaitingReceiptRelease()) {
					if (supportsReliableVoteDelivery(entry.server(), entry.envelope().getSubChannel())) {
						JsonEnvelope release = VotingPluginWire.voteDeliveryReceiptRelease(
								entry.server(), parsedVoteId, entry.envelope().getSubChannel(),
								entry.envelope().getFields().get(VotingPluginWire.K_UUID));
						if (sendReliableVoteDelivery(entry.server(), delay, "release", parsedVoteId,
								entry.envelope().getSubChannel(), release)) delay++;
					} else if (isLegacyVoteDelivery(entry.server(), entry.envelope().getSubChannel())
							&& !retireLegacyPluginMessageDelivery(outbox, entry.server(), parsedVoteId,
									entry.envelope().getSubChannel())) {
						debug("Completed legacy vote remains queued until its local retirement is durable for "
								+ entry.server());
					}
					continue;
				}
				if (entry.legacyDeliveryFenced()) {
					if (rejectedLegacyVoteDeliveries.contains(deliveryKey)) {
						if (outbox.rejectLegacyDelivery(entry.server(), parsedVoteId,
								entry.envelope().getSubChannel())) {
							rejectedLegacyVoteDeliveries.remove(deliveryKey);
						}
						continue;
					}
					if (!retireLegacyPluginMessageDelivery(outbox, entry.server(), parsedVoteId,
							entry.envelope().getSubChannel())) {
						debug("Accepted legacy vote remains fenced until its local retirement is durable for "
								+ entry.server());
					}
					continue;
				}
				if (supportsReliableVoteDelivery(entry.server(), entry.envelope().getSubChannel())) {
					JsonEnvelope requested = VotingPluginWire.requestVoteDeliveryAcknowledgement(entry.envelope());
					if (sendReliableVoteDelivery(entry.server(), delay, "vote", parsedVoteId,
							entry.envelope().getSubChannel(), requested)) delay++;
				} else if (isLegacyVoteDelivery(entry.server(), entry.envelope().getSubChannel())) {
					if (!outbox.beginLegacyDelivery(entry.server(), parsedVoteId,
							entry.envelope().getSubChannel())) {
						debug("Legacy vote delivery remains queued until its attempt fence is durable for "
								+ entry.server());
						continue;
					}
					if (!sendProxyBroadcastEnvelopeNow(entry.server(), entry.envelope())) {
						if (!outbox.rejectLegacyDelivery(entry.server(), parsedVoteId,
								entry.envelope().getSubChannel())) {
							rejectedLegacyVoteDeliveries.add(deliveryKey);
							debug("Rejected legacy vote remains fenced until its rejected state is durable for "
									+ entry.server());
						}
						debug("Legacy vote delivery remains queued because the transport rejected it for "
								+ entry.server());
						continue;
					}
					delay++;
					if (!retireLegacyPluginMessageDelivery(outbox, entry.server(), parsedVoteId,
							entry.envelope().getSubChannel())) {
						debug("Legacy vote delivery was accepted but remains fenced until its local retirement is durable for "
								+ entry.server());
					}
				} else {
					continue;
				}
			} catch (RuntimeException failure) {
				debug("Vote delivery retry remains queued for " + entry.server());
			}
		}
	}

	private boolean retireLegacyPluginMessageDelivery(ReliableVoteDeliveryOutbox outbox,
			String server, UUID voteId, String subChannel) {
        ReliableVoteDeliveryOutbox.Entry entry = outbox.find(server, voteId, subChannel).orElse(null);
        if (entry != null && (entry.awaitingReceiptRelease() || entry.legacyDeliveryFenced())
                && !persistCachedReceiptOwners(entry)) return false;
		if (!outbox.retireLegacyDelivery(server, voteId, subChannel)) return false;
		pluginMessageDispatcher.acknowledge(server, pluginMessageAttemptKey("vote", voteId, subChannel));
		pluginMessageDispatcher.acknowledge(server, pluginMessageAttemptKey("release", voteId, subChannel));
		return true;
	}

	private synchronized boolean sendReliableVoteDelivery(String server, int delay, String phase, UUID voteId,
			String subChannel, JsonEnvelope envelope) {
        if ("release".equals(phase)) {
            ReliableVoteDeliveryOutbox.Entry entry = reliableVoteDeliveryOutbox == null ? null
                    : reliableVoteDeliveryOutbox.find(server, voteId, subChannel).orElse(null);
            if (entry == null || !persistCachedReceiptOwners(entry)) return false;
        }
		if (method == BungeeMethod.HTTP) {
			return sendStableHttpEnvelope(server,
					VotingPluginWire.reliableHttpDeliveryId(phase, server, voteId, subChannel), envelope);
		}
		if (method == BungeeMethod.PLUGINMESSAGING) {
			ReliableVoteDeliveryOutbox outbox = reliableVoteDeliveryOutbox;
			ReliableVoteDeliveryOutbox.Entry current = outbox == null ? null
					: outbox.find(server, voteId, subChannel).orElse(null);
			if (current == null || current.awaitingReceiptRelease() != "release".equals(phase)
					|| !supportsReliableVoteDelivery(server, subChannel)) return false;
			if (!pluginMessageDispatcher.hasBudget(server, pluginMessageAttemptKey(phase, voteId, subChannel),
					"release".equals(phase))) return false;
			if (encodePluginMessage(envelope) == null) return false;
			return pluginMessageDispatcher.trySend(server, pluginMessageAttemptKey(phase, voteId, subChannel),
					"release".equals(phase), () -> handoffPluginMessage(server, envelope));
		}
		GlobalMessageProxyHandler handler = globalMessageProxyHandler;
		if (handler == null) return false;
		handler.sendMessage(server, delay, envelope);
		return true;
	}

	private String pluginMessageAttemptKey(String phase, UUID voteId, String subChannel) {
		return phase + '\0' + subChannel + '\0' + voteId;
	}

	private String legacyDeliveryKey(String server, UUID voteId, String subChannel) {
		return server.trim().toLowerCase(Locale.ROOT) + '\u0000' + subChannel + '\u0000' + voteId;
	}

	/**
	 * Backends older than the presence protocol never announce themselves, so votes queued for
	 * them would wait forever. They do answer Status, which marks them as legacy and releases the
	 * queue. Ask at most once per interval, and only while votes are waiting.
	 */
	private void probeUnknownVoteDeliveryCapability(String server) {
		GlobalMessageProxyHandler handler = globalMessageProxyHandler;
		if (handler == null || server == null || method == BungeeMethod.PLUGINMESSAGING || method == BungeeMethod.HTTP
				|| supportsReliableVoteDelivery(server) || isLegacyVoteDelivery(server)) return;
		long now = System.nanoTime();
		String key = server.trim().toLowerCase(Locale.ROOT);
		Long previous = voteDeliveryCapabilityProbes.get(key);
		// Half the timer interval, so a timer tick is never skipped by scheduling jitter.
		if (previous != null
				&& now - previous < TimeUnit.SECONDS.toNanos(VOTE_DELIVERY_CAPABILITY_PROBE_SECONDS / 2)) return;
		voteDeliveryCapabilityProbes.put(key, now);
		handler.sendMessage(server, 1, VotingPluginWire.status(server, UUID.randomUUID()));
	}

	private void probeReliableVoteDeliveryCapabilities() {
		if (method != BungeeMethod.PLUGINMESSAGING) {
			ReliableVoteDeliveryOutbox outbox = reliableVoteDeliveryOutbox;
			if (outbox == null) return;
			Set<String> waiting = new LinkedHashSet<>();
			for (ReliableVoteDeliveryOutbox.Entry entry : outbox.snapshot()) waiting.add(entry.server());
			waiting.forEach(this::probeUnknownVoteDeliveryCapability);
			return;
		}
		if (globalMessageProxyHandler == null) return;
		int delay = 1;
		for (String server : getAllAvailableServers()) {
			// Plugin messaging requires an active player connection to carry the
			// payload to a backend. Avoid a permanent once-per-minute failed Status
			// probe loop while that backend is empty.
			if (!isSomeoneOnlineServer(server)) continue;
			globalMessageProxyHandler.sendMessage(server, delay++,
					VotingPluginWire.status(server, UUID.randomUUID()));
		}
	}

	private synchronized void handleVoteDeliveryAcknowledgement(JsonEnvelope message) {
		if (!VotingPluginWire.advertisesVoteDeliveryAcknowledgement(message)) return;
		String server = message.getFields().getOrDefault(VotingPluginWire.K_SERVER, "");
		String voteId = message.getFields().getOrDefault(VotingPluginWire.K_VOTE_ID, "");
		String subChannel = message.getFields().getOrDefault(VotingPluginWire.K_VOTE_DELIVERY_SUBCHANNEL, "");
		try {
			if (VotingPluginWire.SUB_VOTE_UPDATE.equals(subChannel) || !supportsReliableVoteDelivery(server)) return;
			ReliableVoteDeliveryOutbox outbox = reliableVoteDeliveryOutbox;
			UUID parsedVoteId = UUID.fromString(voteId);
			if (outbox != null && !outbox.acknowledgeCompletion(server, parsedVoteId, subChannel)) {
				debug("Ignored unmatched or unpersisted vote delivery acknowledgement from " + server);
			} else if (outbox != null) {
				pluginMessageDispatcher.acknowledge(server, pluginMessageAttemptKey("vote", parsedVoteId, subChannel));
				try {
					ReliableVoteDeliveryOutbox.Entry completed = outbox.find(
							server, parsedVoteId, subChannel).orElse(null);
					JsonEnvelope release = VotingPluginWire.voteDeliveryReceiptRelease(
							server, parsedVoteId, subChannel, completed == null ? ""
									: completed.envelope().getFields().get(VotingPluginWire.K_UUID));
					if (!sendReliableVoteDelivery(server, 1, "release", parsedVoteId, subChannel, release)) {
						debug("Vote receipt release remains queued after the immediate send was rejected for " + server);
					}
				} catch (RuntimeException failure) {
					debug("Vote receipt release remains queued after the immediate send failed for " + server);
				}
			}
		} catch (IllegalArgumentException invalidVoteId) {
			debug("Ignored vote delivery acknowledgement with invalid vote ID from " + server);
		}
	}

	private synchronized void handleVoteDeliveryReceiptReleaseAcknowledgement(JsonEnvelope message) {
		if (!VotingPluginWire.advertisesVoteDeliveryAcknowledgement(message)) return;
		String server = message.getFields().getOrDefault(VotingPluginWire.K_SERVER, "");
		String voteId = message.getFields().getOrDefault(VotingPluginWire.K_VOTE_ID, "");
		String subChannel = message.getFields().getOrDefault(VotingPluginWire.K_VOTE_DELIVERY_SUBCHANNEL, "");
		try {
			if (VotingPluginWire.SUB_VOTE_UPDATE.equals(subChannel) || !supportsReliableVoteDelivery(server)) return;
			ReliableVoteDeliveryOutbox outbox = reliableVoteDeliveryOutbox;
            ReliableVoteDeliveryOutbox.Entry entry = outbox == null ? null
                    : outbox.find(server, UUID.fromString(voteId), subChannel).orElse(null);
            if (entry != null && !persistCachedReceiptOwners(entry)) return;
			if (outbox != null && !outbox.acknowledgeReceiptRelease(
					server, UUID.fromString(voteId), subChannel)) {
				debug("Ignored unmatched or unpersisted vote receipt release acknowledgement from " + server);
			} else if (outbox != null) {
				pluginMessageDispatcher.acknowledge(server,
						pluginMessageAttemptKey("release", UUID.fromString(voteId), subChannel));
			}
		} catch (IllegalArgumentException invalidVoteId) {
			debug("Ignored vote receipt release acknowledgement with invalid vote ID from " + server);
		}
	}

	public synchronized void checkCachedVotes(String server) {
		int delay = 1;
		if (isServerValid(server)) {
			if (isSomeoneOnlineServerForVoteRouting(server)) {
				if (getVoteCacheHandler().hasVotes(server) && !getConfig().getBlockedServers().contains(server)) {
					ArrayList<OfflineBungeeVote> c = getVoteCacheHandler().getVotes(server);
					ArrayList<OfflineBungeeVote> removed = new ArrayList<>();
					if (!c.isEmpty()) {
						List<OfflineBungeeVote> pendingBatch = c.stream()
								.filter(vote -> !vote.isRewardDelivered() && vote.isCachedVoteBatchValid()
                                && isCachedVotePlayerEligible(server, vote)).toList();
						boolean batchPrepared = getVoteCacheHandler().prepareCachedVoteBatch(server, false,
								pendingBatch, pendingBatch.size());
						boolean recoveryOnly = !batchPrepared || getVoteCacheHandler().isJsonStorageQuarantined();
						int num = 1;
						int numberOfVotes = c.size();
						for (OfflineBungeeVote cache : c) {
							if (recoveryOnly && !canRecoverDurableCachedVote(server, cache)) continue;
							if (!cache.isCachedVoteBatchValid() || !retainStandaloneBroadcastProgress(cache)
									|| !retainCachedRewardAcceptance(server, cache)) continue;
							if (cache.isDeliveryStateDirty() && !persistServerVoteDelivery(server, cache)) {
								continue;
							}
							if (cache.isProxyBroadcastHandled() && cache.needsBroadcastOn(server)) {
								Set<String> forwarded = sendProxyBroadcast(Collections.singleton(server),
										cache.getUuid(), cache.getPlayerName(), cache.getService(), cache.getTime(),
										cache.getText(), cache.isWasOnlineKnown() && cache.isWasOnline(), cache);
								boolean broadcastChanged = cache.getBroadcastForwardedServers().addAll(forwarded);
								if (broadcastChanged) {
									cache.setBroadcastForwarded(cache.isProxyBroadcastComplete());
									if (!retainStandaloneBroadcastProgress(cache)) continue;
								}
								if ((broadcastChanged || cache.isDeliveryStateDirty())
										&& !persistServerVoteDelivery(server, cache)) continue;
							}
							if (cache.isRewardDelivered()) {
								if (cache.isProxyBroadcastHandled() && !cache.isProxyBroadcastComplete()) continue;
								removed.add(cache);
								continue;
							}

							boolean toSend = isCachedVotePlayerEligible(server, cache);
							if (toSend) {
								boolean broadcastHere = !cache.isProxyBroadcastHandled() && cache.needsBroadcastOn(server);
								if (!cache.isProxyBroadcastHandled() && broadcastHere
										&& getConfig().getProxyBroadcastEnabled()) {
									String playerName = currentPlayerName(cache);
									boolean playerOnline = isPlayerOnlineForVoteRouting(playerName);
									String playerServer = playerOnline ? getCurrentPlayerServerForVoteRouting(playerName)
											: null;

									Set<String> targets = proxyBroadcastDecider.resolveTargets(playerOnline,
											playerServer);
									broadcastHere = proxyBroadcastDecider.shouldBroadcast(server, targets);
								}

								if (!sendVoteEnvelopeAccepted(server, delay,
										cachedVoteEnvelope(cache, false, broadcastHere, num, numberOfVotes), cache)) {
									debug("Retaining cached vote because the transport rejected delivery for " + server);
									persistServerVoteDelivery(server, cache);
									continue;
								}
								delay++;
								num++;
								cache.setRewardDelivered(true);
							cache.setDeliveryStateDirty(true);
								if (!retainCachedRewardAcceptance(server, cache)) continue;
								if (!persistServerVoteDelivery(server, cache)) {
									continue;
								}
								if (cache.isProxyBroadcastHandled() && !cache.isProxyBroadcastComplete()) {
									continue;
								}
								removed.add(cache);
							} else {
								debug("Not sending vote because user isn't on server " + server + ": "
										+ cache.toString());
							}
						}
						getVoteCacheHandler().removeServerVotes(server, removed);
					} else {
						debug("No cached votes for server: " + server);
					}
				} else {
					debug("No cached votes for server: " + server);
				}
			}
		} else {
			debug("Server not valid: " + server);
		}
	}

    /** Only an independently journaled reliable delivery may progress past failed batch staging. */
    private boolean canRecoverDurableCachedVote(String server, OfflineBungeeVote vote) {
        return method == BungeeMethod.PLUGINMESSAGING && supportsReliableVoteDelivery(server)
                && vote != null && vote.getVoteId() != null && vote.isCachedVoteBatchValid()
                && vote.hasCachedVoteBatch() && vote.isCachedBatchDurable()
                && !vote.isRewardDelivered() && !vote.isDeliveryStateDirty()
                && !isIncompleteRewardJournalOwner(vote)
                && (!vote.isProxyBroadcastHandled() || vote.isProxyBroadcastComplete());
    }

    private boolean isCachedVotePlayerEligible(String server, OfflineBungeeVote vote) {
        if (!getConfig().getWaitForUserOnline()) return true;
        String playerName = currentPlayerName(vote);
        return isPlayerOnlineForVoteRouting(playerName)
                && server.equals(getCurrentPlayerServerForVoteRouting(playerName));
    }

	public synchronized void checkOnlineVotes(String player, String uuid, String server) {
		int delay = 1;
		if (isPlayerOnlineForVoteRouting(player) && getVoteCacheHandler().hasOnlineVotes(uuid)) {
			ArrayList<OfflineBungeeVote> c = getVoteCacheHandler().getOnlineVotes(uuid);
			if (!c.isEmpty()) {
				if (server == null) {
					server = getCurrentPlayerServerForVoteRouting(player);
				}
				if (!getConfig().getBlockedServers().contains(server)) {
					int num = 1;
					int numberOfVotes = (int) c.stream().filter(vote -> !vote.isRewardDelivered()).count();
					List<OfflineBungeeVote> pendingBatch = c.stream().filter(vote -> !vote.isRewardDelivered() && vote.isCachedVoteBatchValid()).toList();
					boolean batchPrepared = getVoteCacheHandler().prepareCachedVoteBatch(uuid, true, pendingBatch, pendingBatch.size());
					boolean recoveryOnly = !batchPrepared || getVoteCacheHandler().isJsonStorageQuarantined();
					boolean deliveredReward = false;
					for (OfflineBungeeVote cache : new ArrayList<>(c)) {
						if (recoveryOnly && !canRecoverDurableCachedVote(server, cache)) continue;
						if (!cache.isCachedVoteBatchValid() || !retainStandaloneBroadcastProgress(cache)
								|| !reconcileOnlineRewardAcceptance(uuid, cache)) continue;
						if (isIncompleteRewardJournalOwner(cache)) {
							if (!materializeRewardJournalOwner(uuid, cache)) continue;
							if (!cache.isProxyBroadcastHandled() || cache.isProxyBroadcastComplete()) {
								if (!getVoteCacheHandler().tryRemoveOnlineVote(uuid, cache)) {
									scheduleCachedVoteDeliveryRetry();
								}
							}
							continue;
						}
						if (cache.isDeliveryStateDirty() && !persistOnlineVoteDelivery(uuid, cache)) {
							continue;
						}
						if (cache.isProxyBroadcastHandled()) {
							Set<String> pendingTargets = new LinkedHashSet<>(cache.getBroadcastTargets());
							pendingTargets.removeAll(cache.getBroadcastForwardedServers());
							List<String> blockedServers = getConfig().getBlockedServers();
							if (blockedServers != null) {
								pendingTargets.removeAll(blockedServers);
							}
							boolean broadcastChanged = cache.getBroadcastForwardedServers().addAll(sendProxyBroadcast(pendingTargets,
									cache.getUuid(), cache.getPlayerName(), cache.getService(), cache.getTime(),
									cache.getText(), cache.isWasOnlineKnown() && cache.isWasOnline(), cache));
							cache.setBroadcastForwarded(cache.isProxyBroadcastComplete());
							if (!retainStandaloneBroadcastProgress(cache)) continue;
							if ((broadcastChanged || cache.isDeliveryStateDirty())
									&& !persistOnlineVoteDelivery(uuid, cache)) continue;
						}
						boolean broadcastHere = !cache.isProxyBroadcastHandled() && cache.needsBroadcastOn(server);
						if (!cache.isProxyBroadcastHandled() && broadcastHere
								&& getConfig().getProxyBroadcastEnabled()) {
							String playerServer = (server != null) ? server : getCurrentPlayerServerForVoteRouting(player);

							Set<String> targets = proxyBroadcastDecider.resolveTargets(true, playerServer);
							broadcastHere = proxyBroadcastDecider.shouldBroadcast(server, targets);
						}

						if (!cache.isRewardDelivered()) {
							if (!sendVoteEnvelopeAccepted(server, delay,
									cachedVoteEnvelope(cache, true, broadcastHere, num, numberOfVotes), cache)) {
								debug("Retaining online vote because the transport rejected delivery for " + server);
								persistOnlineVoteDelivery(uuid, cache);
								continue;
							}
							cache.setRewardDelivered(true);
							cache.setDeliveryStateDirty(true);
							if (!retainCachedRewardAcceptance(server, cache)) continue;
							if (!persistOnlineVoteDelivery(uuid, cache)) continue;
							deliveredReward = true;
							delay++;
							num++;
						}

						if (!cache.isProxyBroadcastHandled() || cache.isProxyBroadcastComplete()) {
							getVoteCacheHandler().removeOnlineVote(uuid, cache);
						}
					}

					// multiproxy: envelope-only
					if (deliveredReward && getConfig().getMultiProxySupport()
							&& getConfig().getMultiProxyOneGlobalReward()) {
						multiProxyHandler.sendClearVote(uuid, player);
					}
				}
			}
		}
	}

	/**
	 * Retries voter-keyed standalone broadcasts when any player makes a target
	 * backend available as a plugin-message carrier.
	 *
	 * @param server backend server that gained a carrier
	 */
	protected synchronized void retryPendingOnlineBroadcasts(String server) {
		List<String> blockedServers = getConfig().getBlockedServers();
		if (server == null || (blockedServers != null && blockedServers.contains(server))) {
			return;
		}
		ArrayList<String> broadcastOwners = new ArrayList<>(getVoteCacheHandler().getOnlineVoteUUIDs());
		if (method == BungeeMethod.PLUGINMESSAGING) {
			Collections.rotate(broadcastOwners, -pluginMessageDispatcher.cacheTurn(server, true, broadcastOwners.size()));
		}
		for (String cachedUuid : broadcastOwners) {
			for (OfflineBungeeVote cache : new ArrayList<>(getVoteCacheHandler().getOnlineVotes(cachedUuid))) {
				if (!retainStandaloneBroadcastProgress(cache)) continue;
				if (isIncompleteRewardJournalOwner(cache) && !materializeRewardJournalOwner(cachedUuid, cache)) {
					continue;
				}
				if (retryCompletedRewardJournalOwner(cachedUuid, cache)) {
					continue;
				}
				if (cache.isDeliveryStateDirty() && !persistOnlineVoteDelivery(cachedUuid, cache)) {
					continue;
				}
				if (!cache.isProxyBroadcastHandled() || !cache.needsBroadcastOn(server)) {
					continue;
				}
				Set<String> forwarded = sendProxyBroadcast(Collections.singleton(server), cache.getUuid(),
					cache.getPlayerName(), cache.getService(), cache.getTime(), cache.getText(),
						cache.isWasOnlineKnown() && cache.isWasOnline(), cache);
				if (cache.getBroadcastForwardedServers().addAll(forwarded)) {
					cache.setBroadcastForwarded(cache.isProxyBroadcastComplete());
					if (!retainStandaloneBroadcastProgress(cache)) continue;
					if (cache.isRewardDelivered() && cache.isProxyBroadcastComplete()) {
						getVoteCacheHandler().removeOnlineVote(cachedUuid, cache);
					} else {
						persistOnlineVoteDelivery(cachedUuid, cache);
					}
				} else if (cache.isDeliveryStateDirty()) {
					persistOnlineVoteDelivery(cachedUuid, cache);
				}
			}
		}
	}

	protected synchronized void retryPendingTimeBroadcasts(String server) {
		List<String> blockedServers = getConfig().getBlockedServers();
		if (server == null || (blockedServers != null && blockedServers.contains(server))) {
			return;
		}
		if (getVoteCacheHandler().getTimeChangeQueue() == null) {
			return;
		}
		for (VoteTimeQueue vote : new ArrayList<>(getVoteCacheHandler().getTimeChangeQueue())) {
			if (vote.isDeliveryStateDirty() && !persistTimeVoteDelivery(vote)) {
				continue;
			}
			if (vote.isDelayRejected() || !vote.isProxyBroadcastHandled() || vote.getUuid().isEmpty() || !vote.getBroadcastTargets().contains(server)
					|| vote.getBroadcastForwardedServers().contains(server)) {
				continue;
			}
			Set<String> forwarded = sendProxyBroadcast(Collections.singleton(server), vote.getUuid(), vote.getName(),
					vote.getService(), vote.getTime(), vote.getTotals(), false, vote);
			if (vote.getBroadcastForwardedServers().addAll(forwarded) || vote.isDeliveryStateDirty()) {
				persistTimeVoteDelivery(vote);
			}
		}
	}

	/**
	 * Periodically retries every pending voter-keyed standalone broadcast. This is
	 * required for broker transports whose recovery does not produce a player-login
	 * carrier event.
	 */
	public synchronized void retryPendingOnlineBroadcasts() {
		if (!getVoteCacheHandler().retryPendingVotePersistence()) {
			scheduleCachedVoteDeliveryRetry();
		}
		for (String cachedUuid : new LinkedHashSet<>(getVoteCacheHandler().getOnlineVoteUUIDs())) {
			for (OfflineBungeeVote cache : new ArrayList<>(getVoteCacheHandler().getOnlineVotes(cachedUuid))) {
				if (!retainStandaloneBroadcastProgress(cache)) continue;
				if (isIncompleteRewardJournalOwner(cache) && !materializeRewardJournalOwner(cachedUuid, cache)) {
					continue;
				}
				if (retryCompletedRewardJournalOwner(cachedUuid, cache)) {
					continue;
				}
				if (cache.isDeliveryStateDirty() && !persistOnlineVoteDelivery(cachedUuid, cache)) {
					continue;
				}
				if (cache.isProxyBroadcastHandled() && cache.isRewardDelivered()
						&& cache.isProxyBroadcastComplete()) {
					getVoteCacheHandler().removeOnlineVote(cachedUuid, cache);
					continue;
				}
				if (!cache.isProxyBroadcastHandled()) {
					continue;
				}
				Set<String> pendingTargets = new LinkedHashSet<>(cache.getBroadcastTargets());
				pendingTargets.removeAll(cache.getBroadcastForwardedServers());
				List<String> blockedServers = getConfig().getBlockedServers();
				if (blockedServers != null) {
					pendingTargets.removeAll(blockedServers);
				}
				Set<String> forwarded = sendProxyBroadcast(pendingTargets, cache.getUuid(), cache.getPlayerName(),
					cache.getService(), cache.getTime(), cache.getText(),
						cache.isWasOnlineKnown() && cache.isWasOnline(), cache);
				if (cache.getBroadcastForwardedServers().addAll(forwarded)) {
					cache.setBroadcastForwarded(cache.isProxyBroadcastComplete());
					if (!retainStandaloneBroadcastProgress(cache)) continue;
					if (cache.isRewardDelivered() && cache.isProxyBroadcastComplete()) {
						getVoteCacheHandler().removeOnlineVote(cachedUuid, cache);
					} else {
						persistOnlineVoteDelivery(cachedUuid, cache);
					}
				} else if (cache.isDeliveryStateDirty()) {
					persistOnlineVoteDelivery(cachedUuid, cache);
				}
			}
		}
		retryPendingTimeBroadcasts();
	}

	public synchronized void retryPendingTimeBroadcasts() {
		if (getVoteCacheHandler().getTimeChangeQueue() == null) {
			return;
		}
		for (VoteTimeQueue vote : new ArrayList<>(getVoteCacheHandler().getTimeChangeQueue())) {
			if (vote.isDeliveryStateDirty() && !persistTimeVoteDelivery(vote)) {
				continue;
			}
			if (vote.isDelayRejected() || !vote.isProxyBroadcastHandled() || vote.getUuid().isEmpty()) {
				continue;
			}
			Set<String> pendingTargets = new LinkedHashSet<>(vote.getBroadcastTargets());
			pendingTargets.removeAll(vote.getBroadcastForwardedServers());
			List<String> blockedServers = getConfig().getBlockedServers();
			if (blockedServers != null) {
				pendingTargets.removeAll(blockedServers);
			}
			Set<String> forwarded = sendProxyBroadcast(pendingTargets, vote.getUuid(), vote.getName(), vote.getService(),
					vote.getTime(), vote.getTotals(), false, vote);
			if (vote.getBroadcastForwardedServers().addAll(forwarded) || vote.isDeliveryStateDirty()) {
				persistTimeVoteDelivery(vote);
			}
		}
	}

	protected synchronized boolean persistTimeVoteDelivery(VoteTimeQueue vote) {
		if (getVoteCacheHandler().updateTimeVote(vote)) {
			vote.setDeliveryStateDirty(false);
			return true;
		}
		vote.setDeliveryStateDirty(true);
		scheduleTimeVoteDeliveryRetry();
		return false;
	}

	private void scheduleTimeVoteDeliveryRetry() {
		if (timeVoteDeliveryRetryScheduled || getScheduler() == null) {
			return;
		}
		timeVoteDeliveryRetryScheduled = true;
		try {
			getScheduler().schedule(() -> {
				synchronized (VotingPluginProxy.this) {
					timeVoteDeliveryRetryScheduled = false;
				}
				retryPendingTimeBroadcasts();
			}, 5, TimeUnit.SECONDS);
		} catch (RuntimeException e) {
			timeVoteDeliveryRetryScheduled = false;
			debug("Unable to schedule timed broadcast state retry: " + e.getMessage());
		}
	}

	protected synchronized boolean persistServerVoteDelivery(String server, OfflineBungeeVote vote) {
		if (getVoteCacheHandler().updateServerVote(server, vote)) {
			vote.setDeliveryStateDirty(false);
			return true;
		}
		vote.setDeliveryStateDirty(true);
		scheduleCachedVoteDeliveryRetry();
		return false;
	}

	protected synchronized boolean persistOnlineVoteDelivery(String uuid, OfflineBungeeVote vote) {
		if (getVoteCacheHandler().updateOnlineVote(uuid, vote)) {
			vote.setDeliveryStateDirty(false);
			return true;
		}
		vote.setDeliveryStateDirty(true);
		scheduleCachedVoteDeliveryRetry();
		return false;
	}

	private void scheduleCachedVoteDeliveryRetry() {
		if (cachedVoteDeliveryRetryScheduled || getScheduler() == null) {
			return;
		}
		cachedVoteDeliveryRetryScheduled = true;
		try {
			getScheduler().schedule(() -> {
				synchronized (VotingPluginProxy.this) {
					cachedVoteDeliveryRetryScheduled = false;
				}
				retryCachedVoteDeliveryPersistence();
			}, 5, TimeUnit.SECONDS);
		} catch (RuntimeException e) {
			cachedVoteDeliveryRetryScheduled = false;
			debug("Unable to schedule cached broadcast state retry: " + e.getMessage());
		}
	}

	private synchronized void retryCachedVoteDeliveryPersistence() {
		if (!getVoteCacheHandler().retryPendingVotePersistence()) {
			scheduleCachedVoteDeliveryRetry();
		}
		for (String server : getVoteCacheHandler().getCachedVotesServers()) {
			for (OfflineBungeeVote vote : new ArrayList<>(getVoteCacheHandler().getVotes(server))) {
				if (vote.isDeliveryStateDirty()) {
					persistServerVoteDelivery(server, vote);
				}
			}
		}
		for (String uuid : new LinkedHashSet<>(getVoteCacheHandler().getOnlineVoteUUIDs())) {
			for (OfflineBungeeVote vote : new ArrayList<>(getVoteCacheHandler().getOnlineVotes(uuid))) {
				if (retryCompletedRewardJournalOwner(uuid, vote)) continue;
				if (vote.isDeliveryStateDirty()) {
					persistOnlineVoteDelivery(uuid, vote);
				}
			}
		}
	}

	public synchronized void checkVoteParty() {
		if (runtimeReplacementPrepared) return;
		if (!getConfig().getVotePartyEnabled()) return;
		if (votePartyVotes < currentVotePartyVotesRequired) {
			saveVoteCacheFile();
			return;
		}
		if (!retryPendingVotePartyProxyEffects()) {
			persistRetainedVotePartyThreshold();
			return;
		}
		PendingVotePartyProxyEffects stagedProxyEffects = PendingVotePartyProxyEffects.empty();
		if (method == BungeeMethod.HTTP) {
			try {
				stagedProxyEffects = new PendingVotePartyProxyEffects(getConfig().getVotePartyBroadcast(),
						getConfig().getVotePartyBungeeCommands());
			} catch (IllegalArgumentException oversized) {
				logSevere("HTTP vote-party proxy effects exceed the durable backlog limit; retaining the vote-party threshold");
				persistRetainedVotePartyThreshold();
				return;
			}
		}
		Collection<String> targets = getConfig().getVotePartySendToAllServers()
				? getAllAvailableServers() : getConfig().getVotePartyServersToSend();
		Map<String, String> onlineTargets = onlineVotePartyTargets(targets);
		PluginMessageDispatcher.Batch pluginParty = null;
        PendingPluginMessageVotePartyRewards previousPluginRewards = null;
        PendingPluginMessageVotePartyRewards stagedPluginRewards = null;
		if (method == BungeeMethod.PLUGINMESSAGING) {
            if (!flushPluginPartyOutcomes()) { persistRetainedVotePartyThreshold(); return; }
            previousPluginRewards = getVoteCacheHandler().getPluginMessageVotePartyRewards();
            stagedPluginRewards = previousPluginRewards;
            UUID batchId = UUID.randomUUID();
            Map<String, java.util.function.BooleanSupplier> sends = new LinkedHashMap<>();
            try {
                for (String target : onlineTargets.values()) {
                    var delivery = new PendingPluginMessageVotePartyRewards.Delivery(batchId, UUID.randomUUID(),
                            target, PendingPluginMessageVotePartyRewards.State.READY);
                    stagedPluginRewards = stagedPluginRewards.with(delivery);
                    sends.put(target, () -> handoffPluginMessageVotePartyReward(delivery));
                }
            } catch (IllegalArgumentException full) {
                logSevere("Plugin-message vote-party backlog cannot admit the complete target plan; retaining the threshold");
                persistRetainedVotePartyThreshold();
                return;
            }
            byte[] frame = encodePluginMessage(VotingPluginWire.votePartyBungee());
            pluginParty = frame == null ? null : pluginMessageDispatcher.reserveBatch(sends, frame.length);
            if (pluginParty == null) { persistRetainedVotePartyThreshold(); return; }
		}
		if (method == BungeeMethod.HTTP && !canQueueVotePartyRewards(onlineTargets)) {
			try {
				saveVotePartyStateDurably();
			} catch (IOException failure) {
				throw new IllegalStateException("Unable to retain the full HTTP vote-party backlog", failure);
			}
			return;
		}

		Map<String, String> stagedRewards = new LinkedHashMap<>();
		if (method == BungeeMethod.HTTP) {
			for (String canonicalServer : onlineTargets.keySet()) {
				String deliveryId = UUID.randomUUID().toString();
				setVoteCachePendingVotePartyReward(canonicalServer, deliveryId, true);
				stagedRewards.put(canonicalServer, deliveryId);
			}
		}
		int previousVotes = votePartyVotes;
		int previousRequired = currentVotePartyVotesRequired;
		int previousIncrease = getVoteCacheVotePartyIncreaseVotesRequired();
		PendingVotePartyProxyEffects previousProxyEffects = method == BungeeMethod.HTTP
				? getVoteCachePendingVotePartyProxyEffects() : PendingVotePartyProxyEffects.empty();
		if (method == BungeeMethod.HTTP) setVoteCachePendingVotePartyProxyEffects(stagedProxyEffects);
        PendingPluginMessageVotePartyRewards beforePluginRewards = previousPluginRewards;
        PendingPluginMessageVotePartyRewards committedPluginRewards = stagedPluginRewards;
        PluginMessageDispatcher.Batch reservedPluginParty = pluginParty;
        BungeeMethod partyMethod = method;
        Runnable commitThreshold = () -> {
            if (committedPluginRewards != null)
                getVoteCacheHandler().setPluginMessageVotePartyRewards(committedPluginRewards);
            debug("Vote party reached");
            addCurrentVotePartyVotes(-currentVotePartyVotesRequired);
            currentVotePartyVotesRequired += getConfig().getVotePartyIncreaseVotesRequired();
            setVoteCacheVotePartyIncreaseVotesRequired(
                    previousIncrease + getConfig().getVotePartyIncreaseVotesRequired());
            try {
                if (partyMethod == BungeeMethod.HTTP || partyMethod == BungeeMethod.PLUGINMESSAGING) saveVotePartyStateDurably();
                else saveVoteCacheFile();
            } catch (IOException | RuntimeException failure) {
                if (reservedPluginParty != null) reservedPluginParty.cancel();
                votePartyVotes = previousVotes;
                setVoteCacheVotePartyCurrentVotes(previousVotes);
                currentVotePartyVotesRequired = previousRequired;
                setVoteCacheVotePartyIncreaseVotesRequired(previousIncrease);
                for (Map.Entry<String, String> staged : stagedRewards.entrySet())
                    setVoteCachePendingVotePartyReward(staged.getKey(), staged.getValue(), false);
                if (partyMethod == BungeeMethod.HTTP) setVoteCachePendingVotePartyProxyEffects(previousProxyEffects);
                if (beforePluginRewards != null) getVoteCacheHandler().setPluginMessageVotePartyRewards(beforePluginRewards);
                throw failure instanceof RuntimeException runtime ? runtime
                        : new IllegalStateException("Unable to persist vote-party rewards", failure);
            }
        };
        try {
            if (committedPluginRewards != null) getVoteCacheHandler().runVotePartyCacheTransaction(commitThreshold);
            else commitThreshold.run();
        } catch (RuntimeException failure) {
            if (pluginParty != null) pluginParty.cancel();
            throw failure;
        }

		if (method == BungeeMethod.HTTP) {
			if (retryPendingVotePartyProxyEffects()) retryPendingVotePartyRewards();
		} else {
			if (pluginParty != null) { pluginParty.activate(); scheduleVotePartyDeliveryRetry(); }
			if (!getConfig().getVotePartyBroadcast().isEmpty()) broadcast(getConfig().getVotePartyBroadcast());
			for (String command : getConfig().getVotePartyBungeeCommands()) runConsoleCommand(command);
			if (pluginParty == null) for (String server : targets) sendVoteParty(server);
		}
	}

	private void persistRetainedVotePartyThreshold() {
		try {
			saveVotePartyStateDurably();
		} catch (IOException failure) {
			throw new IllegalStateException("Unable to retain the HTTP vote-party threshold", failure);
		}
	}

	private Map<String, String> onlineVotePartyTargets(Collection<String> targets) {
		Map<String, String> online = new LinkedHashMap<>();
		for (String server : targets) if (isSomeoneOnlineServerForVoteRouting(server))
			online.putIfAbsent(server.toLowerCase(Locale.ROOT), server);
		return online;
	}

	private boolean canQueueVotePartyRewards(Map<String, String> targets) {
		for (String server : targets.keySet()) {
			Collection<String> pending = getVoteCachePendingVotePartyRewardIds(server);
			if (pending != null && pending.size() >= MAX_PENDING_VOTE_PARTY_REWARDS) {
				logSevere("HTTP vote-party reward backlog is full for " + targets.get(server)
						+ "; retaining the vote-party threshold");
				return false;
			}
		}
		return true;
	}

	public abstract void debug(String str);

	private void debug2(String message) {
		debug(message);
	}

	/**
	 * HTTP client used for Mojang API requests.
	 */
	private final HttpClient httpClient = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(5)).build();

	/**
	 * Fetches a player's UUID from the Mojang API.
	 *
	 * @param playerName player name
	 * @return player UUID, or {@code null} if not found
	 * @throws IOException          if the request fails
	 * @throws InterruptedException if interrupted while waiting for the response
	 */
	public UUID fetchUUID(String playerName) throws IOException, InterruptedException {
		if (playerName == null || playerName.equalsIgnoreCase("null")) {
			return null;
		}

		HttpRequest request = HttpRequest.newBuilder()
				.uri(URI.create("https://api.mojang.com/users/profiles/minecraft/" + playerName)).GET()
				.timeout(Duration.ofSeconds(5)).build();

		HttpResponse<String> response = httpClient.send(request, HttpResponse.BodyHandlers.ofString());

		if (response.statusCode() == 400 || response.statusCode() == 404) {
			log("There is no player with the name \"" + playerName + "\"!");
			return null;
		}

		if (response.statusCode() < 200 || response.statusCode() >= 300) {
			throw new IOException("Failed to fetch UUID for " + playerName + ", HTTP " + response.statusCode());
		}

		JsonElement element = JsonParser.parseString(response.body());
		if (element == null || !element.isJsonObject()) {
			return null;
		}

		JsonObject object = element.getAsJsonObject();
		if (!object.has("id") || object.get("id").isJsonNull()) {
			return null;
		}

		String uuidAsString = object.get("id").getAsString();
		return parseUUIDFromString(uuidAsString);
	}

    /** Reads the already loaded authenticator; does not initialize a transport. */
    public String diagnosticSharedKeyFingerprint() {
        SharedTransportEnvelopeAuthenticator current = sharedTransportAuthenticator;
        return current == null ? null : current.diagnosticKeyFingerprint();
    }

	public abstract Set<String> getAllAvailableServers();

	/** Complete platform server set before whitelist/blocked routing filters. */
	public abstract Set<String> getAllConfiguredServers();

	public abstract VotingPluginProxyConfig getConfig();

	public abstract String getCurrentPlayerServer(String player);

	/**
	 * Resolves a player's server for vote routing. A dedicated voting proxy has no
	 * local players, so it uses the backend presence tracker instead.
	 */
	protected String getCurrentPlayerServerForVoteRouting(String player) {
		if (isDedicatedVotingProxyEnabled()) {
			return backendPlayerPresenceTracker.getPlayer(player).map(presence -> presence.getServer()).orElse(null);
		}
		return getCurrentPlayerServer(player);
	}

	/**
	 * Dedicated routing is intentionally unavailable on plugin messaging: that
	 * transport is attached to a player-facing proxy and does not carry backend
	 * presence snapshots.
	 */
	protected boolean isDedicatedVotingProxyEnabled() {
		return getConfig().getDedicatedVotingProxy() && method != null && method.supportsBackendPresence();
	}

	public abstract File getDataFolderPlugin();

	public String getMonthTotalsWithDatePath() {
		LocalDateTime cTime = getBungeeTimeChecker().getTime();
		return getMonthTotalsWithDatePath(cTime);
	}

	public String getMonthTotalsWithDatePath(LocalDateTime cTime) {
		return "MonthTotal-" + cTime.getMonth().toString() + "-" + cTime.getYear();
	}

	public abstract String getProperName(String uuid, String playerName);

	public abstract String getUUID(String playerName);

	/** Vote processing holds this proxy's monitor, so revisions follow the order totals are committed. */
	private long nextTotalsRevision() {
		if (totalsRevisions == null)
			totalsRevisions = new TotalsRevisionSequence(
					new File(getDataFolderPlugin(), "ProxyTotalsRevision.dat").toPath(), System::currentTimeMillis, this::warn);
		return totalsRevisions.next();
	}

	private int getValue(ArrayList<Column> cols, String column, int toAdd) {
		for (Column d : cols) {
			if (d.getName().equalsIgnoreCase(column)) {
				DataValue value = d.getValue();
				int num = 0;
				if (value == null) {
					return toAdd;
				}
				if (value.isInt()) {
					num = value.getInt();
				} else if (value.isString()) {
					try {
						num = Integer.parseInt(value.getString());
					} catch (Exception e) {
						// ignore
					}
				}
				return num + toAdd;
			}
		}
		return toAdd;
	}

	private VoteTotalsSnapshot getProjectedRolloverTotals(ArrayList<Column> data, String player) {
		List<TimeType> timeChanges = getGlobalDataHandler().getTimeChanges();
		boolean resetMonth = timeChanges.contains(TimeType.MONTH);
		boolean resetWeek = timeChanges.contains(TimeType.WEEK);
		boolean resetDay = timeChanges.contains(TimeType.DAY);
		int acceptedQueuedVotes = 0;
		int acceptedGlobalQueuedVotes = 0;
		for (VoteTimeQueue queued : getVoteCacheHandler().getTimeChangeQueue()) {
			if (queued.isDelayRejected()) continue;
			if (!queued.isProcessed()) {
				acceptedGlobalQueuedVotes++;
			}
			if (!queued.isProcessed() && queued.getName() != null && queued.getName().equalsIgnoreCase(player)) {
				acceptedQueuedVotes++;
			}
		}
		int voteIncrement = acceptedQueuedVotes + 1;

		int allTimeTotal = getValue(data, "AllTimeTotal", voteIncrement);
		int monthTotal = resetMonth ? voteIncrement : getValue(data, "MonthTotal", voteIncrement);
		int weeklyTotal = resetWeek ? voteIncrement : getValue(data, "WeeklyTotal", voteIncrement);
		int dailyTotal = resetDay ? voteIncrement : getValue(data, "DailyTotal", voteIncrement);
		int points = getValue(data, "Points", voteIncrement * getConfig().getPointsOnVote());

		int maxVotes = getConfig().getMaxAmountOfVotesPerDay();
		if (maxVotes > 0) {
			int days = getBungeeTimeChecker().getTime().getDayOfMonth();
			if (monthTotal > days * maxVotes) {
				monthTotal = days * maxVotes;
			}
		}
		if (getConfig().getLimitVotePoints() > 0 && points > getConfig().getLimitVotePoints()) {
			points = getConfig().getLimitVotePoints();
		}

		int dateMonthTotal = -1;
		if (getConfig().getStoreMonthTotalsWithDate()) {
			if (getConfig().getUseMonthDateTotalsAsPrimaryTotal()) {
				dateMonthTotal = resetMonth ? voteIncrement
						: getValue(data, getMonthTotalsWithDatePath(), voteIncrement);
			} else {
				dateMonthTotal = monthTotal;
			}
		}

		int[] projectedVoteParty = getProjectedVotePartyState(acceptedGlobalQueuedVotes + 1);
		return new VoteTotalsSnapshot(allTimeTotal, monthTotal, weeklyTotal, dailyTotal, points,
				projectedVoteParty[0], projectedVoteParty[1], dateMonthTotal);
	}

	protected boolean canForwardStandaloneBroadcast(boolean managesTotals) {
		return managesTotals;
	}

	protected int[] getProjectedVotePartyState(int acceptedVotes) {
		int current = votePartyVotes;
		int required = currentVotePartyVotesRequired;
		if (!getConfig().getVotePartyEnabled()) {
			return new int[] { current, required };
		}

		int increase = getConfig().getVotePartyIncreaseVotesRequired();
		for (int i = 0; i < acceptedVotes; i++) {
			current++;
			if (current >= required) {
				current -= required;
				required += increase;
			}
		}
		return new int[] { current, required };
	}

	public abstract String getPluginVersion();

	public abstract int getVoteCacheCurrentVotePartyVotes();

	public abstract long getVoteCacheLastUpdated();

	public abstract int getVoteCachePrevDay();

	public abstract String getVoteCachePrevMonth();

	public abstract int getVoteCachePrevWeek();

	public abstract int getVoteCacheVotePartyIncreaseVotesRequired();

	public abstract Collection<String> getVoteCachePendingVotePartyServers();

	public abstract Collection<String> getVoteCachePendingVotePartyRewardIds(String server);

	public abstract PendingVotePartyProxyEffects getVoteCachePendingVotePartyProxyEffects();

	public abstract PendingVotePartyProxyEffects getVoteCacheQuarantinedVotePartyProxyEffects();

	public abstract void saveVotePartyStateDurably() throws IOException;

	public abstract boolean isPlayerOnline(String playerName);

	/**
	 * Checks online state for vote routing, using backend presence only when this
	 * proxy is explicitly configured as the dedicated voting proxy.
	 */
	protected boolean isPlayerOnlineForVoteRouting(String playerName) {
		return isDedicatedVotingProxyEnabled() ? backendPlayerPresenceTracker.getPlayer(playerName).isPresent()
				: isPlayerOnline(playerName);
	}

	public abstract boolean isServerValid(String server);

	public abstract boolean isSomeoneOnlineServer(String server);

	protected boolean isSomeoneOnlineServerForVoteRouting(String server) {
		if (!isDedicatedVotingProxyEnabled()) {
			return isSomeoneOnlineServer(server);
		}
		com.bencodez.votingplugin.proxy.presence.BackendPresenceStatus status = backendPlayerPresenceTracker
				.getBackendStatus(server);
		return status != null && status.isAvailable() && status.getPlayerCount() > 0;
	}

	public abstract boolean isVoteCacheIgnoreTime();

	public abstract MysqlConfig getVoteCacheMySQLConfig();

	public abstract MysqlConfig getNonVotedCacheMySQLConfig();

	public abstract MysqlConfig getVoteLoggingMySQLConfig();

	/**
	 * Shutdown MySQL-related resources safely.
	 */
	public void shutdownMySql() {
		if (getProxyMysqlMessenger() != null) {
			getProxyMysqlMessenger().shutdown();
			setProxyMysqlMessenger(null);
		}

		if (getProxyMySQL() != null) {
			getProxyMySQL().shutdown();
			setProxyMySQL(null);
		}
	}

	public void load(IVoteCache jsonStorage, INonVotedPlayersStorage nonVotedCacheJson) {
		method = BungeeMethod.getByName(getConfig().getBungeeMethod());
		if (getMethod() == null) {
			method = BungeeMethod.PLUGINMESSAGING;
		}
		SharedTransportEnvelopeAuthenticator initialAuthenticator = createSharedTransportAuthenticator(method);
		sharedTransportAuthenticationFailureLogged.set(false);
		sharedTransportCompatibilityWarningLogged.set(false);
		communicationEncryptionFailureLogged.set(false);
		installTransportSecurity(initialAuthenticator, createCommunicationEncryption(), createProxyOriginSigners(method));
		warnUnsupportedDedicatedVotingProxyMode();
		uuidPlayerNameCache = getProxyMySQL().getRowsUUIDNameQuery();

		bungeeTimeChecker.setTimeChangeFailSafeBypass(getConfig().getTimeChangeFailSafeBypass());
		bungeeTimeChecker.loadTimer();

		voteCacheHandler = new VoteCacheHandler(getVoteCacheMySQLConfig(), getConfig().getVoteCacheUseMySQL(),
				getConfig().getVoteCacheUseMainMySQL(), getProxyMySQL().getMysql(), getConfig().getDebug(),
				jsonStorage) {

			@Override
			public void logInfo1(String msg) {
				logInfo(msg);
			}

			@Override
			public void logSevere1(String msg) {
				logSevere(msg);
			}

			@Override
			public void debug1(Exception e) {
				if (getConfig().getDebug()) {
					e.printStackTrace();
				}
			}

			@Override
			public void debug1(String msg) {
				if (getConfig().getDebug()) {
					debug(msg);
				}
			}

			@Override
			public void debug1(Throwable e) {
				if (getConfig().getDebug()) {
					e.printStackTrace();
				}
			}
		};
		voteCacheHandler.load();
		try {
			reliableVoteDeliveryOutbox = new ReliableVoteDeliveryOutbox(
					new File(getDataFolderPlugin(), "ProxyVoteDeliveryOutbox.dat").toPath());
		} catch (IOException failure) {
			throw new IllegalStateException("Unable to load durable proxy vote delivery outbox", failure);
		}
		synchronized (this) {
			method = retainHttpForPendingDeliveries(method);
		}

		nonVotedPlayersCache = new NonVotedPlayersCache(getNonVotedCacheMySQLConfig(),
				getConfig().getNonVotedCacheUseMySQL(), getConfig().getNonVotedCacheUseMainMySQL(),
				getProxyMySQL().getMysql(), nonVotedCacheJson, getConfig().getDebug()) {

			@Override
			public boolean userExists(String uuid) {
				return getProxyMySQL().containsKeyQuery(uuid);
			}

			@Override
			public void logInfo1(String msg) {
				logInfo(msg);
			}

			@Override
			public void logSevere1(String msg) {
				logSevere(msg);
			}

			@Override
			public void debug1(Exception e) {
				if (getConfig().getDebug()) {
					e.printStackTrace();
				}
			}

			@Override
			public void debug1(String msg) {
				if (getConfig().getDebug()) {
					debug(msg);
				}
			}

			@Override
			public Set<String> getAllUUIDs() {
				return getProxyMySQL().getUuids();
			}
		};

		if (method.equals(BungeeMethod.MYSQL)) {
			try {
				proxyMysqlMessenger = new MySqlMessenger("VotingPlugin",
						getProxyMySQL().getMysql().getConnectionManager().getDataSource(), MySqlMessenger.Mode.PROXY,
						null, // no serverId in PROXY mode
						msg -> {
							if (getConfig().getDebug()) {
								debug("Got from " + msg.source + ": " + msg.envelope.getSubChannel() + " "
										+ msg.envelope.getFields());
							}
							globalMessageProxyHandler.onMessage(msg.envelope);
						});
			} catch (SQLException e) {
				e.printStackTrace();
			}
		} else if (method.equals(BungeeMethod.PLUGINMESSAGING)) {
			if (getConfig().getPluginMessageEncryption()) {
				encryptionHandler = new EncryptionHandler("VotingPlugin",
						new File(getDataFolderPlugin(), "secretkey.key"));
			}
		} else if (method.equals(BungeeMethod.SOCKETS)) {
			encryptionHandler = new EncryptionHandler("VotingPlugin", new File(getDataFolderPlugin(), "secretkey.key"));

			socketHandler = new SocketHandler(getPluginVersion(), getConfig().getBungeeHost(),
					getConfig().getBungeePort(), encryptionHandler, getConfig().getDebug()) {

				@Override
				public void log(String str) {
					logInfo(str);
				}
			};

			socketHandler.add(new SocketReceiver() {
				@Override
				public void onReceiveEnvelope(JsonEnvelope envelope) {
					acceptSocketEnvelope(envelope);
				}
			});

			rebuildSocketClients();
		} else if (method.equals(BungeeMethod.REDIS)) {
			sharedTransportAuthenticator();
			redisHandler = new RedisHandler(getConfig().getRedisHost(), getConfig().getRedisPort(),
					getConfig().getRedisUsername(), getConfig().getRedisPassword(), getConfig().getRedisDbIndex(),
					getConfig().getRedisSsl()) {

				@Override
				public void debug(String message) {
					debug2(message);
				}
			};
			redisPublisherPool = new JedisPool(new HostAndPort(getConfig().getRedisHost(), getConfig().getRedisPort()),
					buildRedisClientConfig(getConfig()));

			runAsync(() -> {
				RedisListener listener = redisHandler.createEnvelopeListener(
						VotingPluginRedisChannels.proxy(getConfig().getRedisPrefix()),
						(ch, env) -> acceptSharedTransportEnvelope(env, Domain.REDIS_PROXY_BACKEND, ch,
								this::dispatchDecryptedGlobalMessage));
				redisHandler.loadListener(listener);
			});

		} else if (method.equals(BungeeMethod.MQTT)) {
			sharedTransportAuthenticator();
			try {
				mqttHandler = new MqttHandler(new MqttServerComm(getConfig().getMqttClientID(),
						getConfig().getMqttBrokerURL(), getConfig().getMqttUsername(), getConfig().getMqttPassword()),
						2);

				mqttHandler.subscribeEnvelopes(getConfig().getMqttPrefix() + "votingplugin/servers/proxy",
						(topic, env) -> acceptSharedTransportEnvelope(env, Domain.MQTT_PROXY_BACKEND, topic,
								this::dispatchDecryptedGlobalMessage));

			} catch (MqttException e) {
				e.printStackTrace();
			} catch (Exception e) {
				e.printStackTrace();
			}
		}

		currentVotePartyVotesRequired = getConfig().getVotePartyVotesRequired()
				+ getVoteCacheVotePartyIncreaseVotesRequired();
		votePartyVotes = getVoteCacheCurrentVotePartyVotes();

		globalMessageProxyHandler = new VotingPluginGlobalMessageProxyHandler();
		registerControlEnrollmentListener(globalMessageProxyHandler);

		globalMessageProxyHandler.addListener(new GlobalMessageListener(VotingPluginWire.SUB_LOGIN) {
			@Override
			public void onReceive(JsonEnvelope message) {
				handleLoginMessage(message);
			}
		});

		globalMessageProxyHandler.addListener(new GlobalMessageListener(VotingPluginWire.SUB_LOGOUT) {
			@Override
			public void onReceive(JsonEnvelope message) {
				if (!method.supportsBackendPresence()) {
					return;
				}
				VotingPluginWire.PlayerPresenceEvent event = VotingPluginWire.readPlayerPresenceEvent(message);
				if (!isPresenceServerValid(event.server, VotingPluginWire.SUB_LOGOUT)
						|| !isPresenceGenerationValid(event.backendIncarnationId, event.backendStartedAt,
								event.presenceTimestamp,
								VotingPluginWire.SUB_LOGOUT)) {
					return;
				}
				if (!backendPlayerPresenceTracker.playerOffline(event.uuid, event.server, event.connectionId,
						event.backendIncarnationId, event.backendStartedAt, event.presenceTimestamp,
						System.currentTimeMillis())) {
					debug("Ignored invalid or stale logout envelope: " + message.getFields());
				}
			}
		});

		globalMessageProxyHandler.addListener(new GlobalMessageListener(VotingPluginWire.SUB_BACKEND_STARTED) {
			@Override
			public void onReceive(JsonEnvelope message) {
				String server = message.getFields().getOrDefault(VotingPluginWire.K_SERVER, "");
				if (!method.supportsBackendPresence()) {
					updateReliableVoteDeliveryCapability(server, message);
					return;
				}
				UUID backendIncarnationId = VotingPluginWire.readBackendIncarnationId(message);
				long backendStartedAt = VotingPluginWire.readBackendStartedAt(message);
				long presenceTimestamp = VotingPluginWire.readPresenceTimestamp(message);
				if (isPresenceServerValid(server, VotingPluginWire.SUB_BACKEND_STARTED)
						&& isPresenceGenerationValid(backendIncarnationId, backendStartedAt, presenceTimestamp,
								VotingPluginWire.SUB_BACKEND_STARTED)) {
					if (backendPlayerPresenceTracker.backendStarted(server, backendIncarnationId, backendStartedAt,
							presenceTimestamp, System.currentTimeMillis())) {
						updateReliableVoteDeliveryCapability(server, message);
						discardPendingPresenceHandoffs(server);
						pendingBackendRecoverySnapshots.add(presenceServerKey(server));
						requestBackendPresenceSnapshot(server);
					}
				}
			}
		});

		globalMessageProxyHandler.addListener(new GlobalMessageListener(VotingPluginWire.SUB_BACKEND_STOPPED) {
			@Override
			public void onReceive(JsonEnvelope message) {
				if (!method.supportsBackendPresence()) {
					return;
				}
				String server = message.getFields().getOrDefault(VotingPluginWire.K_SERVER, "");
				UUID backendIncarnationId = VotingPluginWire.readBackendIncarnationId(message);
				long backendStartedAt = VotingPluginWire.readBackendStartedAt(message);
				long presenceTimestamp = VotingPluginWire.readPresenceTimestamp(message);
				if (isPresenceServerValid(server, VotingPluginWire.SUB_BACKEND_STOPPED)
						&& isPresenceGenerationValid(backendIncarnationId, backendStartedAt, presenceTimestamp,
								VotingPluginWire.SUB_BACKEND_STOPPED)) {
					if (backendPlayerPresenceTracker.backendStopped(server, backendIncarnationId, backendStartedAt,
							presenceTimestamp, System.currentTimeMillis())) {
						discardPendingPresenceHandoffs(server);
						reliableVoteDeliveryServers.remove(server.trim().toLowerCase(Locale.ROOT));
						reliableVoteDelayRejectionServers.remove(server.trim().toLowerCase(Locale.ROOT));
						legacyVoteDeliveryServers.remove(server.trim().toLowerCase(Locale.ROOT));
						pendingBackendRecoverySnapshots.remove(presenceServerKey(server));
					}
				}
			}
		});

		globalMessageProxyHandler.addListener(new GlobalMessageListener(VotingPluginWire.SUB_BACKEND_HEARTBEAT) {
			@Override
			public void onReceive(JsonEnvelope message) {
				if (!method.supportsBackendPresence()) {
					return;
				}
				String server = message.getFields().getOrDefault(VotingPluginWire.K_SERVER, "");
				UUID backendIncarnationId = VotingPluginWire.readBackendIncarnationId(message);
				long backendStartedAt = VotingPluginWire.readBackendStartedAt(message);
				long presenceTimestamp = VotingPluginWire.readPresenceTimestamp(message);
				if (isPresenceServerValid(server, VotingPluginWire.SUB_BACKEND_HEARTBEAT)
						&& isPresenceGenerationValid(backendIncarnationId, backendStartedAt, presenceTimestamp,
								VotingPluginWire.SUB_BACKEND_HEARTBEAT)) {
					if (backendPlayerPresenceTracker.heartbeat(server, backendIncarnationId, backendStartedAt,
							presenceTimestamp, System.currentTimeMillis())) {
						updateReliableVoteDeliveryCapability(server, message);
					}
				}
			}
		});

		globalMessageProxyHandler.addListener(new GlobalMessageListener(VotingPluginWire.SUB_PRESENCE_SNAPSHOT) {
			@Override
			public void onReceive(JsonEnvelope message) {
				if (!method.supportsBackendPresence()) {
					return;
				}
				String server = message.getFields().getOrDefault(VotingPluginWire.K_SERVER, "");
				if (!isPresenceServerValid(server, VotingPluginWire.SUB_PRESENCE_SNAPSHOT)) {
					return;
				}
				VotingPluginWire.PresenceSnapshot snapshot = VotingPluginWire.readPresenceSnapshot(message);
				long now = System.currentTimeMillis();
				boolean accepted = snapshot.valid
						&& isPresenceGenerationValid(snapshot.backendIncarnationId, snapshot.backendStartedAt,
								snapshot.presenceTimestamp,
								VotingPluginWire.SUB_PRESENCE_SNAPSHOT)
						&& backendPlayerPresenceTracker.applySnapshotChunk(snapshot.server,
								snapshot.requestId, snapshot.chunkIndex, snapshot.chunkCount, snapshot.players,
								snapshot.backendIncarnationId, snapshot.backendStartedAt,
								snapshot.presenceTimestamp, now);
				if (!accepted) {
					debug("Ignored invalid or unexpected presence snapshot from " + snapshot.server);
					if (backendPlayerPresenceTracker.getPendingSnapshotRequestId(snapshot.server, now) == null) {
						discardPendingPresenceHandoffs(snapshot.requestId);
					}
				} else if (backendPlayerPresenceTracker.getPendingSnapshotRequestId(snapshot.server, now) == null) {
					pendingBackendRecoverySnapshots.remove(presenceServerKey(snapshot.server));
					Set<UUID> handoffPlayers = completePendingPresenceHandoffs(snapshot.requestId, snapshot.server,
							snapshot.backendIncarnationId, snapshot.backendStartedAt, now);
					processDedicatedSnapshotLogins(snapshot.server, handoffPlayers);
				}
			}
		});

		globalMessageProxyHandler.addListener(new GlobalMessageListener(VotingPluginWire.SUB_STATUS_OKAY) {
			@Override
			public void onReceive(JsonEnvelope message) {
				updateReliableVoteDeliveryCapability(message.getFields().get(VotingPluginWire.K_SERVER), message);
				handleStatusOkay(message);
			}
		});

		globalMessageProxyHandler.addListener(new GlobalMessageListener(VotingPluginWire.SUB_VOTE_DELIVERY_ACK) {
			@Override
			public void onReceive(JsonEnvelope message) {
				handleVoteDeliveryAcknowledgement(message);
			}
		});

		globalMessageProxyHandler.addListener(
				new GlobalMessageListener(VotingPluginWire.SUB_VOTE_DELIVERY_RECEIPT_RELEASE_ACK) {
			@Override
			public void onReceive(JsonEnvelope message) {
				handleVoteDeliveryReceiptReleaseAcknowledgement(message);
			}
		});

		globalMessageProxyHandler.addListener(new GlobalMessageListener("voteupdate") {
			@Override
			public void onReceive(JsonEnvelope message) {
				int delay = 1;
				for (String send : getAllAvailableServers()) {
					globalMessageProxyHandler.sendMessage(send, delay, message);
					delay++;
				}
			}
		});

		proxyBroadcastDecider = new ProxyBroadcastDecider(() -> getConfig(), () -> getAllAvailableServers(),
				s -> isServerValid(s),
				s -> getConfig().getBlockedServers() != null && getConfig().getBlockedServers().contains(s));

		loadMultiProxySupport();
		loadVoteLoggingMySQL();
		if (method.supportsBackendPresence()) {
			scheduleBackendPresenceStartupResync();
			loadTaskTimer(this::maintainBackendPresence, PRESENCE_MAINTENANCE_INTERVAL_SECONDS,
					PRESENCE_MAINTENANCE_INTERVAL_SECONDS);
		}
		loadTaskTimer(this::retryReliableVoteDeliveries, 10L, 10L);
		loadTaskTimer(this::probeReliableVoteDeliveryCapabilities, 1L,
				VOTE_DELIVERY_CAPABILITY_PROBE_SECONDS);
		startControlServices();
		// Open the listener last: backend callbacks can immediately reach routing,
		// presence, vote-log, multi-proxy, and Control-adjacent runtime helpers.
		if (method.equals(BungeeMethod.HTTP)) {
			startHttpTransportOrFallBack();
		}
		scheduleVotePartyDeliveryRetry();

		debug("VotingPluginProxy loaded, ONLINEMODE: " + getConfig().getOnlineMode());
	}

	private void startControlServices() {
		synchronized (controlLifecycleLock) {
			ControlConnector predecessor = controlConnector;
			if (predecessor != null && predecessor.deferReplacementUntilSafe(this::restartControlServicesAsync)) {
				log("[Control] service restart deferred until the current result is acknowledged");
				return;
			}
			stopControlServicesLocked(true);
			startControlServicesLocked();
		}
	}

	/** Keeps potentially long hosted-Control handoffs off proxy command/event threads. */
	private void restartControlServicesAsync() {
		final long generation = controlServicesGeneration.incrementAndGet();
		try {
			controlLifecycleExecutor.execute(() -> {
				try {
					synchronized (controlLifecycleLock) {
						if (!enabled || generation != controlServicesGeneration.get()) return;
						ControlConnector predecessor = controlConnector;
						if (predecessor != null
								&& predecessor.deferReplacementUntilSafe(this::restartControlServicesAsync)) {
							log("[Control] service restart deferred until the current result is acknowledged");
							return;
						}
						stopControlServicesLocked(true);
						startControlServicesLocked();
					}
				} catch (RuntimeException failure) {
					if (generation == controlServicesGeneration.get()) {
						logSevere("[Control] asynchronous service restart failed: " + failure.getMessage());
					}
				}
			});
		} catch (RuntimeException failure) {
			logSevere("[Control] services were not restarted because async scheduling failed");
		}
	}

	/** Rebuilds a recovery connector from current settings after its durable result is acknowledged. */
	public final void restartControlServicesAfterRecovery() {
		restartControlServicesAsync();
	}

	private void stopControlServices(boolean waitForHosted) {
		synchronized (controlLifecycleLock) {
			stopControlServicesLocked(waitForHosted);
		}
	}

	private void startControlServicesLocked() {
		if (getConfig().getControlHostedEnabled()) {
			try {
				hostedControlManager = HostedControlManager.create(this);
				if (hostedControlManager != null) hostedControlManager.start();
			} catch (IOException | IllegalArgumentException e) {
				hostedControlManager = null;
				logSevere("[Control Host] configuration or automatic enrollment is invalid; VotingPlugin remains unaffected");
			}
		}
		try {
			controlConnector = ControlConnector.create(this);
			if (controlConnector != null) controlConnector.start();
		} catch (IOException | IllegalArgumentException e) {
			controlConnector = null;
			logSevere("[Control] connector configuration or credential is invalid; voting remains unaffected");
		}
	}

	private void stopControlServicesLocked(boolean waitForHosted) {
		ControlConnector connector = controlConnector;
		if (connector != null) {
			try {
				connector.close();
				if (controlConnector == connector) controlConnector = null;
			} catch (RuntimeException failure) {
				if (waitForHosted) throw failure;
				if (controlConnector == connector) controlConnector = null;
				logSevere("[Control] connector did not stop cleanly; proxy cleanup will continue");
			}
		}
		HostedControlManager manager = hostedControlManager;
		if (manager != null) {
			try {
				if (waitForHosted) {
					manager.closeAndWait();
				} else {
					manager.close();
				}
				if (hostedControlManager == manager) hostedControlManager = null;
			} catch (RuntimeException failure) {
				if (waitForHosted) throw failure;
				if (hostedControlManager == manager) hostedControlManager = null;
				logSevere("[Control Host] manager did not stop cleanly; proxy cleanup will continue");
			}
		}
	}

	public String getControlConnectorStatus() {
		ControlConnector connector = controlConnector;
		return connector == null ? "DISABLED" : connector.status().name();
	}

	public String getHostedControlStatus() {
		HostedControlManager manager = hostedControlManager;
		return manager == null ? "DISABLED" : manager.status().name();
	}

	/**
	 * Handles both the original login notification and extended presence logins.
	 * Kept protected so transport-policy behavior can be regression tested without
	 * initializing a live proxy transport.
	 *
	 * @param message login envelope
	 */
	protected void handleLoginMessage(JsonEnvelope message) {
		VotingPluginWire.PlayerPresenceEvent event = VotingPluginWire.readPlayerPresenceEvent(message);
		String player = event.player;
		String uuid = event.uuid;
		String server = event.server;

		if (player.isEmpty() || uuid.isEmpty()) {
			logSevere("Invalid login envelope received: " + message.getFields());
			return;
		}
		boolean legacy = event.connectionId == null && event.backendIncarnationId == null
				&& event.backendStartedAt == 0L && event.presenceTimestamp == 0L;
		boolean accepted = false;
		String deliveryServer = server;
		if (legacy) {
			if (method == BungeeMethod.PLUGINMESSAGING) {
				String proxyServer = getCurrentPlayerServer(player);
				accepted = isLegacyLoginDestinationAuthoritative(player, uuid, proxyServer);
				if (accepted) {
					deliveryServer = proxyServer;
				}
			} else if (method != null && method.supportsBackendPresence()
					&& isPresenceServerValid(server, VotingPluginWire.SUB_LOGIN)) {
				accepted = isLegacyLoginDestinationAuthoritative(player, uuid, server);
			}
		} else if (method != null && method.supportsBackendPresence() && event.connectionId != null
				&& isPresenceServerValid(server, VotingPluginWire.SUB_LOGIN)
				&& isPresenceGenerationValid(event.backendIncarnationId, event.backendStartedAt,
						event.presenceTimestamp, VotingPluginWire.SUB_LOGIN)) {
			BackendPlayerPresenceTracker.PlayerOnlineResult result = backendPlayerPresenceTracker.playerOnlineResult(
					player, uuid, server, event.connectionId,
					event.backendIncarnationId, event.backendStartedAt, event.presenceTimestamp,
					System.currentTimeMillis());
			accepted = result.isAccepted();
			if (result.isConflictingPresence()) {
				requestBackendPresenceSnapshot(server,
						new PendingPresenceHandoff(player, uuid, server, event.connectionId,
								event.backendIncarnationId, event.backendStartedAt,
								result.getConflictSequence(), System.currentTimeMillis()));
			}
		}

		debug("Login: " + player + "/" + uuid + " " + server);
		if (accepted) {
			discardPendingPresenceHandoff(uuid);
			login(player, uuid, deliveryServer);
		} else {
			debug("Ignored invalid or stale login envelope: " + message.getFields());
		}
	}

	/**
	 * Validates a legacy login against an authority independent of the envelope.
	 * Player-facing proxies use their native live route and UUID. A dedicated
	 * voting proxy has no native player session, so it requires an exact modern
	 * presence match for the claimed destination.
	 */
	private boolean isLegacyLoginDestinationAuthoritative(String player, String uuid, String server) {
		if (server == null || server.isBlank()) {
			return false;
		}

		UUID claimedUuid;
		try {
			claimedUuid = UUID.fromString(uuid.trim());
		} catch (RuntimeException e) {
			return false;
		}

		if (isDedicatedVotingProxyEnabled()) {
			PlayerPresence presence = backendPlayerPresenceTracker.getPlayer(player).orElse(null);
			return presence != null && presence.getServer().equalsIgnoreCase(server)
					&& (!getConfig().getOnlineMode() || presence.getUuid().equals(claimedUuid));
		}

		if (!isPlayerOnline(player)) {
			return false;
		}
		String proxyServer = getCurrentPlayerServer(player);
		if (proxyServer == null || !proxyServer.equalsIgnoreCase(server)) {
			return false;
		}
		if (!getConfig().getOnlineMode()) {
			return true;
		}

		String authoritativeUuid = getUUID(player);
		if (authoritativeUuid == null || authoritativeUuid.isBlank()) {
			return false;
		}
		try {
			return claimedUuid.equals(UUID.fromString(authoritativeUuid.trim()));
		} catch (IllegalArgumentException e) {
			return false;
		}
	}

	private VoteLogMysqlTable voteLogMysqlTable;

	@Getter
	private ProxyBroadcastDecider proxyBroadcastDecider;

	public void loadVoteLoggingMySQL() {
		if (getConfig().getVoteLoggingEnabled()) {
			if (getConfig().getVoteLoggingUseMainMySQL()) {
				voteLogMysqlTable = new VoteLogMysqlTable("votingplugin_votelog", getProxyMySQL().getMysql(),
						getVoteLoggingMySQLConfig(), getConfig().getDebug()) {

					@Override
					public void logSevere(String string) {
						VotingPluginProxy.this.logSevere(string);
					}

					@Override
					public void logInfo(String string) {
						VotingPluginProxy.this.logInfo(string);
					}

					@Override
					public void debug(Throwable e) {
						if (getConfig().getDebug()) {
							e.printStackTrace();
						}
					}

					@Override
					public String getServerName() {
						return "Proxy";
					}
				};
			} else {
				voteLogMysqlTable = new VoteLogMysqlTable("votingplugin_votelog", getVoteLoggingMySQLConfig(),
						getConfig().getDebug()) {

					@Override
					public void logSevere(String string) {
						VotingPluginProxy.this.logSevere(string);
					}

					@Override
					public void logInfo(String string) {
						VotingPluginProxy.this.logInfo(string);
					}

					@Override
					public void debug(Throwable e) {
						if (getConfig().getDebug()) {
							e.printStackTrace();
						}
					}

					@Override
					public String getServerName() {
						return "Proxy";
					}
				};
			}

			if (getConfig().getVoteLoggingPurgeDays() > 0) {
				loadTaskTimer(() -> voteLogMysqlTable.purgeOlderThanDays(getConfig().getVoteLoggingPurgeDays(), 100),
						60, 60 * 60);
			}

			debug("Vote logging MySQL enabled");
		} else {
			debug("Vote logging MySQL disabled");
		}
	}

	public abstract void loadTaskTimer(Runnable runnable, long delaySeconds, long repeatSeconds);


	/** Legacy senders cannot retry a receiver-generated ID. Hand partial effects to the timed queue. */
	private synchronized void receiveLegacyForward(String player, String service, boolean realVote, boolean timeQueue,
			long queueTime, VoteTotalsSnapshot text, String uuid) {
		if (runtimeReplacementPrepared) throw new VoteRetryException();
		UUID id = UUID.randomUUID();
		long time = queueTime == 0L ? System.currentTimeMillis() : queueTime;
		VoteTotalsSnapshot forwarded = text == null ? null : VoteTotalsSnapshot.parseStorage(text.toStorageString());
		if (forwarded != null) forwarded.setLocalProxyOrigin(false);
		if (multiProxyVoteRetries.size() >= MAX_MULTI_PROXY_VOTE_RETRIES) {
			if (!retainForwardedVoteOverflow(player, service, realVote, forwarded, uuid, id, time,
					"", false, false, -1L)) throw new VoteRetryException();
			if (!scheduleQueuedVoteReplay()) logSevere("Legacy overflow retained for replay after scheduler recovery");
			return;
		}
		if (vote(player, service, realVote, timeQueue, time, forwarded, uuid, null, id,
				false, false, false, -1L) != QueuedVoteResult.RETRY) return;

		LiveVoteRetryState retry = liveVoteRetries.get(id);
		VoteTimeQueue row = retry == null ? new VoteTimeQueue(id, player, service, time)
				: snapshotIncomingVoteForRestart(new PendingIncomingVote(id, player, service, time));
		if (retry == null) {
			row.setUuid(uuid);
			row.setRealVote(realVote);
		}
		if ((retry == null || retry.totals == null) && forwarded != null) row.setTotals(forwarded.toStorageString());
		row.setCanonicalOccurrenceTime(-1L);
		if (retainIncomingVoteForRestart(row)) {
			if (retry != null) retry.queuedVote = findQueuedVote(id);
			if (!scheduleQueuedVoteReplay()) logSevere("Legacy vote retained for replay after scheduler recovery");
			return;
		}
		// If both journal stores failed, reuse bounded live retries without creating another vote ID.
		MultiProxyVoteRetry pending = new MultiProxyVoteRetry(player, service, realVote, timeQueue, time,
				forwarded, uuid, id, "", false, false, -1L);
		pending.legacyWithoutSender = true;
		multiProxyVoteRetries.put(id, pending);
		scheduleMultiProxyVoteRetry(pending, true, "legacy handoff");
	}

	public void loadMultiProxySupport() {
		synchronized (transportSecurityLock) {
			if (usesSharedMultiProxyIngress()) {
				if (!proxyOriginSigners.isEmpty())
					throw new IllegalStateException("Proxy origin signing cannot use shared-key multi-proxy ingress");
				sharedMultiProxyIngressSeen = true;
			}
		}
		if (multiProxyHandler != null) {
			multiProxyHandler.close();
		}
		// A handler owns one transport-security generation. In particular, callbacks
		// retained by a reused Redis connection must not start verifying with a newly
		// installed authenticator while they still decrypt with this handler's old
		// encryption policy during a soft reload.
		SharedTransportEnvelopeAuthenticator multiProxyAuthenticator = getConfig().getMultiProxySupport()
				? sharedTransportAuthenticator() : sharedTransportAuthenticator;
		multiProxyHandler = new MultiProxyHandler() {

			@Override
			public void addNonVotedPlayerCache(String uuid, String player) {
				addNonVotedPlayer(uuid, player);
			}

			@Override
			public void clearVote(String uuid) {
				getVoteCacheHandler().clearOnlineVoteRewards(uuid);
			}

			@Override
			public boolean getDebug() {
				return getConfig().getDebug();
			}

			@Override
			public boolean getCommunicationEncryption() {
				return getConfig().getCommunicationEncryption();
			}

			@Override
			public EncryptionHandler getEncryptionHandler() {
				return encryptionHandler;
			}

			@Override
			public MultiProxyMethod getMultiProxyMethod() {
				return MultiProxyMethod.getByName(getConfig().getMultiProxyMethod());
			}

			@Override
			public String getMultiProxyPassword() {
				return getConfig().getMultiProxyRedisPassword();
			}

			@Override
			public String getMultiProxyRedisHost() {
				return getConfig().getMultiProxyRedisHost();
			}

			@Override
			public int getMultiProxyRedisPort() {
				return getConfig().getMultiProxyRedisPort();
			}

			@Override
			public boolean getMultiProxyRedisSsl() {
				return getConfig().getMultiProxyRedisSsl();
			}

			@Override
			public int getMultiProxyRedisDbIndex() {
				return getConfig().getMultiProxyRedisDbIndex();
			}

			@Override
			public boolean getMultiProxyRedisUseExistingConnection() {
				return getConfig().getMultiProxyRedisUseExistingConnection();
			}

			@Override
			public String getMultiProxyServerName() {
				return getConfig().getProxyServerName();
			}

			@Override
			public Collection<String> getMultiProxyServers() {
				return getConfig().getMultiProxyServers();
			}

			@Override
			public MultiProxyServerSocketConfiguration getMultiProxyServersConfiguration(String s) {
				return new MultiProxyServerSocketConfigurationBungee(s,
						getConfig().getMultiProxyServersConfiguration(s));
			}

			@Override
			public String getMultiProxySocketHostHost() {
				return getConfig().getMultiProxySocketHostHost();
			}

			@Override
			public int getMultiProxySocketHostPort() {
				return getConfig().getMultiProxySocketHostPort();
			}

			@Override
			public boolean getMultiProxySupportEnabled() {
				return getConfig().getMultiProxySupport();
			}

			@Override
			public String getMultiProxyUsername() {
				return getConfig().getMultiProxyRedisUsername();
			}

			@Override
			public File getPluginDataFolder() {
				return getDataFolderPlugin();
			}

			@Override
			public boolean getPrimaryServer() {
				return getConfig().getPrimaryServer();
			}

			@Override
			public List<String> getProxyServers() {
				return getConfig().getProxyServers();
			}

			@Override
			public RedisHandler getRedisHandler() {
				return redisHandler;
			}

			@Override
			public String getRedisPrefix() {
				return getConfig().getRedisPrefix();
			}

			@Override
			public SharedTransportEnvelopeAuthenticator getSharedTransportAuthenticator() {
				return multiProxyAuthenticator;
			}

			@Override
			public String getVersion() {
				return getPluginVersion();
			}

			@Override
			public void logInfo(String msg) {
				log(msg);
			}

			@Override
			public void runAsnc(Runnable runnable) {
				runAsync(runnable);
			}

			@Override
			public void setEncryptionHandler(EncryptionHandler encryptionHandler1) {
				encryptionHandler = encryptionHandler1;
			}

			@Override
			public void triggerVote(String player, String service, boolean realVote, boolean timeQueue, long queueTime,
					VoteTotalsSnapshot text, String uuid) {
				receiveLegacyForward(player, service, realVote, timeQueue, queueTime, text, uuid);
			}

			@Override
			public void triggerVote(String player, String service, boolean realVote, boolean timeQueue, long queueTime,
					VoteTotalsSnapshot text, String uuid, UUID voteId) {
				receiveMultiProxyVote(player, service, realVote, timeQueue, queueTime, text, uuid, voteId);
			}

			@Override
			public void triggerVote(String player, String service, boolean realVote, boolean timeQueue, long queueTime,
					VoteTotalsSnapshot text, String uuid, UUID voteId, String origin) {
				receiveMultiProxyVote(player, service, realVote, timeQueue, queueTime, text, uuid, voteId, origin);
			}

			@Override
			public void triggerVote(String player, String service, boolean realVote, boolean timeQueue, long queueTime,
					VoteTotalsSnapshot text, String uuid, UUID voteId, String origin, boolean delayValidated,
					boolean delayValidationKnown) {
				receiveMultiProxyVote(player, service, realVote, timeQueue, queueTime, text, uuid, voteId, origin,
						delayValidated, delayValidationKnown);
			}

			@Override
			public void triggerVote(String player, String service, boolean realVote, boolean timeQueue, long queueTime,
					VoteTotalsSnapshot text, String uuid, UUID voteId, String origin, boolean delayValidated,
					boolean delayValidationKnown, long canonicalOccurrenceTime) {
				receiveMultiProxyVote(player, service, realVote, timeQueue, queueTime, text, uuid, voteId, origin,
						delayValidated, delayValidationKnown, canonicalOccurrenceTime);
			}

			@Override
			public void onMultiProxyVoteAcknowledged(UUID voteId, String recipient) {
				handleMultiProxyVoteAcknowledgement(voteId, recipient);
			}

			@Override
			public void onMultiProxyVoteRetirementAcknowledged(UUID voteId, String recipient) {
				handleMultiProxyVoteRetirementAcknowledgement(voteId, recipient);
			}

			@Override
			public void onMultiProxyVoteRetirementRequested(UUID voteId, String origin) {
				handleMultiProxyVoteRetirementRequest(voteId, origin);
			}
		};
		multiProxyHandler.loadMultiProxySupport();
	}

	/** Receives and locally retries a forwarded vote under its wire-stable identity. */
	protected synchronized void receiveMultiProxyVote(String player, String service, boolean realVote,
			boolean timeQueue, long queueTime, VoteTotalsSnapshot totals, String uuid, UUID wireVoteId) {
		receiveMultiProxyVote(player, service, realVote, timeQueue, queueTime, totals, uuid, wireVoteId, "", false,
				false);
	}

	/** Receives a reliable envelope and retains its sender only for a later ACK. */
	protected synchronized void receiveMultiProxyVote(String player, String service, boolean realVote,
			boolean timeQueue, long queueTime, VoteTotalsSnapshot totals, String uuid, UUID wireVoteId, String origin) {
		receiveMultiProxyVote(player, service, realVote, timeQueue, queueTime, totals, uuid, wireVoteId, origin, false,
				false);
	}

	/** Receives a reliable envelope together with its primary delay decision. */
	protected synchronized void receiveMultiProxyVote(String player, String service, boolean realVote,
			boolean timeQueue, long queueTime, VoteTotalsSnapshot totals, String uuid, UUID wireVoteId, String origin,
			boolean delayValidated, boolean delayValidationKnown) {
		// A shared membership key cannot assert locally admitted provenance. Clone
		// the decoded totals so no later cache/overflow path retains a wire claim.
		if (totals != null) {
			totals = VoteTotalsSnapshot.parseStorage(totals.toStorageString());
			totals.setLocalProxyOrigin(false);
		}
		receiveMultiProxyVote(player, service, realVote, timeQueue, queueTime, totals, uuid, wireVoteId, origin,
				delayValidated, delayValidationKnown, queueTime);
	}

	protected synchronized void receiveMultiProxyVote(String player, String service, boolean realVote,
			boolean timeQueue, long queueTime, VoteTotalsSnapshot totals, String uuid, UUID wireVoteId, String origin,
			boolean delayValidated, boolean delayValidationKnown, long canonicalOccurrenceTime) {
		UUID voteId = wireVoteId == null ? UUID.randomUUID() : wireVoteId;
		if (completedMultiProxyVotes.containsKey(voteId)) {
			acknowledgeCompletedMultiProxyVote(voteId, origin);
			return;
		}
		if (getVoteCacheHandler().hasMultiProxyVoteCompletion(voteId)) {
			rememberCompletedMultiProxyVote(voteId);
			acknowledgeCompletedMultiProxyVote(voteId, origin);
			return;
		}
		MultiProxyVoteRetry retry = multiProxyVoteRetries.get(voteId);
		if (retry == null) {
			if (multiProxyVoteRetries.size() >= MAX_MULTI_PROXY_VOTE_RETRIES) {
				// Do not drop a sender delivery when the in-memory retry fence is full.
				// The ordinary timed-vote cache is bounded by durable storage rather than
				// this process heap and is loaded again after a restart. It also lets the
				// normal queue processor drain the spill as retry slots become available.
				if (retainForwardedVoteOverflow(player, service, realVote, totals, uuid, voteId, queueTime, origin,
						delayValidated, delayValidationKnown, canonicalOccurrenceTime)) {
					scheduleTimeVoteRetry();
					return;
				}
				logSevere("Unable to durably retain forwarded multi-proxy vote while the bounded retry queue is full");
				return;
			}
			retry = new MultiProxyVoteRetry(player, service, realVote, timeQueue, queueTime, totals, uuid, voteId, origin,
					delayValidated, delayValidationKnown, canonicalOccurrenceTime);
			multiProxyVoteRetries.put(voteId, retry);
		}
		if (!retry.scheduled) attemptMultiProxyVote(retry);
	}

	/** Durably spills an over-capacity forwarded vote into the normal replay queue. */
	private boolean retainForwardedVoteOverflow(String player, String service, boolean realVote,
			VoteTotalsSnapshot totals, String uuid, UUID voteId, long queueTime, String origin, boolean delayValidated,
			boolean delayValidationKnown, long canonicalOccurrenceTime) {
		if (voteId == null || player == null || service == null || uuid == null) return false;
		for (VoteTimeQueue queued : getVoteCacheHandler().getTimeChangeQueue()) {
			if (voteId.equals(queued.getVoteId())) return true;
		}
		long time = queueTime == 0L ? System.currentTimeMillis() : queueTime;
		VoteTimeQueue queued = new VoteTimeQueue(voteId, player, service, time, false,
				Collections.emptySet(), Collections.emptySet(), totals == null ? "" : totals.toString(), false, uuid);
		queued.setCanonicalOccurrenceTime(canonicalOccurrenceTime);
		queued.setRealVote(realVote);
		queued.setMultiProxyOrigin(origin == null ? "" : origin);
		if (delayValidationKnown) queued.setDelayValidated(delayValidated);
		return getVoteCacheHandler().addTimeVoteToCache(queued);
	}

	/** Shared legacy-storage decoder for replay and cache trust-boundary normalization. */
	public static String[] decodeForwardedQueueTotals(String encoded) {
		if (encoded == null || !encoded.startsWith(FORWARDED_QUEUE_TOTALS_PREFIX)) {
			return new String[] { "true", encoded == null ? "" : encoded };
		}
		int flagIndex = FORWARDED_QUEUE_TOTALS_PREFIX.length();
		int separator = flagIndex + 1;
		if (encoded.length() <= separator || (encoded.charAt(flagIndex) != '0' && encoded.charAt(flagIndex) != '1')
				|| encoded.charAt(separator) != ':') {
			return new String[] { "true", encoded };
		}
		char realVote = encoded.charAt(FORWARDED_QUEUE_TOTALS_PREFIX.length());
		try {
			String decoded = new String(Base64.getUrlDecoder().decode(encoded.substring(separator + 1)), StandardCharsets.UTF_8);
			return new String[] { realVote == '1' ? "true" : "false", decoded };
		} catch (IllegalArgumentException invalidEncoding) {
			return new String[] { "true", encoded };
		}
	}

	private synchronized void attemptMultiProxyVote(MultiProxyVoteRetry retry) {
		attemptMultiProxyVote(retry, true);
	}

	private synchronized void attemptMultiProxyVote(MultiProxyVoteRetry retry, boolean allowSchedule) {
		if (multiProxyVoteRetries.get(retry.voteId) != retry) return;
		retry.scheduled = false;
		if (!enabled) return;
		if (retry.phase == MultiProxyVoteRetry.Phase.PERSIST_DEFERRED_RECEIPT) {
			if (persistDeferredMultiProxyReceipt(retry)) {
				multiProxyVoteRetries.remove(retry.voteId);
			} else if (findUnprocessedQueuedVote(retry.voteId) == null
					&& getVoteCacheHandler().hasMultiProxyVoteCompletion(retry.voteId)) {
				completeMultiProxyVote(retry);
			} else {
				scheduleMultiProxyVoteRetry(retry, allowSchedule, "deferred-receipt persistence");
			}
			return;
		}
		if (retry.phase == MultiProxyVoteRetry.Phase.PERSIST_COMPLETION) {
			if (getVoteCacheHandler().hasMultiProxyVoteCompletion(retry.voteId)
					|| getVoteCacheHandler().markMultiProxyVoteCompletedDurably(retry.voteId)) {
				completeMultiProxyVote(retry);
			} else {
				scheduleMultiProxyVoteRetry(retry, allowSchedule, "completion-record persistence");
			}
			return;
		}
		try {
			VoteTimeQueue retained = findQueuedVote(retry.voteId);
			QueuedVoteResult result = vote(retry.player, retry.service, retry.realVote, retry.timeQueue, retry.queueTime,
					retry.totals, retry.uuid, retained != null && retained.isDelayRejected() ? retained : null,
					retry.voteId, retry.delayValidated, retry.delayValidationKnown);
			if (result == QueuedVoteResult.RETRY) throw new VoteRetryException();
			if (retry.legacyWithoutSender) {
				// No remote sender knows this ID or can retire a completion receipt.
				multiProxyVoteRetries.remove(retry.voteId);
				return;
			}
			VoteTimeQueue deferred = findUnprocessedQueuedVote(retry.voteId);
			if (deferred != null && (retry.timeQueue || deferred.isDelayRejected())) {
				retry.phase = MultiProxyVoteRetry.Phase.PERSIST_DEFERRED_RECEIPT;
				retry.attempts = 0;
				if (persistDeferredMultiProxyReceipt(retry)) multiProxyVoteRetries.remove(retry.voteId);
				else scheduleMultiProxyVoteRetry(retry, allowSchedule, "deferred-receipt persistence");
				return;
			}
			retry.phase = MultiProxyVoteRetry.Phase.PERSIST_COMPLETION;
			retry.attempts = 0;
			if (getVoteCacheHandler().markMultiProxyVoteCompletedDurably(retry.voteId)) {
				completeMultiProxyVote(retry);
			} else {
				scheduleMultiProxyVoteRetry(retry, allowSchedule, "completion-record persistence");
			}
		} catch (VoteRetryException retryable) {
			scheduleMultiProxyVoteRetry(retry, allowSchedule, "durable-storage");
		}
	}

	/** Binds a deferred receiver queue to its origin before dropping its live retry fence. */
	private boolean persistDeferredMultiProxyReceipt(MultiProxyVoteRetry retry) {
		VoteTimeQueue queued = findUnprocessedQueuedVote(retry.voteId);
		if (queued == null) return false;
		queued.setCanonicalOccurrenceTime(retry.canonicalOccurrenceTime);
		queued.setMultiProxyOrigin(retry.origin);
		queued.setRealVote(retry.realVote);
		if (retry.delayValidationKnown) queued.setDelayValidated(retry.delayValidated);
		queued.setDeliveryStateDirty(true);
		return persistTimeVoteDelivery(queued);
	}

	private VoteTimeQueue findUnprocessedQueuedVote(UUID voteId) {
		VoteTimeQueue queued = findQueuedVote(voteId);
		return queued != null && !queued.isProcessed() ? queued : null;
	}

	private VoteTimeQueue findQueuedVote(UUID voteId) {
		if (voteId == null) return null;
		VoteCacheHandler cache = getVoteCacheHandler();
		if (cache == null || cache.getTimeChangeQueue() == null) return null;
		for (VoteTimeQueue queued : cache.getTimeChangeQueue()) {
			if (voteId.equals(queued.getVoteId())) return queued;
		}
		return null;
	}

	private void completeMultiProxyVote(MultiProxyVoteRetry retry) {
		multiProxyVoteRetries.remove(retry.voteId);
		rememberCompletedMultiProxyVote(retry.voteId);
		acknowledgeCompletedMultiProxyVote(retry.voteId, retry.origin);
	}

	private void acknowledgeCompletedMultiProxyVote(UUID voteId, String origin) {
		if (origin == null || origin.isBlank() || multiProxyHandler == null) return;
		// A durable completion supersedes an outstanding deferred-receipt retry.
		// Settle it before the sender can retire the completion tombstone.
		MultiProxyVoteRetry retry = multiProxyVoteRetries.get(voteId);
		if (retry != null && retry.phase == MultiProxyVoteRetry.Phase.PERSIST_DEFERRED_RECEIPT
				&& origin.equalsIgnoreCase(retry.origin)) {
			multiProxyVoteRetries.remove(voteId);
			rememberCompletedMultiProxyVote(voteId);
		}
		multiProxyHandler.acknowledgeMultiProxyVote(voteId, origin);
	}

	private synchronized void handleMultiProxyVoteRetirementRequest(UUID voteId, String origin) {
		if (voteId == null || origin == null || origin.isBlank() || multiProxyHandler == null) return;
		for (VoteTimeQueue queued : getVoteCacheHandler().getTimeChangeQueue()) {
			if (!voteId.equals(queued.getVoteId())) continue;
			// A completion tombstone can be the only durable proof while deletion of
			// the receiver's processed queue row is retrying. Retire that row first,
			// otherwise deleting the tombstone would let the local queue replay it.
			if (!queued.isProcessed() || !origin.equalsIgnoreCase(queued.getMultiProxyOrigin())
					|| !getVoteCacheHandler().removeTimeVote(queued)) return;
			break;
		}
		if (!getVoteCacheHandler().removeMultiProxyVoteCompletion(voteId)) return;
		removeCompletedMultiProxyVote(voteId);
		multiProxyHandler.acknowledgeMultiProxyVoteRetirement(voteId, origin);
	}

	private void scheduleMultiProxyVoteRetry(MultiProxyVoteRetry retry, boolean allowSchedule, String reason) {
		retry.attempts++;
		ScheduledExecutorService scheduler = getScheduler();
		if (!allowSchedule || retry.attempts >= MAX_MULTI_PROXY_VOTE_ATTEMPTS
				|| scheduler == null || scheduler.isShutdown()) {
			if (!allowSchedule) return;
			logSevere("Forwarded multi-proxy vote remains fenced after bounded " + reason + " retries for "
					+ MinecraftUsernameValidator.sanitizeForLog(retry.player));
			return;
		}
		retry.scheduled = true;
		try {
			scheduler.schedule(retry, 5, TimeUnit.SECONDS);
		} catch (RuntimeException schedulingFailure) {
			retry.scheduled = false;
			logSevere("Unable to schedule a forwarded multi-proxy vote retry; its live side-effect fence was retained");
		}
	}

	private void rememberCompletedMultiProxyVote(UUID voteId) {
		completedMultiProxyVotes.put(voteId, Boolean.TRUE);
		while (completedMultiProxyVotes.size() > MAX_COMPLETED_MULTI_PROXY_VOTES) {
			UUID oldest = completedMultiProxyVotes.keySet().iterator().next();
			removeCompletedMultiProxyVote(oldest);
		}
	}

	private void removeCompletedMultiProxyVote(UUID voteId) {
		completedMultiProxyVotes.remove(voteId);
	}

	public abstract void log(String message);

	/**
	 * Requests a complete player-presence snapshot from one backend server.
	 *
	 * @param server configured backend server name
	 * @return new or already-active request identifier, or null when the server is
	 *         invalid or is inside the snapshot-request cooldown
	 */
	public UUID requestBackendPresenceSnapshot(String server) {
		return requestBackendPresenceSnapshot(server, null);
	}

	private UUID requestBackendPresenceSnapshot(String server, PendingPresenceHandoff handoff) {
		return requestBackendPresenceSnapshot(server, handoff, System.currentTimeMillis(), false);
	}

	private UUID requestBackendPresenceSnapshot(String server, PendingPresenceHandoff handoff, long now,
			boolean handoffAlreadyQueued) {
		if (method == null || !method.supportsBackendPresence() || globalMessageProxyHandler == null
				|| !isPresenceServerValid(server, VotingPluginWire.SUB_PRESENCE_SNAPSHOT_REQUEST)) {
			return null;
		}
		long backendStartedAt = backendPlayerPresenceTracker.getBackendStartedAt(server);
		UUID backendIncarnationId = backendPlayerPresenceTracker.getBackendIncarnationId(server);
		if (backendStartedAt <= 0L || backendIncarnationId == null) {
			return null;
		}
		if (handoff != null && (!server.equalsIgnoreCase(handoff.server)
				|| !backendIncarnationId.equals(handoff.backendIncarnationId)
				|| backendStartedAt != handoff.backendStartedAt)) {
			return null;
		}
		if (handoff != null && (handoffAlreadyQueued ? !isPendingPresenceHandoff(handoff, now)
				: !queuePendingPresenceHandoff(handoff, now))) {
			return null;
		}
		UUID requestId = handoff == null
				? backendPlayerPresenceTracker.beginSnapshot(server, UUID.randomUUID(), backendIncarnationId,
						backendStartedAt, now)
				: backendPlayerPresenceTracker.beginSnapshotForDestinationClaim(server, UUID.randomUUID(),
						backendIncarnationId, backendStartedAt, handoff.playerUuid, handoff.conflictSequence, now);
		boolean created = requestId != null;
		if (!created) {
			requestId = handoff == null ? backendPlayerPresenceTracker.getPendingSnapshotRequestId(server, now)
					: backendPlayerPresenceTracker.getPendingSnapshotRequestIdForDestinationClaim(server,
							handoff.playerUuid, handoff.conflictSequence, now);
		}
		if (requestId == null) {
			if (handoff != null && !backendPlayerPresenceTracker.isCurrentDestinationClaim(handoff.playerUuid,
					handoff.server, handoff.conflictSequence)) {
				discardPendingPresenceHandoff(handoff);
			}
			// A handoff stays unassigned while the destination is inside its snapshot
			// cooldown. Presence maintenance will attach it to the next allowed snapshot.
			return null;
		}
		if (handoff != null) {
			assignPendingPresenceHandoff(handoff, requestId, now);
		}
		if (created) {
			JsonEnvelope request = VotingPluginWire.presenceSnapshotRequest(server, requestId, backendIncarnationId,
					backendStartedAt, now);
			globalMessageProxyHandler.sendMessage(server, 1, request);
		}
		return requestId;
	}

	private boolean queuePendingPresenceHandoff(PendingPresenceHandoff handoff, long now) {
		if (!isPresenceHandoffValid(handoff, now)) {
			return false;
		}
		synchronized (pendingPresenceHandoffs) {
			prunePendingPresenceHandoffs(now);
			PendingPresenceHandoff current = pendingPresenceHandoffs.get(handoff.playerUuid);
			if (current != null && current.conflictSequence > handoff.conflictSequence) {
				return false;
			}
			handoff.requestId = null;
			pendingPresenceHandoffs.put(handoff.playerUuid, handoff);
			return true;
		}
	}

	private boolean isPendingPresenceHandoff(PendingPresenceHandoff handoff, long now) {
		if (!isPresenceHandoffValid(handoff, now)) {
			return false;
		}
		synchronized (pendingPresenceHandoffs) {
			prunePendingPresenceHandoffs(now);
			return pendingPresenceHandoffs.get(handoff.playerUuid) == handoff;
		}
	}

	private void assignPendingPresenceHandoff(PendingPresenceHandoff handoff, UUID requestId, long now) {
		if (requestId == null || !isPresenceHandoffValid(handoff, now)) {
			return;
		}
		synchronized (pendingPresenceHandoffs) {
			prunePendingPresenceHandoffs(now);
			if (pendingPresenceHandoffs.get(handoff.playerUuid) == handoff) {
				handoff.requestId = requestId;
			}
		}
	}

	private boolean isPresenceHandoffValid(PendingPresenceHandoff handoff, long now) {
		return handoff != null && handoff.playerUuid != null && handoff.connectionId != null
				&& handoff.conflictSequence > 0L
				&& now >= handoff.createdAt && now - handoff.createdAt <= PRESENCE_HANDOFF_TIMEOUT_MILLIS;
	}

	private Set<UUID> completePendingPresenceHandoffs(UUID requestId, String server, UUID backendIncarnationId,
			long backendStartedAt, long now) {
		List<PendingPresenceHandoff> completed = new ArrayList<>();
		Set<UUID> completedPlayers = new LinkedHashSet<>();
		synchronized (pendingPresenceHandoffs) {
			prunePendingPresenceHandoffs(now);
			pendingPresenceHandoffs.entrySet().removeIf(entry -> {
				PendingPresenceHandoff handoff = entry.getValue();
				if (!requestId.equals(handoff.requestId)) {
					return false;
				}
				if (handoff.server.equalsIgnoreCase(server)
						&& handoff.backendIncarnationId.equals(backendIncarnationId)
						&& handoff.backendStartedAt == backendStartedAt) {
					completed.add(handoff);
				}
				return true;
			});
		}
		for (PendingPresenceHandoff handoff : completed) {
			PlayerPresence presence = backendPlayerPresenceTracker.getPlayer(handoff.playerUuid).orElse(null);
			if (presence != null && presence.getServer().equalsIgnoreCase(handoff.server)
					&& presence.getConnectionId().equals(handoff.connectionId)) {
				login(handoff.playerName, handoff.uuid, handoff.server);
				completedPlayers.add(handoff.playerUuid);
			}
			releaseDestinationClaim(handoff);
		}
		return completedPlayers;
	}

	/**
	 * Drains voter-keyed cached rewards when a complete recovery snapshot first
	 * confirms a player on a dedicated voting proxy. Cross-backend handoffs are
	 * already processed by their token-bound completion path and are excluded to
	 * avoid a second login callback.
	 */
	protected void processDedicatedSnapshotLogins(String server, Set<UUID> handoffPlayers) {
		if (!isDedicatedVotingProxyEnabled() || server == null || server.isBlank()) {
			return;
		}
		Set<UUID> excluded = handoffPlayers == null ? Collections.emptySet() : handoffPlayers;
		for (PlayerPresence presence : backendPlayerPresenceTracker.getOnlinePlayers()) {
			if (presence.getServer().equalsIgnoreCase(server) && !excluded.contains(presence.getUuid())) {
				login(presence.getPlayerName(), presence.getUuid().toString(), presence.getServer());
			}
		}
	}

	private void discardPendingPresenceHandoff(String uuid) {
		try {
			UUID playerUuid = UUID.fromString(uuid.trim());
			PendingPresenceHandoff removed;
			synchronized (pendingPresenceHandoffs) {
				removed = pendingPresenceHandoffs.remove(playerUuid);
			}
			releaseDestinationClaim(removed);
		} catch (Exception ignored) {
			// Invalid identities are rejected by the presence tracker.
		}
	}

	private void discardPendingPresenceHandoff(PendingPresenceHandoff handoff) {
		boolean removed = false;
		synchronized (pendingPresenceHandoffs) {
			if (handoff != null && pendingPresenceHandoffs.get(handoff.playerUuid) == handoff) {
				pendingPresenceHandoffs.remove(handoff.playerUuid);
				removed = true;
			}
		}
		if (removed) {
			releaseDestinationClaim(handoff);
		}
	}

	private void discardPendingPresenceHandoffs(String server) {
		synchronized (pendingPresenceHandoffs) {
			pendingPresenceHandoffs.entrySet().removeIf(entry -> {
				if (!entry.getValue().server.equalsIgnoreCase(server)) {
					return false;
				}
				releaseDestinationClaim(entry.getValue());
				return true;
			});
		}
	}

	private void discardPendingPresenceHandoffs(UUID requestId) {
		if (requestId == null) {
			return;
		}
		synchronized (pendingPresenceHandoffs) {
			pendingPresenceHandoffs.entrySet().removeIf(entry -> {
				if (!requestId.equals(entry.getValue().requestId)) {
					return false;
				}
				releaseDestinationClaim(entry.getValue());
				return true;
			});
		}
	}

	private void prunePendingPresenceHandoffs(long now) {
		pendingPresenceHandoffs.entrySet().removeIf(entry -> {
			PendingPresenceHandoff handoff = entry.getValue();
			if (now >= handoff.createdAt && now - handoff.createdAt <= PRESENCE_HANDOFF_TIMEOUT_MILLIS) {
				return false;
			}
			releaseDestinationClaim(handoff);
			return true;
		});
	}

	private void releaseDestinationClaim(PendingPresenceHandoff handoff) {
		if (handoff != null) {
			backendPlayerPresenceTracker.releaseDestinationClaim(handoff.playerUuid, handoff.server,
					handoff.conflictSequence);
		}
	}

	protected void retryPendingPresenceHandoffs(long now) {
		List<PendingPresenceHandoff> retry = new ArrayList<>();
		synchronized (pendingPresenceHandoffs) {
			prunePendingPresenceHandoffs(now);
			for (PendingPresenceHandoff handoff : pendingPresenceHandoffs.values()) {
				UUID activeRequestId = backendPlayerPresenceTracker.getPendingSnapshotRequestId(handoff.server, now);
				if (handoff.requestId != null && !handoff.requestId.equals(activeRequestId)) {
					handoff.requestId = null;
				}
				if (handoff.requestId == null) {
					retry.add(handoff);
				}
			}
		}
		for (PendingPresenceHandoff handoff : retry) {
			requestBackendPresenceSnapshot(handoff.server, handoff, now, true);
		}
	}

	protected int getPendingPresenceHandoffCount() {
		synchronized (pendingPresenceHandoffs) {
			return pendingPresenceHandoffs.size();
		}
	}

	protected void scheduleBackendPresenceStartupResync() {
		ScheduledExecutorService scheduler = getScheduler();
		if (method == null || !method.supportsBackendPresence() || scheduler == null) {
			return;
		}
		scheduler.schedule(this::requestBackendPresenceStartupResync,
				PRESENCE_STARTUP_RESYNC_DELAY_SECONDS, TimeUnit.SECONDS);
	}

	protected void requestBackendPresenceStartupResync() {
		if (!enabled || method == null || !method.supportsBackendPresence() || globalMessageProxyHandler == null) {
			return;
		}
		long requestedAt = System.currentTimeMillis();
		int delay = 1;
		for (String server : getAllAvailableServers()) {
			if (!isPresenceServerValid(server, VotingPluginWire.SUB_PRESENCE_RESYNC_REQUEST)) {
				continue;
			}
			globalMessageProxyHandler.sendMessage(server, delay++,
					VotingPluginWire.presenceResyncRequest(server, UUID.randomUUID(), requestedAt));
		}
	}

	private void maintainBackendPresence() {
		if (!enabled || method == null || !method.supportsBackendPresence()) {
			return;
		}
		expireBackendPresence(PRESENCE_BACKEND_TIMEOUT_MILLIS);
		for (String server : getAllAvailableServers()) {
			if (pendingBackendRecoverySnapshots.contains(presenceServerKey(server))) {
				requestBackendPresenceSnapshot(server);
			}
		}
		retryPendingPresenceHandoffs(System.currentTimeMillis());
	}

	private String presenceServerKey(String server) {
		return server == null ? "" : server.trim().toLowerCase(java.util.Locale.ROOT);
	}

	private boolean isPresenceServerValid(String server, String subChannel) {
		// The presence protocol's trust boundary is the configured backend set. The
		// selected transport must only be accessible to backend servers trusted not to
		// impersonate one another.
		if (server == null || server.isBlank() || !isServerValid(server)) {
			debug("Ignored " + subChannel + " presence envelope for an unconfigured server");
			return false;
		}
		return true;
	}

	private boolean isPresenceGenerationValid(UUID backendIncarnationId, long backendStartedAt,
			long presenceTimestamp, String subChannel) {
		if (backendIncarnationId == null || backendStartedAt <= 0L || presenceTimestamp < backendStartedAt) {
			debug("Ignored " + subChannel + " presence envelope with an invalid backend generation");
			return false;
		}
		return true;
	}

	/**
	 * Removes presence owned by backends that have stopped reporting heartbeats.
	 * Scheduling and timeout configuration are intentionally left to dedicated
	 * proxy mode.
	 *
	 * @param timeoutMillis maximum backend silence before expiry
	 * @return expired backend server names
	 */
	public Set<String> expireBackendPresence(long timeoutMillis) {
		if (method == null || !method.supportsBackendPresence()) {
			return Collections.emptySet();
		}
		long now = System.currentTimeMillis();
		Set<String> expired = backendPlayerPresenceTracker.expireBackends(now, timeoutMillis);
		for (String server : expired) {
			discardPendingPresenceHandoffs(server);
			// Keep recovery pending while this generation is unavailable. If the same
			// backend process resumes, its heartbeat can mark it available again and the
			// maintenance task will request a fresh snapshot of players who stayed online.
			pendingBackendRecoverySnapshots.add(presenceServerKey(server));
		}
		synchronized (pendingPresenceHandoffs) {
			prunePendingPresenceHandoffs(now);
		}
		return expired;
	}

	public void login(String playerName, String uuid, String serverName) {
		if (!getConfig().getOnlineMode()) {
			uuid = getUUID(playerName);
		}

		try {
			if (uuid != null && !uuid.isEmpty() && !uuid.equalsIgnoreCase("null")) {
				uuid = UUID.fromString(uuid.trim()).toString();
			}
		} catch (Exception ignored) {
			// ignore
		}

		boolean nameCheckPending = false;
		if (getConfig().getOnlineMode()) {
			nameCheckPending = rememberPlayerName(uuid, playerName);
			addNonVotedPlayer(uuid, playerName);
		}
		if (isPlayerOnlineForVoteRouting(playerName)) {
			if (getConfig().getGlobalDataEnabled()) {
				if (getGlobalDataHandler().isTimeChangedHappened()) {
					getGlobalDataHandler().checkForFinishedTimeChanges();
				}
			}

			checkCachedVotes(serverName);
			retryPendingOnlineBroadcasts(serverName);
			retryPendingTimeBroadcasts(serverName);
			// The name check delivers these once it knows which name to use.
			if (!nameCheckPending) checkOnlineVotes(playerName, uuid, serverName);
			multiProxyHandler.login(uuid, playerName);
		}
	}

	/**
	 * Uses the name from this proxy's own session, or one the shared database confirms.
	 *
	 * @return whether a scheduled check still has to confirm a changed name
	 */
	private boolean rememberPlayerName(String uuid, String reported) {
		if (uuidPlayerNameCache == null || uuid == null) return false;
		UUID id;
		try {
			id = UUID.fromString(uuid);
		} catch (IllegalArgumentException invalid) {
			return false;
		}
		if (!isDedicatedVotingProxyEnabled()) {
			String name = getProperName(uuid, null);
			if (name != null && !name.isEmpty()) {
				String previous = uuidPlayerNameCache.put(id, name);
				if (previous != null && !previous.equalsIgnoreCase(name)) {
					Set<String> replaced = replacedNames.computeIfAbsent(id, key -> ConcurrentHashMap.newKeySet());
					replaced.add(previous.toLowerCase(Locale.ROOT));
					replaced.remove(name.toLowerCase(Locale.ROOT));
				}
			}
			return false;
		}
		// A dedicated proxy has no sessions. A backend's report alone must not rename a player.
		if (reported == null || reported.isEmpty()) return false;
		String known = uuidPlayerNameCache.get(id);
		if (reported.equalsIgnoreCase(known)) {
			unconfirmedNames.remove(id);
			return false;
		}
		if (known != null) unconfirmedNames.put(id, reported);
		if (confirmReportedName(id, reported)) return false;
		return getProxyMySQL() != null && scheduleNameConfirmation(id, reported, 3) && known != null;
	}

	private boolean confirmReportedName(UUID id, String reported) {
		String stored = getProxyMySQL() == null ? null : getProxyMySQL().getUUID(reported);
		if (!id.toString().equalsIgnoreCase(stored)) return false;
		uuidPlayerNameCache.put(id, reported);
		unconfirmedNames.remove(id);
		return true;
	}

	/** The backend saves a new name a few seconds after it reports the login. */
	private boolean scheduleNameConfirmation(UUID id, String reported, int attempts) {
		ScheduledExecutorService scheduler = getScheduler();
		if (scheduler == null) return false;
		try {
			scheduler.schedule(() -> {
				try {
					String latest = unconfirmedNames.get(id);
					if (latest != null && !latest.equals(reported)) return;
					// After the last attempt, queued votes go out under the name they were cast with.
					if (confirmReportedName(id, reported) || attempts <= 1
							|| !scheduleNameConfirmation(id, reported, attempts - 1)) {
						deliverAfterNameCheck(id, reported);
					}
				} catch (RuntimeException failure) {
					warn("Could not check a changed player name: " + failure);
				}
			}, 5, TimeUnit.SECONDS);
			return true;
		} catch (java.util.concurrent.RejectedExecutionException stopping) {
			debug("Player name check skipped while the proxy is stopping");
			return false;
		}
	}

	private synchronized void deliverAfterNameCheck(UUID id, String player) {
		// The scheduler outlives a reload. Queued votes then belong to the new runtime.
		if (runtimeReplacementPrepared || !isPlayerOnlineForVoteRouting(player)) return;
		// The player may have changed servers since the login.
		String server = getCurrentPlayerServerForVoteRouting(player);
		if (server == null) return;
		checkCachedVotes(server);
		checkOnlineVotes(player, id.toString(), server);
	}

	/**
	 * An old name can still resolve through the non-voted cache. Such a vote keeps
	 * counting for the same UUID, but must not bring the old name back.
	 */
	private String replaceOldName(String uuid, String player) {
		if (!getConfig().getOnlineMode() || uuidPlayerNameCache == null || uuid == null) return player;
		UUID id;
		try {
			id = UUID.fromString(uuid);
		} catch (IllegalArgumentException invalid) {
			return player;
		}
		String unconfirmed = unconfirmedNames.get(id);
		if (unconfirmed != null && !confirmReportedName(id, unconfirmed)) return player;
		String known = uuidPlayerNameCache.get(id);
		if (known == null || known.isEmpty() || known.equalsIgnoreCase(player)) return player;
		// This player joined here with this name, even if the database is not updated yet.
		if (isPlayerOnlineForVoteRouting(known)
				|| replacedNames.getOrDefault(id, Set.of()).contains(player.toLowerCase(Locale.ROOT))) return known;
		// The database is newer when a backend stored a name this proxy has not seen.
		String stored = getProxyMySQL() == null ? null : getProxyMySQL().getUUID(player);
		if (uuid.equalsIgnoreCase(stored)) {
			replacedNames.remove(id);
			uuidPlayerNameCache.put(id, player);
			return player;
		}
		return known;
	}

	/** The voter's current name. A queued vote keeps the name it was cast under. */
	private String currentPlayerName(OfflineBungeeVote vote) {
		if (getConfig().getOnlineMode() && uuidPlayerNameCache != null && vote.getUuid() != null) {
			try {
				UUID id = UUID.fromString(vote.getUuid());
				String name = unconfirmedNames.containsKey(id) ? null : uuidPlayerNameCache.get(id);
				if (name != null && !name.isEmpty()) return name;
			} catch (IllegalArgumentException ignored) {
				// Older rows can lack a usable UUID.
			}
		}
		return vote.getPlayerName();
	}

	private void logInfo(String msg) {
		log(msg);
	}

	public abstract void logSevere(String message);

	public void onDisable() {
		onDisable(false);
	}

	/** Full runtime replacement waits for hosted workers; final proxy stop remains non-blocking. */
	public void onDisable(boolean waitForHosted) {
		invalidateDeferredHttpTransportReconciliation();
		if (waitForHosted) {
			prepareForRuntimeReplacement();
		} else {
			boolean liveRetriesSettled;
			try {
				liveRetriesSettled = settleMultiProxyAndLiveVotesForFinalShutdown();
			} catch (RuntimeException failure) {
				liveRetriesSettled = false;
			}
			if (!liveRetriesSettled) {
				logSevere("Unable to durably quarantine live vote retries after bounded final-shutdown persistence attempts; operator reconciliation may be required after restart");
			}
			if (!quarantineInFlightVotePartyProxyCommandForReplacement()) {
				awaitInFlightVotePartyProxyCommand();
				if (!quarantineInFlightVotePartyProxyCommandForReplacement()) {
					logSevere("Unable to durably quarantine an in-flight HTTP vote-party command after the bounded final-shutdown wait; operator reconciliation may be required after restart");
				}
			}
			cancelPreparedHttpTransportChange();
			controlServicesGeneration.incrementAndGet();
			controlLifecycleExecutor.shutdownNow();
			stopControlServices(false);
		}
		completeRuntimeReplacementShutdown();
	}

	/** Settles consumed multi-proxy envelopes together with any live phase fences they own. */
	protected synchronized boolean settleMultiProxyAndLiveVotesForFinalShutdown() {
		for (int attempt = 0; attempt < FINAL_SHUTDOWN_PERSISTENCE_ATTEMPTS; attempt++) {
			for (MultiProxyVoteRetry retry : new ArrayList<>(multiProxyVoteRetries.values())) {
				retry.scheduled = false;
				attemptMultiProxyVote(retry, false);
			}
			Set<UUID> activeForwardedVotes = new LinkedHashSet<>();
			for (UUID voteId : multiProxyVoteRetries.keySet()) {
				if (liveVoteRetries.containsKey(voteId)) activeForwardedVotes.add(voteId);
			}
			boolean liveSettled = settleLiveVoteRetriesForFinalShutdown();
			boolean rejectedRowsSettled = persistDirtyDelayRejections();
			for (UUID voteId : activeForwardedVotes) {
				if (!liveVoteRetries.containsKey(voteId)) {
					MultiProxyVoteRetry retry = multiProxyVoteRetries.get(voteId);
					if (retry != null) {
						if (retry.legacyWithoutSender) {
							multiProxyVoteRetries.remove(voteId);
							continue;
						}
						VoteTimeQueue deferred = findUnprocessedQueuedVote(voteId);
						retry.phase = deferred != null && deferred.isDelayRejected()
								? MultiProxyVoteRetry.Phase.PERSIST_DEFERRED_RECEIPT
								: MultiProxyVoteRetry.Phase.PERSIST_COMPLETION;
						retry.attempts = 0;
						attemptMultiProxyVote(retry, false);
					}
				}
			}
			if (liveSettled && rejectedRowsSettled && multiProxyVoteRetries.isEmpty()) return true;
		}
		// Platform disable callers always continue teardown. A receiver whose vote
		// side effects completed but whose separate tombstone could not be written
		// must therefore be represented by the ordinary durable queue, not retained
		// only by this process's retry map.
		if (!persistDirtyDelayRejections()) return false;
		if (liveVoteRetries.isEmpty() && quarantineCompletedMultiProxyRetriesForShutdown()) return true;
		return liveVoteRetries.isEmpty() && multiProxyVoteRetries.isEmpty();
	}

	/** Existing timed rows can hold a dirty rejection fence without a live retry-map entry. */
	private boolean persistDirtyDelayRejections() {
		VoteCacheHandler cache = getVoteCacheHandler();
		if (cache == null || cache.getTimeChangeQueue() == null) return true;
		boolean stored = true;
		for (VoteTimeQueue queued : new ArrayList<>(cache.getTimeChangeQueue())) {
			if (queued.isDelayRejected() && queued.isDeliveryStateDirty()) {
				stored &= persistTimeVoteDelivery(queued);
			}
		}
		return stored;
	}

	private boolean quarantineCompletedMultiProxyRetriesForShutdown() {
		VoteCacheHandler cache = getVoteCacheHandler();
		for (MultiProxyVoteRetry retry : new ArrayList<>(multiProxyVoteRetries.values())) {
			if (retry.phase != MultiProxyVoteRetry.Phase.PERSIST_COMPLETION
					|| !retainCompletedMultiProxyRetry(cache, retry)) return false;
			multiProxyVoteRetries.remove(retry.voteId);
		}
		return true;
	}

	/** Persists a completed receiver phase without acknowledging until its tombstone succeeds. */
	private boolean retainCompletedMultiProxyRetry(VoteCacheHandler cache, MultiProxyVoteRetry retry) {
		if (retry.voteId == null) return false;
		for (VoteTimeQueue queued : cache.getTimeChangeQueue()) {
			if (!retry.voteId.equals(queued.getVoteId())) continue;
			// An unprocessed row owns deferred vote effects. Do not convert it into a
			// completion fence: its origin is persisted by PERSIST_DEFERRED_RECEIPT.
			if (!queued.isProcessed()) return false;
			queued.setProcessed(true);
			queued.setCanonicalOccurrenceTime(retry.canonicalOccurrenceTime);
			queued.setRealVote(retry.realVote);
			queued.setMultiProxyOrigin(retry.origin);
			if (retry.delayValidationKnown) queued.setDelayValidated(retry.delayValidated);
			queued.setMultiProxyCompletionPending(true);
			queued.setDeliveryStateDirty(true);
			return cache.updateTimeVote(queued);
		}
		VoteTimeQueue quarantine = new VoteTimeQueue(retry.voteId, retry.player, retry.service,
				retry.queueTime == 0L ? System.currentTimeMillis() : retry.queueTime, false,
				Collections.emptySet(), Collections.emptySet(), retry.totals == null ? "" : retry.totals.toString(), true,
				retry.uuid);
		quarantine.setCanonicalOccurrenceTime(retry.canonicalOccurrenceTime);
		quarantine.setRealVote(retry.realVote);
		quarantine.setMultiProxyOrigin(retry.origin);
		if (retry.delayValidationKnown) quarantine.setDelayValidated(retry.delayValidated);
		quarantine.setMultiProxyCompletionPending(true);
		return cache.addTimeVoteToCache(quarantine);
	}

	/** Moves every in-memory live retry into the ordinary durable vote outbox before final teardown. */
	protected synchronized boolean settleLiveVoteRetriesForFinalShutdown() {
		if (liveVoteRetries.isEmpty()) return true;
		VoteCacheHandler cache = getVoteCacheHandler();
		boolean retained = true;
		for (LiveVoteRetryState retry : liveVoteRetries.values()) {
			if (retry.queuedVote != null) {
				Queue<VoteTimeQueue> queuedVotes = cache.getTimeChangeQueue();
				if (queuedVotes == null || !queuedVotes.contains(retry.queuedVote)) {
					retained &= cache.addTimeVoteToCache(retry.queuedVote);
				}
			}
			Set<OfflineBungeeVote> onlineStates = Collections.newSetFromMap(new java.util.IdentityHashMap<>());
			if (retry.rewardJournalOwner != null) onlineStates.add(retry.rewardJournalOwner);
			if (retry.standaloneBroadcastState != null) onlineStates.add(retry.standaloneBroadcastState);
			if (retry.pendingOnlineRewardState != null) onlineStates.add(retry.pendingOnlineRewardState);
			for (OfflineBungeeVote state : onlineStates) {
				retained &= cache.retainOnlineVoteForPersistenceRetry(state.getUuid(), state);
			}
			for (Map.Entry<String, OfflineBungeeVote> entry : retry.rewardStates.entrySet()) {
				String server = entry.getKey();
				for (String configured : getAllConfiguredServers()) {
					if (configured.equalsIgnoreCase(server)) {
						server = configured;
						break;
					}
				}
				retained &= cache.retainServerVoteForPersistenceRetry(server, entry.getValue());
			}
		}
		for (int attempt = 0; attempt < FINAL_SHUTDOWN_PERSISTENCE_ATTEMPTS; attempt++) {
			if (!retained || !cache.retryPendingVotePersistence()) continue;
			for (Map.Entry<UUID, LiveVoteRetryState> entry : new ArrayList<>(liveVoteRetries.entrySet())) {
				LiveVoteRetryState retry = entry.getValue();
				QueuedVoteResult result = vote(retry.player, retry.service, retry.realVote, false, retry.time,
						retry.totals, retry.uuid, retry.queuedVote, entry.getKey());
				if (result == QueuedVoteResult.TERMINAL) liveVoteRetries.remove(entry.getKey());
			}
			if (liveVoteRetries.isEmpty()) return true;
		}
		return false;
	}

	/** Fail-closed gate that must complete before a replacement proxy runtime is created. */
	public synchronized void prepareForRuntimeReplacement() {
		if (pluginMessageDispatcher.hasPendingEffects())
			throw new IllegalStateException("Queued plugin-message controls must settle before proxy runtime replacement");
		// Live retry markers fence side effects (including vote-party and totals) that
		// have already run but whose durable outbox write has not. They are owned by
		// this runtime only, so replacing it would let the scheduled listener retry
		// start with an empty map and reapply those effects. Keep this runtime alive
		// until the retry settles instead of dropping or replaying an uncertain vote.
		if (!persistDirtyDelayRejections() || !liveVoteRetries.isEmpty() || !multiProxyVoteRetries.isEmpty()) {
			throw new IllegalStateException(
					"Live vote retries or forwarded multi-proxy vote retries must settle before proxy runtime replacement");
		}
		if (!quarantineInFlightVotePartyProxyCommandForReplacement()) {
			throw new IllegalStateException("In-flight vote-party command must be durably quarantined before proxy runtime replacement");
		}
		synchronized (controlLifecycleLock) {
			ControlConnector connector = controlConnector;
			if (connector != null && !connector.reserveRuntimeReplacement()) {
				throw new IllegalStateException("Control result must be acknowledged before proxy runtime replacement");
			}
			// Only now, so that a refused replacement keeps an already queued Control restart.
			controlServicesGeneration.incrementAndGet();
			controlLifecycleExecutor.shutdown();
			stopControlServicesLocked(true);
		}
		runtimeReplacementPrepared = true;
	}

	/** Best-effort remainder of runtime teardown after the Control overlap gate has succeeded. */
	public void completeRuntimeReplacementShutdown() {
		synchronized (this) {
			enabled = false;
			pluginMessageStopped = true;
            for (int attempt = 0; attempt < FINAL_SHUTDOWN_PERSISTENCE_ATTEMPTS && !pluginPartyOutcomes.isEmpty(); attempt++)
                flushPluginPartyOutcomes();
            if (!pluginPartyOutcomes.isEmpty())
                logSevere("Plugin-message vote-party outcomes remain durably fenced after shutdown persistence failed");
			if (pluginMessageDispatcher.hasPendingEffects())
				logSevere("Stopping queued plugin-message controls; committed vote and vote-party owners remain in their journals");
			pluginMessageDispatcher.close();
		}
		cancelCommunicationTests("Proxy runtime stopped before the backend replied");
		runCleanup("vote cache", () -> {
			VoteCacheHandler cache = getVoteCacheHandler();
			if (cache != null) cache.saveVoteCache();
		});
		runCleanup("proxy MySQL messenger", () -> {
			if (getProxyMysqlMessenger() != null) getProxyMysqlMessenger().shutdown();
		});
		runCleanup("proxy MySQL", () -> {
			if (getProxyMySQL() != null) getProxyMySQL().shutdown();
		});
		runCleanup("multi-proxy handler", () -> {
			if (multiProxyHandler != null) multiProxyHandler.close();
		});
		runCleanup("socket listener", () -> {
			if (socketHandler != null) socketHandler.closeConnection();
		});
		runCleanup("socket clients", this::closeSocketClients);
		runCleanup("HTTP transport", this::closeHttpTransport);
		runCleanup("Redis subscriber", () -> {
			if (redisHandler != null) redisHandler.close();
		});
		runCleanup("Redis publisher", () -> {
			JedisPool pool = redisPublisherPool;
			try {
				if (pool != null) pool.close();
			} finally {
				if (redisPublisherPool == pool) redisPublisherPool = null;
			}
		});
		runCleanup("MQTT transport", () -> {
			if (mqttHandler != null) mqttHandler.disconnect();
		});
		runCleanup("time checker", () -> bungeeTimeChecker.shutdown());
		runCleanup("global data", () -> {
			if (getGlobalDataHandler() != null) getGlobalDataHandler().shutdown();
		});
	}

	private void runCleanup(String service, CleanupAction cleanup) {
		try {
			cleanup.run();
		} catch (Exception failure) {
			logSevere("Unable to stop " + service + "; remaining proxy cleanup will continue");
			debug("Proxy cleanup failure for " + service + ": " + failure.getClass().getName()
					+ (failure.getMessage() == null ? "" : ": " + failure.getMessage()));
		}
	}

	@FunctionalInterface
	private interface CleanupAction { void run() throws Exception; }

	public void onPluginMessageReceived(DataInputStream in) {
		onPluginMessageReceived(in, null);
	}

	/** Receives a plugin message bound to the backend server connection that sent it. */
	public void onPluginMessageReceived(DataInputStream in, String sourceServer) {
		runAsync(() -> {
			try {
				final String headerSub;
				if (getConfig().getPluginMessageEncryption() && encryptionHandler != null) {
					headerSub = encryptionHandler.decrypt(in.readUTF());
				} else {
					headerSub = in.readUTF();
				}

				int size = in.readInt(); // sanity only

				if (getConfig().getDebug()) {
					debug("Received plugin message header=" + headerSub + " size=" + size);
				}

				String payload = "";
				if (size > 0) {
					if (getConfig().getPluginMessageEncryption() && encryptionHandler != null) {
						payload = encryptionHandler.decrypt(in.readUTF());
					} else {
						payload = in.readUTF();
					}
				}

				JsonEnvelope envelope = JsonEnvelopeCodec.decode(payload);

				if (!headerSub.equalsIgnoreCase(envelope.getSubChannel())) {
					if (getConfig().getDebug()) {
						warn("PluginMessage subChannel mismatch: header=" + headerSub + " env="
								+ envelope.getSubChannel());
					}
					return;
				}

				JsonEnvelope decrypted = decryptCommunicationEnvelope(envelope);
				if (decrypted == null) return;
				if (VotingPluginWire.SUB_CONTROL_ENROLLMENT_REQUEST.equals(decrypted.getSubChannel())) {
					handleControlEnrollmentRequest(sourceServer, decrypted);
					return;
				}

				dispatchDecryptedGlobalMessage(decrypted);
			} catch (Exception e) {
				e.printStackTrace();
			}
		});
	}

	protected void registerControlEnrollmentListener(GlobalMessageProxyHandler handler) {
		handler.addListener(new GlobalMessageListener(VotingPluginWire.SUB_CONTROL_ENROLLMENT_REQUEST) {
			@Override
			public void onReceive(JsonEnvelope message) {
				if (method == BungeeMethod.PLUGINMESSAGING || method == BungeeMethod.HTTP) return;
				VotingPluginWire.ControlEnrollmentRequest request =
						VotingPluginWire.readControlEnrollmentRequest(message);
				String sourceServer = message.getFields().getOrDefault(VotingPluginWire.K_SERVER, "");
				if (!request.valid || !request.nodeId.equals(sourceServer)
						|| !isPresenceServerValid(sourceServer,
								VotingPluginWire.SUB_CONTROL_ENROLLMENT_REQUEST)) return;
				handleUnboundControlEnrollmentRequest(sourceServer, message, request);
			}
		});
	}

	private void handleUnboundControlEnrollmentRequest(String sourceServer, JsonEnvelope envelope,
			VotingPluginWire.ControlEnrollmentRequest request) {
		if (!verifyControlEnrollmentAuthenticator(request)) return;
		if (request.verifier.isEmpty()) {
			if (!allowControlEnrollmentAttempt(sourceServer)) return;
			requestControlEnrollmentChallenge(sourceServer, request);
			return;
		}
		AtomicBoolean accepted = new AtomicBoolean();
		long now = System.nanoTime();
		controlEnrollmentChallenges.compute(sourceServer, (ignored, pending) -> {
			if (pending == null || pending.expiresAtNanos <= now) return null;
			if (pending.requestId.equals(request.requestId) && pending.endpoint.equals(request.endpoint)
					&& pending.challenge.equals(request.challenge)) {
				accepted.set(true);
				return null;
			}
			return pending;
		});
		if (!accepted.get()) {
			if (allowControlEnrollmentAttempt(sourceServer)) requestControlEnrollmentChallenge(sourceServer, request);
			return;
		}
		installControlEnrollmentRequest(sourceServer, request);
	}

	private boolean verifyControlEnrollmentAuthenticator(VotingPluginWire.ControlEnrollmentRequest request) {
		try {
			ControlEnrollmentAuthenticator authenticator = controlEnrollmentAuthenticator;
			if (authenticator == null) {
				authenticator = ControlEnrollmentAuthenticator.load(
						getDataFolderPlugin().toPath().resolve("secretkey.key"));
				controlEnrollmentAuthenticator = authenticator;
			}
			return authenticator.verifiesRequest(request.authenticator, request.nodeId, request.requestId, request.endpoint,
					request.verifier, request.challenge);
		} catch (IOException unavailable) {
			debug("[Control] shared enrollment key is unavailable");
			return false;
		}
	}

	protected void handleControlEnrollmentRequest(String sourceServer, JsonEnvelope envelope) {
		VotingPluginWire.ControlEnrollmentRequest request = VotingPluginWire.readControlEnrollmentRequest(envelope);
		if (!request.valid || sourceServer == null || sourceServer.isBlank()) return;
		if (!sourceServer.equals(request.nodeId)) {
			sendControlEnrollmentResult(sourceServer, request.requestId, false);
			return;
		}
		if (!allowControlEnrollmentAttempt(sourceServer)) return;
		installControlEnrollmentRequest(sourceServer, request);
	}

	private boolean allowControlEnrollmentAttempt(String sourceServer) {
		long now = System.nanoTime();
		AtomicBoolean allowed = new AtomicBoolean();
		controlEnrollmentNextAllowed.compute(sourceServer, (ignored, nextAllowed) -> {
			if (nextAllowed == null || now >= nextAllowed) {
				allowed.set(true);
				return now + CONTROL_ENROLLMENT_MIN_INTERVAL_NANOS;
			}
			return nextAllowed;
		});
		return allowed.get();
	}

	private void requestControlEnrollmentChallenge(String sourceServer,
			VotingPluginWire.ControlEnrollmentRequest request) {
		proveControlEnrollmentRoute(sourceServer, request.endpoint).whenComplete((proved, failure) -> {
			if (failure != null || !Boolean.TRUE.equals(proved)) {
				sendControlEnrollmentResult(sourceServer, request.requestId, false);
				return;
			}
			sendControlEnrollmentChallenge(sourceServer, request);
		});
	}

	protected CompletableFuture<Boolean> proveControlEnrollmentRoute(String sourceServer, String endpoint) {
		HostedControlManager manager = hostedControlManager;
		return manager == null ? CompletableFuture.completedFuture(false)
				: manager.installNodeVerifier(sourceServer, "", endpoint);
	}

	private void sendControlEnrollmentChallenge(String sourceServer,
			VotingPluginWire.ControlEnrollmentRequest request) {
		long now = System.nanoTime();
		ControlEnrollmentChallenge challenge = controlEnrollmentChallenges.compute(sourceServer, (ignored, current) -> {
			if (current != null && current.expiresAtNanos > now && current.requestId.equals(request.requestId)
					&& current.endpoint.equals(request.endpoint)) return current;
			return new ControlEnrollmentChallenge(request.requestId, request.endpoint, UUID.randomUUID().toString(),
					now + CONTROL_ENROLLMENT_CHALLENGE_TTL_NANOS);
		});
		sendControlEnrollmentResult(sourceServer, request.requestId, false, challenge.challenge);
	}

	protected void installControlEnrollmentRequest(String sourceServer,
			VotingPluginWire.ControlEnrollmentRequest request) {
		HostedControlManager manager = hostedControlManager;
		if (manager == null) {
			sendControlEnrollmentResult(sourceServer, request.requestId, false);
			return;
		}
		manager.installNodeVerifier(sourceServer, request.verifier, request.endpoint).whenComplete((installed, failure) -> {
			boolean success = failure == null && Boolean.TRUE.equals(installed);
			sendControlEnrollmentResult(sourceServer, request.requestId, success);
			if (success) log("[Control] automatically enrolled backend node " + sourceServer);
		});
	}

	protected void sendControlEnrollmentResult(String server, UUID requestId, boolean success) {
		sendControlEnrollmentResult(server, requestId, success, "");
	}

	protected void sendControlEnrollmentResult(String server, UUID requestId, boolean success, String challenge) {
		GlobalMessageProxyHandler handler = globalMessageProxyHandler;
		JsonEnvelope result = createControlEnrollmentResult(server, requestId, success, challenge);
		if (handler != null && result != null) handler.sendMessage(server, 0, result);
	}

	protected JsonEnvelope createControlEnrollmentResult(String server, UUID requestId, boolean success,
			String challenge) {
		String proof = "";
		if (method != BungeeMethod.PLUGINMESSAGING && method != BungeeMethod.HTTP) {
			try {
				ControlEnrollmentAuthenticator authenticator = controlEnrollmentAuthenticator;
				if (authenticator == null) {
					authenticator = ControlEnrollmentAuthenticator.load(
							getDataFolderPlugin().toPath().resolve("secretkey.key"));
					controlEnrollmentAuthenticator = authenticator;
				}
				proof = authenticator.signResult(server, requestId, success, challenge);
			} catch (IOException unavailable) {
				debug("[Control] shared enrollment key is unavailable");
				return null;
			}
		}
		return VotingPluginWire.controlEnrollmentResult(server, requestId, success, challenge, proof);
	}

	private UUID parseUUIDFromString(String uuidAsString) {
		String[] parts = { "0x" + uuidAsString.substring(0, 8), "0x" + uuidAsString.substring(8, 12),
				"0x" + uuidAsString.substring(12, 16), "0x" + uuidAsString.substring(16, 20),
				"0x" + uuidAsString.substring(20, 32) };

		long mostSigBits = Long.decode(parts[0]).longValue();
		mostSigBits <<= 16;
		mostSigBits |= Long.decode(parts[1]).longValue();
		mostSigBits <<= 16;
		mostSigBits |= Long.decode(parts[2]).longValue();

		long leastSigBits = Long.decode(parts[3]).longValue();
		leastSigBits <<= 48;
		leastSigBits |= Long.decode(parts[4]).longValue();

		return new UUID(mostSigBits, leastSigBits);
	}

	public synchronized void processQueue() {
		processQueue(false);
	}

	private synchronized void processQueue(boolean rejectionOnly) {
		java.util.Queue<VoteTimeQueue> timeChangeQueue = getVoteCacheHandler().getTimeChangeQueue();
		// Work from a bounded snapshot so an already-processed ACK outbox can remain
		// durable without monopolizing the head of the rollover queue.
		for (VoteTimeQueue vote : new ArrayList<>(timeChangeQueue)) {
			if (rejectionOnly && !vote.isDelayRejected()) continue;
			if (!timeChangeQueue.contains(vote)) continue;
			if (vote.isDelayRejected()) {
				if (!finishRejectedQueueRow(vote)) scheduleTimeVoteRetry(true);
				continue;
			}
			if (vote.isMultiProxyCompletionPending()) {
				if (!getVoteCacheHandler().hasMultiProxyVoteCompletion(vote.getVoteId())
						&& !getVoteCacheHandler().markMultiProxyVoteCompletedDurably(vote.getVoteId())) {
					scheduleTimeVoteRetry(rejectionOnly);
					return;
				}
				acknowledgeCompletedMultiProxyVote(vote.getVoteId(), vote.getMultiProxyOrigin());
				if (!getVoteCacheHandler().removeTimeVote(vote)) {
					scheduleTimeVoteRetry(rejectionOnly);
					return;
				}
				continue;
			}
			if (!vote.isProcessed() && getVoteCacheHandler().hasTimeVoteCompletion(vote)) {
				vote.setProcessed(true);
				vote.setDeliveryStateDirty(true);
			}
			if (vote.isProcessed() && vote.hasPendingHttpBroadcastDeliveryIds()) {
				// The reward/totals work is already complete. Only retry the durable
				// standalone broadcasts; removing this row would lose their stable IDs.
				retryPendingTimeBroadcasts();
				if (vote.hasPendingHttpBroadcastDeliveryIds()) {
					scheduleTimeVoteRetry(rejectionOnly);
					continue;
				}
			}
			if (vote.isProcessed() && vote.isDeliveryStateDirty() && !persistTimeVoteDelivery(vote)) {
				scheduleTimeVoteRetry(rejectionOnly);
				return;
			}
			if (vote.isProcessed() && vote.isMultiProxyForwardingRequired()
					&& !vote.isMultiProxyForwardingHandled()) {
				if (!retryDurableMultiProxyOutbox(vote)) {
					scheduleTimeVoteRetry(rejectionOnly);
					continue;
				}
			}
			// A direct listener retry can still be queued after its ACK outbox completes.
			// Keep that in-memory fence until the listener consumes it; queued-vote
			// processing removes its own fence in vote() when no listener retry exists.
			if (vote.isProcessed() && !vote.isMultiProxyForwardingRequired()) {
				liveVoteRetries.remove(vote.getVoteId());
			}
			if (!vote.isProcessed()) {
				String[] forwardedTotals = decodeForwardedQueueTotals(vote.getTotals());
				boolean queuedRealVote = vote.isRealVote();
				// Existing NUL-prefixed emergency rows predate the explicit realVote
				// column. Decode them once for compatibility, while new rows preserve
				// PostgreSQL-safe plain totals.
				if (vote.getTotals() != null && vote.getTotals().startsWith(FORWARDED_QUEUE_TOTALS_PREFIX)) {
					queuedRealVote = Boolean.parseBoolean(forwardedTotals[0]);
					vote.setTotals(forwardedTotals[1]);
					vote.setRealVote(queuedRealVote);
					vote.setDeliveryStateDirty(true);
				}
                VoteTotalsSnapshot queuedTotals = !VoteOccurrenceMetadata.hasPayload(forwardedTotals[1]) ? null
						: VoteTotalsSnapshot.parseStorage(forwardedTotals[1]);
				QueuedVoteResult result = replayQueuedVote(vote, queuedTotals, queuedRealVote);
				if (vote.isDelayRejected()) {
					if (result == QueuedVoteResult.TERMINAL) {
						if (!finishRejectedQueueRow(vote)) scheduleTimeVoteRetry(true);
					} else {
						scheduleTimeVoteRetry(true);
					}
					continue;
				}
				if (result == QueuedVoteResult.RETRY || result == QueuedVoteResult.RETRY_NONBLOCKING) {
					scheduleTimeVoteRetry(rejectionOnly);
					if (result == QueuedVoteResult.RETRY_NONBLOCKING) continue;
					return;
				}
				if ((result == QueuedVoteResult.SUCCESS || result == QueuedVoteResult.TERMINAL)
						&& !vote.getMultiProxyOrigin().isBlank()) {
					if (!getVoteCacheHandler().markMultiProxyVoteCompletedDurably(vote.getVoteId())) {
						scheduleTimeVoteRetry(rejectionOnly);
						return;
					}
					acknowledgeCompletedMultiProxyVote(vote.getVoteId(), vote.getMultiProxyOrigin());
				}
				if (result == QueuedVoteResult.TERMINAL) {
					warn("Removing terminal rollover vote " + vote.getVoteId() + " for " + vote.getName() + "/"
							+ ServiceSiteValidator.sanitizeForLog(vote.getService()));
				}
				if (!getVoteCacheHandler().getTimeChangeQueue().contains(vote)) {
					getVoteCacheHandler().clearTimeVoteCompletion(vote);
					continue;
				}
			}
			if (!getVoteCacheHandler().removeTimeVote(vote)) {
				scheduleTimeVoteRetry(rejectionOnly);
				return;
			}
			getVoteCacheHandler().clearTimeVoteCompletion(vote);
		}
	}

	private void scheduleTimeVoteRetry() {
		scheduleTimeVoteRetry(5);
	}

	private void scheduleTimeVoteRetry(boolean rejectionOnly) {
		scheduleTimeVoteRetry(5, rejectionOnly);
	}

	/**
	 * Schedules durable queued-vote replay independently of global-data rollover.
	 * Listener votes handed off during proxy lifecycle changes use this path.
	 */
	public synchronized boolean scheduleQueuedVoteReplay() {
		VoteCacheHandler cache = getVoteCacheHandler();
		if (cache == null || cache.getTimeChangeQueue() == null || cache.getTimeChangeQueue().isEmpty()) return true;
		return scheduleTimeVoteRetry(0);
	}

	private boolean scheduleTimeVoteRetry(long delaySeconds) {
		return scheduleTimeVoteRetry(delaySeconds, false);
	}

	private boolean scheduleTimeVoteRetry(long delaySeconds, boolean rejectionOnly) {
		if (rejectionOnly ? delayRejectionRetryScheduled : timeVoteRetryScheduled) return true;
		if (getScheduler() == null) return false;
		if (rejectionOnly) delayRejectionRetryScheduled = true;
		else timeVoteRetryScheduled = true;
		try {
			getScheduler().schedule(() -> {
				synchronized (VotingPluginProxy.this) {
					if (rejectionOnly) delayRejectionRetryScheduled = false;
					else timeVoteRetryScheduled = false;
				}
				if (rejectionOnly) processQueue(true);
				else processQueue();
			}, delaySeconds, TimeUnit.SECONDS);
			return true;
		} catch (RuntimeException e) {
			if (rejectionOnly) delayRejectionRetryScheduled = false;
			else timeVoteRetryScheduled = false;
			debug("Unable to schedule rollover vote retry: " + e.getMessage());
			return false;
		}
	}

	public void reload() {
		reloadRuntime(true);
	}

	/** Applies a Control-originated configuration reload without stopping its connector or hosted service. */
	public void reloadFromControl() {
		reloadRuntime(false);
	}

	private void reloadRuntime(boolean restartControlServices) {
		// A manual reload supersedes any nested deferred reload scheduled by an old
		// runtime. The generation check prevents that task from rebuilding after
		// shutdown or racing this explicit replacement.
		invalidateDeferredHttpTransportReconciliation();
		BungeeMethod configuredMethod = BungeeMethod.getByName(getConfig().getBungeeMethod());
		if (configuredMethod == null) configuredMethod = BungeeMethod.PLUGINMESSAGING;
		SharedTransportEnvelopeAuthenticator replacementAuthenticator = createSharedTransportAuthenticator(
				configuredMethod);
		TransportEnvelopeEncryption replacementEncryption = createCommunicationEncryption();
		Map<String, ProxyOriginEnvelopeSignature> replacementOriginSigners = createProxyOriginSigners(configuredMethod);
		synchronized (this) {
			if (method == BungeeMethod.PLUGINMESSAGING && configuredMethod != method
					&& pluginMessageDispatcher.hasPendingEffects())
				throw new IllegalStateException("Queued plugin-message controls must settle before changing transport");
			BungeeMethod replacementMethod = retainHttpForPendingDeliveries(configuredMethod);
			installTransportSecurity(replacementAuthenticator, replacementEncryption, replacementOriginSigners);
			method = replacementMethod;
		}
		sharedTransportAuthenticationFailureLogged.set(false);
		sharedTransportCompatibilityWarningLogged.set(false);
		warnIfSharedTransportCompatibilityMode(replacementAuthenticator);
		scheduleDeferredHttpTransportReconciliation();
		warnUnsupportedDedicatedVotingProxyMode();
		if (method == BungeeMethod.SOCKETS) {
			rebuildSocketClients();
		}

		setCurrentVotePartyVotesRequired(
				getConfig().getVotePartyVotesRequired() + getVoteCacheVotePartyIncreaseVotesRequired());
		if (!restartControlServices && multiProxyHandler != null) {
			multiProxyHandler.refreshTransportSecurity(replacementAuthenticator);
		}
		if (restartControlServices) {
			loadMultiProxySupport();
			restartControlServicesAsync();
		}
	}

	private TransportEnvelopeEncryption createCommunicationEncryption() {
		try {
			return TransportEnvelopeEncryption.load(getDataFolderPlugin().toPath().resolve("secretkey.key"),
					TransportEnvelopeEncryption.Domain.PROXY_BACKEND, getConfig().getCommunicationEncryption());
		} catch (IOException failure) {
			throw new IllegalStateException("Proxy communication encryption initialization failed", failure);
		}
	}

	/** Capture optional per-target proxy-only keys before replacing active transport security. */
	private Map<String, ProxyOriginEnvelopeSignature> createProxyOriginSigners(BungeeMethod selected) {
		if (selected != BungeeMethod.MYSQL && selected != BungeeMethod.REDIS && selected != BungeeMethod.MQTT) return Map.of();
		Map<String, ProxyOriginEnvelopeSignature> result = new HashMap<>();
		Collection<String> servers = getConfig().getSpigotServers();
		if (servers == null) return Map.of();
		for (String server : servers) {
			Map<String, Object> entry = getConfig().getSpigotServerConfiguration(server);
			if (entry == null || !entry.containsKey("ProxySigningKeyFile")) continue;
			ProxyOriginEnvelopeSignature.validateIdentities(getConfig().getProxyServerName(), server);
			Object setting = entry.get("ProxySigningKeyFile");
			if (!(setting instanceof String value) || value.isBlank())
				throw new IllegalArgumentException("Invalid ProxySigningKeyFile setting");
			Path root = getDataFolderPlugin().toPath().toAbsolutePath().normalize();
			Path path = root.resolve(value).normalize();
			if (!path.startsWith(root)) throw new IllegalArgumentException("Proxy signing key outside data directory");
			try { result.put(server, ProxyOriginEnvelopeSignature.loadSigner(path)); }
			catch (IOException unavailable) { throw new IllegalStateException("Proxy origin signing key unavailable"); }
		}
		requireProxyOriginIngressPolicy(result);
		return Map.copyOf(result);
	}

	private boolean usesSharedMultiProxyIngress() {
		return getConfig().getMultiProxySupport();
	}

	private void requireProxyOriginIngressPolicy(Map<String, ProxyOriginEnvelopeSignature> signers) {
		if (signers.isEmpty()) return;
		requireProxyPrivateVoteCacheForSigning();
		synchronized (transportSecurityLock) {
			if (sharedMultiProxyIngressSeen || usesSharedMultiProxyIngress())
				throw new IllegalStateException("Proxy origin signing cannot use shared-key multi-proxy ingress");
		}
	}

	private void requireProxyPrivateVoteCacheForSigning() {
		// A shared SQL row can be copied to a different target or resurrected
		// after consumption. A signature over its fields cannot prove ownership.
		// Check the actual immutable cache mode as well as prospective settings:
		// a soft configuration edit does not replace an existing SQL owner.
		VoteCacheHandler cache = voteCacheHandler;
		if (getConfig().getVoteCacheUseMySQL() || cache != null && cache.usesMySQLStorage())
			throw new IllegalStateException("Proxy origin signing requires proxy-private vote cache storage");
	}

	private static JsonEnvelope localAdmissionRecord(UUID id, String player, String uuid, String service,
			long time, boolean real, boolean onlineKnown, boolean online, boolean delayKnown, boolean delay,
			VoteTotalsSnapshot totals) {
		VoteTotalsSnapshot values = VoteTotalsSnapshot.parseStorage(totals.toStorageString());
		values.setLocalProxyOrigin(false);
		return JsonEnvelope.builder("ProxyLocalAdmissionV1").put("id", id == null ? "" : id.toString())
				.put("player", player == null ? "" : player).put("uuid", uuid == null ? "" : uuid)
				.put("service", service == null ? "" : service).put("time", time).put("real", real)
				.put("onlineKnown", onlineKnown).put("online", online)
				// Storage normalizes unknown/unvalidated into explicit false; neither authorizes bypass.
				.put("delay", delayKnown && delay).put("totals", values.toStorageString()).build();
	}

	private void stampLocalOriginTotals(UUID id, String player, String uuid, String service, long time,
			boolean real, boolean onlineKnown, boolean online, boolean delayKnown, boolean delay,
			VoteTotalsSnapshot totals, boolean locallyAdmitted) {
		totals.setLocalProxyOrigin(false);
		if (!locallyAdmitted) return;
		synchronized (transportSecurityLock) {
			// One captured proxy-only key attests local origin for this proxy. Its
			// configured target name is an identifier, never a path to load from data.
			var issuer = proxyOriginSigners.entrySet().stream().sorted(Map.Entry.comparingByKey()).findFirst();
			if (issuer.isEmpty()) return;
			var entry = issuer.get();
			String proof = entry.getValue().admissionProof(localAdmissionRecord(id, player, uuid, service, time,
					real, onlineKnown, online, delayKnown, delay, totals), activeProxyName(), entry.getKey());
			totals.setLocalProxyOrigin(true);
			totals.setLocalOriginProof(Base64.getUrlEncoder().withoutPadding()
					.encodeToString(entry.getKey().getBytes(StandardCharsets.UTF_8)) + "." + proof);
		}
	}

	private boolean hasLocalOriginProof(UUID id, String player, String uuid, String service, long time,
			boolean real, boolean onlineKnown, boolean online, boolean delayKnown, boolean delay,
			VoteTotalsSnapshot totals) {
		if (id == null || !totals.isLocalProxyOrigin()) return false;
		String proof = totals.getLocalOriginProof();
		int separator = proof.indexOf('.');
		if (separator <= 0 || proof.length() > 1024) return false;
		try {
			String issuer = new String(Base64.getUrlDecoder().decode(proof.substring(0, separator)), StandardCharsets.UTF_8);
			synchronized (transportSecurityLock) {
				ProxyOriginEnvelopeSignature authority = proxyOriginSigners.get(issuer);
				return authority != null && authority.acceptsAdmissionProof(localAdmissionRecord(id, player, uuid, service,
						time, real, onlineKnown, online, delayKnown, delay, totals), activeProxyName(), issuer,
						proof.substring(separator + 1));
			}
		} catch (IllegalArgumentException invalid) { return false; }
	}

	private boolean hasLocalOriginProof(VoteTimeQueue vote) {
		return hasLocalOriginProof(vote.getVoteId(), vote.getName(), vote.getUuid(), vote.getService(), vote.getTime(),
				vote.isRealVote(), vote.isWasOnlineKnown(), vote.isWasOnline(), vote.isDelayValidationKnown(),
				vote.isDelayValidated(), VoteTotalsSnapshot.parseStorage(vote.getTotals()));
	}

	/** Check plaintext and stored admission evidence under the same lock as signing. */
	private void requireProxyOriginVoteAuthority(String server, JsonEnvelope envelope) {
		if (!proxyOriginSigners.containsKey(server)
				|| !(VotingPluginWire.SUB_VOTE.equals(envelope.getSubChannel())
						|| VotingPluginWire.SUB_VOTE_ONLINE.equals(envelope.getSubChannel()))) return;
		requireProxyPrivateVoteCacheForSigning();
		var vote = VotingPluginWire.readVote(envelope);
		if (!hasLocalOriginProof(vote.voteId, vote.player, vote.uuid, vote.service, vote.time, vote.realVote,
				vote.wasOnlineKnown, vote.wasOnline, vote.delayValidationKnown, vote.delayValidated,
				VoteTotalsSnapshot.parseStorage(vote.totals)))
			throw new IllegalStateException("Retained vote lacks local proxy admission provenance");
	}

	private JsonEnvelope signProxyOrigin(JsonEnvelope envelope, ProxyOriginEnvelopeSignature.Domain domain, String server) {
		synchronized (transportSecurityLock) {
			requireProxyOriginVoteAuthority(server, envelope);
			// Admission evidence belongs to trusted recovery, not the peer wire.
			VoteTotalsSnapshot stored = VoteTotalsSnapshot.parseStorage(envelope.getFields().get(VotingPluginWire.K_TOTALS));
			if (stored.isLocalProxyOrigin()) {
				stored.setLocalProxyOrigin(false);
				Map<String, String> fields = new HashMap<>(envelope.getFields());
				fields.put(VotingPluginWire.K_TOTALS, stored.toStorageString());
				envelope = new JsonEnvelope(envelope.getSubChannel(), envelope.getSchema(), fields);
			}
			JsonEnvelope prepared = encryptCommunicationEnvelope(envelope);
			if (domain == ProxyOriginEnvelopeSignature.Domain.REDIS)
				prepared = VotingPluginWire.withRedisDeliveryId(prepared);
			ProxyOriginEnvelopeSignature signer = proxyOriginSigners.get(server);
			return signer == null ? prepared : signer.sign(prepared, domain, activeProxyName(), server);
		}
	}

	// Called under transportSecurityLock. Unsigned transports retain their existing naming policy.
	private String activeProxyName() {
		return installedProxyName == null ? getConfig().getProxyServerName() : installedProxyName;
	}

	// Never retire an admission issuer while its proof can still be needed by another target.
	// Check queues outside the transport lock to preserve the cache -> transport lock order.
	private synchronized void checkSignerReplacement(Map<String, ProxyOriginEnvelopeSignature> next, String name) {
		for (String server : next.keySet()) ProxyOriginEnvelopeSignature.validateIdentities(name, server);
		synchronized (transportSecurityLock) {
			if (proxyOriginSigners.isEmpty()) return;
			if (java.util.Objects.equals(activeProxyName(), name) && proxyOriginSigners.entrySet().stream()
					.allMatch(entry -> entry.getValue().sameSigningKey(next.get(entry.getKey())))) return;
		}
		VoteCacheHandler cache = getVoteCacheHandler();
		if (!liveVoteRetries.isEmpty() || !multiProxyVoteRetries.isEmpty()
				|| reliableVoteDeliveryOutbox != null && reliableVoteDeliveryOutbox.size() > 0
				|| cache != null && cache.hasPendingOriginVotes() || hasPendingLifecycleVotes()) {
			throw new IllegalStateException("Drain pending votes before changing proxy signing keys or proxy identity");
		}
	}

	private boolean hasPendingLifecycleVotes() {
		Path directory = getDataFolderPlugin().toPath();
		try {
			return !new PendingIncomingVoteJournal(directory).load().isEmpty()
					|| !PendingIncomingVoteJournal.rescue(directory).load().isEmpty();
		} catch (IOException unreadable) {
			throw new IllegalStateException("Cannot verify pending lifecycle votes before changing signing keys", unreadable);
		}
	}

	private synchronized void installTransportSecurity(SharedTransportEnvelopeAuthenticator authenticator,
			TransportEnvelopeEncryption encryption, Map<String, ProxyOriginEnvelopeSignature> originSigners) {
		String name = originSigners.isEmpty() ? null : getConfig().getProxyServerName();
		checkSignerReplacement(originSigners, name);
		synchronized (transportSecurityLock) {
			requireProxyOriginIngressPolicy(originSigners);
			if (sharedTransportAuthenticator == null || authenticator == null
					|| !sharedTransportAuthenticator.hasEquivalentInboundPolicy(authenticator)) {
				sharedTransportAuthenticator = authenticator;
			}
			if (communicationEncryption == null || encryption == null
					|| !communicationEncryption.hasEquivalentInboundPolicy(encryption)) {
				communicationEncryption = encryption;
			}
			proxyOriginSigners = originSigners;
			installedProxyName = name;
			communicationEncryptionFailureLogged.set(false);
		}
	}

	private synchronized BungeeMethod retainHttpForPendingDeliveries(BungeeMethod configuredMethod) {
		if (configuredMethod == BungeeMethod.HTTP && httpTransportServer != null
				&& !hasChangedLiveHttpConfiguration()) {
			deferredHttpTransportReconciliation = false;
			return configuredMethod;
		}
		HttpProxyTransportServer transport = httpTransportServer;
		// Cached delivery IDs are not proof that this proxy ever ran HTTP: the
		// transport-independent reward journal historically stores its crash-durable
		// IDs in the same map. A configured non-HTTP runtime may retain HTTP only when
		// this process is already running HTTP, a live HTTP transport exists, or a
		// valid retained listener snapshot proves HTTP previously ran here.
		if (configuredMethod != BungeeMethod.HTTP && method != BungeeMethod.HTTP && transport == null
				&& (retainedHttpUnstartable || !hasRetainedHttpListenerSettings())) {
			deferredHttpTransportReconciliation = false;
			retainedHttpStartupSettings = null;
			logParkedHttpQueueIfPresent();
			return configuredMethod;
		}
		if (transport != null && httpTransportHasPendingDeliveries(transport)) {
			persistLiveHttpListenerSettings();
			deferredHttpTransportReconciliation = true;
			logSevere("Retaining HTTP transport until durable deliveries are acknowledged");
			return BungeeMethod.HTTP;
		}
		if (transport == null) {
			try {
				if (httpQueueHasPersistedDeliveries(
						getDataFolderPlugin().toPath().resolve("http").resolve("outgoing-v1"))) {
					retainedHttpStartupSettings = loadRetainedHttpListenerSettingsUnchecked();
					deferredHttpTransportReconciliation = true;
					logSevere("Retaining HTTP transport until persisted deliveries are acknowledged");
					return BungeeMethod.HTTP;
				}
			} catch (IOException unreadableQueue) {
				// An unreadable durable queue is not proof that it is empty. Reopen HTTP so
				// its normal bounded loader can validate or recover the state.
				retainedHttpStartupSettings = loadRetainedHttpListenerSettingsUnchecked();
				deferredHttpTransportReconciliation = true;
				logSevere("Retaining HTTP transport because its persisted delivery queue could not be inspected");
				return BungeeMethod.HTTP;
			}
		}
		if (hasPendingCachedHttpDeliveries()) {
			if (transport != null) persistLiveHttpListenerSettings();
			else retainedHttpStartupSettings = loadRetainedHttpListenerSettingsUnchecked();
			deferredHttpTransportReconciliation = true;
			logSevere("Retaining HTTP transport until cached deliveries are acknowledged");
			return BungeeMethod.HTTP;
		}
		Collection<String> servers = getVoteCachePendingVotePartyServers();
		if (servers != null) {
			for (String server : servers) {
				Collection<String> rewards = getVoteCachePendingVotePartyRewardIds(server);
				if (rewards != null && !rewards.isEmpty()) {
					if (transport != null) persistLiveHttpListenerSettings();
					else retainedHttpStartupSettings = loadRetainedHttpListenerSettingsUnchecked();
					deferredHttpTransportReconciliation = true;
					logSevere("Retaining HTTP transport until pending vote-party rewards are acknowledged");
					return BungeeMethod.HTTP;
				}
			}
		}
		deferredHttpTransportReconciliation = false;
		retainedHttpStartupSettings = null;
		if (configuredMethod != BungeeMethod.HTTP || hasChangedLiveHttpConfiguration()) {
			clearRetainedHttpListenerSettings();
		}
		return configuredMethod;
	}

	private Path retainedHttpListenerSettingsPath() {
		return getDataFolderPlugin().toPath().resolve("http").resolve("retained-listener-v1.bin");
	}

	/**
	 * Returns true only when the retained listener snapshot exists and is readable.
	 * A corrupt snapshot must never force a configured non-HTTP proxy into HTTP.
	 */
	private boolean hasRetainedHttpListenerSettings() {
		Path source = retainedHttpListenerSettingsPath();
		if (!Files.isRegularFile(source)) return false;
		try {
			return loadRetainedHttpListenerSettings() != null;
		} catch (IOException invalid) {
			logSevere("Ignoring unreadable retained HTTP listener settings at " + source + " (" + invalid.getMessage()
					+ "); delete or replace the file");
			return false;
		}
	}

	/** Warns when HTTP-only queue files remain parked while a non-HTTP transport runs. */
	private void logParkedHttpQueueIfPresent() {
		Path outgoing = getDataFolderPlugin().toPath().resolve("http").resolve("outgoing-v1");
		try {
			if (httpQueueHasPersistedDeliveries(outgoing)) {
				logSevere("HTTP-only queued deliveries in http/outgoing-v1 stay parked until an HTTP transport starts again");
			}
		} catch (IOException unreadableQueue) {
			logSevere("HTTP-only queued deliveries in http/outgoing-v1 could not be inspected and stay parked until an HTTP transport starts again");
		}
	}

	private void persistLiveHttpListenerSettings() {
		if (liveHttpHost == null || liveHttpPublicEndpoint == null || liveHttpPort <= 0) return;
		try {
			persistRetainedHttpListenerSettings(
					new HttpListenerSettings(liveHttpHost, liveHttpPort, liveHttpPublicEndpoint));
		} catch (IOException failure) {
			throw new IllegalStateException("HTTP listener settings could not be retained for queued deliveries", failure);
		}
	}

	private void persistRetainedHttpListenerSettings(HttpListenerSettings settings) throws IOException {
		Path target = retainedHttpListenerSettingsPath();
		Files.createDirectories(target.getParent());
		ByteArrayOutputStream encoded = new ByteArrayOutputStream();
		try (DataOutputStream output = new DataOutputStream(encoded)) {
			output.writeUTF(HTTP_RETAINED_LISTENER_MAGIC);
			output.writeUTF(settings.host);
			output.writeInt(settings.port);
			output.writeUTF(settings.publicEndpoint);
		}
		Path temporary = target.resolveSibling(target.getFileName() + "." + UUID.randomUUID() + ".tmp");
		try {
			Files.write(temporary, encoded.toByteArray(), StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE);
			DurableFiles.publishStagedFile(temporary, target);
		} finally {
			Files.deleteIfExists(temporary);
		}
	}

	private HttpListenerSettings loadRetainedHttpListenerSettingsUnchecked() {
		try {
			return loadRetainedHttpListenerSettings();
		} catch (IOException failure) {
			throw new IllegalStateException("Retained HTTP listener settings could not be read", failure);
		}
	}

	private HttpListenerSettings loadRetainedHttpListenerSettings() throws IOException {
		Path source = retainedHttpListenerSettingsPath();
		if (!Files.isRegularFile(source)) return null;
		try (DataInputStream input = new DataInputStream(Files.newInputStream(source))) {
			if (!HTTP_RETAINED_LISTENER_MAGIC.equals(input.readUTF())) {
				throw new IOException("Unsupported retained HTTP listener settings");
			}
			String host = input.readUTF();
			int port = input.readInt();
			String publicEndpoint = input.readUTF();
			if (input.read() != -1 || host.isBlank() || port < 1 || port > 65535) {
				throw new IOException("Invalid retained HTTP listener settings");
			}
			try {
				validatedHttpEndpoint(publicEndpoint);
			} catch (IllegalArgumentException invalid) {
				throw new IOException("Invalid retained HTTP public endpoint", invalid);
			}
			return new HttpListenerSettings(host, port, publicEndpoint);
		}
	}

	private void clearRetainedHttpListenerSettings() {
		try {
			deleteRetainedHttpListenerSettings(retainedHttpListenerSettingsPath());
		} catch (IOException failure) {
			logSevere("Unable to remove obsolete retained HTTP listener settings: " + failure.getMessage());
		}
	}

	/** Filesystem seam used to verify that an undeletable retained snapshot stays fenced in memory. */
	protected void deleteRetainedHttpListenerSettings(Path source) throws IOException {
		DurableFiles.deleteIfExists(source);
	}

	private boolean hasChangedLiveHttpConfiguration() {
		return httpTransportServer != null && (!java.util.Objects.equals(liveHttpHost, getConfig().getHttpHost())
				|| liveHttpPort != getConfig().getHttpPort()
				|| !java.util.Objects.equals(liveHttpPublicEndpoint, getConfig().getHttpPublicEndpoint()));
	}

	/** Uses SimpleAPI #80 when deployed while remaining safe with an older published snapshot. */
	protected boolean httpTransportHasPendingDeliveries(HttpProxyTransportServer transport) {
		try {
			return Boolean.TRUE.equals(transport.getClass().getMethod("hasPendingDeliveries").invoke(transport));
		} catch (NoSuchMethodException unavailable) {
			// Without an authoritative query, the live durable server cannot be proven empty.
			return true;
		} catch (ReflectiveOperationException | SecurityException failure) {
			logSevere("Retaining HTTP transport because its live delivery queue could not be inspected");
			return true;
		}
	}

	/** Invokes the additive SimpleAPI disk probe, with an equivalent bounded compatibility fallback. */
	protected boolean httpQueueHasPersistedDeliveries(java.nio.file.Path outgoingDirectory) throws IOException {
		try {
			Object result = HttpProxyTransportServer.class.getMethod("hasPersistedDeliveries", java.nio.file.Path.class)
					.invoke(null, outgoingDirectory);
			return Boolean.TRUE.equals(result);
		} catch (NoSuchMethodException unavailable) {
			return inspectPersistedHttpDeliveries(outgoingDirectory);
		} catch (java.lang.reflect.InvocationTargetException failure) {
			Throwable cause = failure.getCause();
			if (cause instanceof IOException io) throw io;
			throw new IOException("HTTP outgoing queue inspection failed", cause);
		} catch (ReflectiveOperationException | SecurityException failure) {
			throw new IOException("HTTP outgoing queue inspection failed", failure);
		}
	}

	private boolean inspectPersistedHttpDeliveries(java.nio.file.Path outgoingDirectory) throws IOException {
		java.nio.file.Path root = outgoingDirectory.toAbsolutePath().normalize();
		if (!java.nio.file.Files.exists(root, java.nio.file.LinkOption.NOFOLLOW_LINKS)) return false;
		if (java.nio.file.Files.isSymbolicLink(root)
				|| !java.nio.file.Files.isDirectory(root, java.nio.file.LinkOption.NOFOLLOW_LINKS))
			throw new IOException("HTTP outgoing queue directory is invalid");
		int backendCount = 0;
		try (java.nio.file.DirectoryStream<java.nio.file.Path> backends = java.nio.file.Files.newDirectoryStream(root)) {
			for (java.nio.file.Path backend : backends) {
				if (java.nio.file.Files.isSymbolicLink(backend)
						|| !java.nio.file.Files.isDirectory(backend, java.nio.file.LinkOption.NOFOLLOW_LINKS))
					throw new IOException("HTTP outgoing queue contains an invalid entry");
				if (++backendCount > 128) throw new IOException("HTTP outgoing queue exceeds its backend bound");
				try (java.nio.file.DirectoryStream<java.nio.file.Path> entries =
						java.nio.file.Files.newDirectoryStream(backend)) {
					if (entries.iterator().hasNext()) return true;
				}
			}
		}
		return false;
	}

	private boolean hasPendingCachedHttpDeliveries() {
		VoteCacheHandler cache = getVoteCacheHandler();
		if (cache == null) return false;
		String[] cachedServers = cache.getCachedVotesServers();
		if (cachedServers != null) {
			for (String server : cachedServers) {
				Collection<OfflineBungeeVote> votes = cache.getVotes(server);
				if (hasPendingHttpDelivery(votes)) return true;
			}
		}
		Collection<String> onlinePlayers = cache.getOnlineVoteUUIDs();
		if (onlinePlayers != null) {
			for (String uuid : onlinePlayers) {
				Collection<OfflineBungeeVote> votes = cache.getOnlineVotes(uuid);
				if (hasPendingHttpDelivery(votes)) return true;
			}
		}
		Collection<VoteTimeQueue> timedVotes = cache.getTimeChangeQueue();
		if (timedVotes != null) {
			for (VoteTimeQueue vote : timedVotes) {
				if (vote != null && vote.hasPendingHttpBroadcastDeliveryIds()) return true;
			}
		}
		return false;
	}

	private static boolean hasPendingHttpDelivery(Collection<OfflineBungeeVote> votes) {
		if (votes == null) return false;
		for (OfflineBungeeVote vote : votes) {
			// HttpDeliveryIds is also the legacy reward journal. Only the
			// standalone HTTP broadcast map proves that HTTP owned this work.
			if (vote != null && vote.hasPendingHttpBroadcastDeliveryIds()) return true;
		}
		return false;
	}

	private synchronized void rebuildSocketClients() {
		HashMap<String, ClientHandler> rebuilt = new HashMap<>();
		HashMap<String, SharedTransportEnvelopeAuthenticator> rebuiltAuthenticators = new HashMap<>();
		try {
			List<String> blocked = getConfig().getBlockedServers();
			for (String server : getConfig().getSpigotServers()) {
				if (blocked.contains(server)) continue;
				Map<String, Object> data = getConfig().getSpigotServerConfiguration(server);
				String host = data.containsKey("Host") ? (String) data.get("Host") : "";
				int port = data.containsKey("Port") ? (int) data.get("Port") : 1298;
				rebuilt.put(server, new ClientHandler(host, port, encryptionHandler, getConfig().getDebug()));
				Object configuredKey = data.get("AuthenticationKeyFile");
				if (configuredKey instanceof String keyFile && !keyFile.isBlank()) {
					Path root = getDataFolderPlugin().toPath().toAbsolutePath().normalize();
					Path resolved = root.resolve(keyFile.trim()).normalize();
					if (!resolved.startsWith(root)) throw new IllegalArgumentException(
							"SpigotServers." + server + ".AuthenticationKeyFile leaves the plugin directory");
					try {
						rebuiltAuthenticators.put(socketServerKey(server), SharedTransportEnvelopeAuthenticator.load(
								resolved, Mode.REQUIRED));
					} catch (IOException unavailable) {
						throw new IllegalStateException("Socket authentication key is unavailable for " + server,
								unavailable);
					}
				}
			}
		} catch (RuntimeException failure) {
			stopSocketClients(rebuilt);
			throw failure;
		}
		HashMap<String, ClientHandler> previous = clientHandles;
		clientHandles = rebuilt;
		socketAuthenticators = Map.copyOf(rebuiltAuthenticators);
		stopSocketClients(previous);
	}

	private void acceptSocketEnvelope(JsonEnvelope envelope) {
		if (envelope == null) return;
		String sender = envelope.getFields().getOrDefault(SharedTransportEnvelopeAuthenticator.K_SENDER, "");
		String claimedServer = envelope.getFields().getOrDefault(VotingPluginWire.K_SERVER, "");
		SharedTransportEnvelopeAuthenticator authenticator = socketAuthenticators.get(
				socketServerKey(sender.isBlank() ? claimedServer : sender));
		if (authenticator == null) {
			if (socketAuthenticators.containsKey(socketServerKey(claimedServer)) || !sender.isBlank()) {
				log("Rejected unauthenticated socket message for " + safeServerName(claimedServer));
				return;
			}
			JsonEnvelope legacy = decryptCommunicationEnvelope(envelope);
			if (legacy == null) return;
			String legacyServer = legacy.getFields().getOrDefault(VotingPluginWire.K_SERVER, "");
			if (socketAuthenticators.containsKey(socketServerKey(legacyServer))) {
				log("Rejected unauthenticated socket message for " + safeServerName(legacyServer));
				return;
			}
			dispatchDecryptedGlobalMessage(legacy);
			return;
		}
		SharedTransportEnvelopeAuthenticator.Verification verification = authenticator.verify(envelope,
				Domain.SOCKET_PROXY_BACKEND, getConfig().getProxyServerName());
		if (!verification.accepted()) {
			log("Rejected socket message with invalid backend authentication");
			return;
		}
		JsonEnvelope decrypted = decryptCommunicationEnvelope(verification.envelope());
		String authenticatedServer = decrypted == null ? ""
				: decrypted.getFields().getOrDefault(VotingPluginWire.K_SERVER, "");
		if (decrypted == null || !sender.equalsIgnoreCase(authenticatedServer)) {
			log("Rejected socket message with invalid backend authentication");
			return;
		}
		dispatchDecryptedGlobalMessage(decrypted);
	}

	private static String socketServerKey(String server) {
		return server == null ? "" : server.toLowerCase(Locale.ROOT);
	}

	private static String safeServerName(String server) {
		if (server == null) return "unknown";
		String safe = server.replaceAll("[^A-Za-z0-9._-]", "?");
		return safe.substring(0, Math.min(safe.length(), 64));
	}

	private boolean sendMysqlEnvelopeServer(String server, JsonEnvelope envelope) {
		if (proxyMysqlMessenger == null) return false;
		try {
			proxyMysqlMessenger.sendToBackend(server, signProxyOrigin(envelope,
					ProxyOriginEnvelopeSignature.Domain.MYSQL, server));
			return true;
		} catch (SQLException | RuntimeException failure) {
			// Database messages can quote the query, so report only their codes.
			debug("MySQL message to " + server + " failed: " + (failure instanceof SQLException sql
					? sql.getClass().getSimpleName() + ", SQL state " + sql.getSQLState() + ", code " + sql.getErrorCode()
					: failure.getMessage()));
			return false;
		}
	}

	private JsonEnvelope encryptCommunicationEnvelope(JsonEnvelope envelope) {
		synchronized (transportSecurityLock) {
			return communicationEncryption == null ? envelope : communicationEncryption.encrypt(envelope);
		}
	}

	private synchronized boolean sendSocketEnvelope(String server, JsonEnvelope envelope) {
		ClientHandler socketClient = clientHandles == null ? null : clientHandles.get(server);
		if (socketClient == null) return false;
		try {
			JsonEnvelope outgoing = encryptCommunicationEnvelope(envelope);
			SharedTransportEnvelopeAuthenticator authenticator = socketAuthenticators.get(socketServerKey(server));
			if (authenticator != null) outgoing = authenticator.sign(outgoing, Domain.SOCKET_PROXY_BACKEND,
					getConfig().getProxyServerName(), server);
			socketClient.sendEnvelope(outgoing);
			return true;
		} catch (RuntimeException e) {
			debug(e.getMessage());
			return false;
		}
	}

	protected synchronized boolean sendHttpEnvelope(String server, JsonEnvelope envelope) {
		HttpProxyTransportServer transport = httpTransportServer;
		return transport != null && transport.send(server, envelope);
	}

	/**
	 * Sends a vote envelope while recovering the stable ID exposed when durable
	 * publication is indeterminate. The first attempt has already published a
	 * quarantine file, so retrying the identical envelope with a new ID could
	 * deliver the vote twice.
	 */
	protected boolean sendHttpEnvelopeWithRecovery(String server, JsonEnvelope envelope) {
		return sendHttpEnvelopeWithRecovery(server, envelope, null);
	}

	/**
	 * Sends a non-reward HTTP message without allowing a transport handoff failure
	 * to retry the surrounding vote transaction. An ambiguous durable publication
	 * is recovered with its original ID; a definite rejection is reported and
	 * logged, rather than escaping through the void global-message adapter.
	 */
	protected boolean sendGenericHttpEnvelope(String server, JsonEnvelope envelope) {
		try {
			boolean accepted = sendHttpEnvelopeWithRecovery(server, envelope);
			if (!accepted) debug("HTTP transport rejected auxiliary delivery for " + server);
			return accepted;
		} catch (RuntimeException failure) {
			debug("Unable to send HTTP auxiliary delivery: " + failure.getMessage());
			return false;
		}
	}

	protected boolean sendStableHttpEnvelope(String server, String deliveryId, JsonEnvelope envelope) {
		try {
			boolean accepted = sendHttpEnvelope(server, deliveryId, envelope);
			if (!accepted) debug("HTTP transport rejected auxiliary delivery for " + server);
			return accepted;
		} catch (RuntimeException failure) {
			debug("Unable to send HTTP auxiliary delivery: " + failure.getMessage());
			return false;
		}
	}

	protected boolean sendHttpEnvelopeWithRecovery(String server, JsonEnvelope envelope, OfflineBungeeVote cachedVote) {
		String persistedId = cachedVote == null ? null : cachedVote.getHttpDeliveryId(server);
		String stableId = persistedId != null ? persistedId
				: stableCachedHttpDeliveryId("reward", server, envelope, cachedVote);
		try {
			boolean accepted = stableId == null ? sendHttpEnvelope(server, envelope)
					: sendHttpEnvelope(server, stableId, envelope);
			if (accepted && persistedId != null) {
				cachedVote.setHttpDeliveryId(server, null);
				cachedVote.setDeliveryStateDirty(true);
			}
			return accepted;
		} catch (HttpProxyTransportServer.DeliveryRetryException failure) {
			if (cachedVote != null) {
				cachedVote.setHttpDeliveryId(server, failure.deliveryId());
				cachedVote.setDeliveryStateDirty(true);
				// Retry only after the caller durably records the recovered transport ID.
				return false;
			}
			try {
				boolean accepted = sendHttpEnvelope(server, failure.deliveryId(), envelope);
				return accepted;
			} catch (RuntimeException retryFailure) {
				debug("Unable to recover HTTP vote delivery " + failure.deliveryId() + ": " + retryFailure.getMessage());
				return false;
			}
		}
	}

	/** Derives the same transport identity after a crash before cache cleanup. */
	private String stableCachedHttpDeliveryId(String purpose, String server, JsonEnvelope envelope,
			OfflineBungeeVote cachedVote) {
		if (cachedVote == null || server == null || envelope == null) return null;
		String voteIdentity = cachedVote.getVoteId() == null ? stableCachedVoteRowIdentity(cachedVote)
				: cachedVote.getVoteId().toString();
		String key = "VotingPlugin:http-cache:v1\u0000" + purpose + "\u0000"
				+ server.toLowerCase(Locale.ROOT) + "\u0000" + envelope.getSubChannel() + "\u0000" + voteIdentity;
		return UUID.nameUUIDFromBytes(key.getBytes(StandardCharsets.UTF_8)).toString();
	}

	/** Keeps a live vote's auxiliary broadcast idempotent across listener retries. */
	private String stableLiveHttpBroadcastDeliveryId(UUID voteId, String server) {
		String key = "VotingPlugin:http-live-broadcast:v1\u0000" + voteId + "\u0000"
				+ server.toLowerCase(Locale.ROOT);
		return UUID.nameUUIDFromBytes(key.getBytes(StandardCharsets.UTF_8)).toString();
	}

	/**
	 * Distinguishes pre-vote-ID cache rows that can otherwise share every visible
	 * vote field. SQL primary keys and JSON entry keys are durable before this
	 * fallback is used; the tuple remains only for callers holding an unbound
	 * legacy object during a mixed-version transition.
	 */
	private String stableCachedVoteRowIdentity(OfflineBungeeVote vote) {
		if (vote.getServerVoteCacheRowId() > 0) return "server-sql:" + vote.getServerVoteCacheRowId();
		if (vote.getOnlineVoteCacheRowId() > 0) return "online-sql:" + vote.getOnlineVoteCacheRowId();
		if (vote.getServerVoteCacheJsonKey() != null) return "server-json:" + vote.getServerVoteCacheJsonKey();
		if (vote.getOnlineVoteCacheJsonKey() != null) {
			return "online-json:" + vote.getUuid() + ":" + vote.getOnlineVoteCacheJsonKey();
		}
		return "legacy:" + vote.getUuid() + "\u0000" + vote.getService() + "\u0000" + vote.getTime();
	}

	protected synchronized boolean sendHttpEnvelope(String server, String deliveryId, JsonEnvelope envelope) {
		HttpProxyTransportServer transport = httpTransportServer;
		return transport != null && transport.send(server, deliveryId, envelope);
	}

	/**
	 * Starts retained HTTP state, falling back only to PLUGINMESSAGING when the
	 * retained listener cannot be reconstructed. Other configured transports need
	 * their own initialization and therefore fail closed instead of pretending to
	 * be operational.
	 */
	private void startHttpTransportOrFallBack() {
		try {
			startHttpTransport();
			retainedHttpUnstartable = false;
		} catch (IllegalStateException failure) {
			BungeeMethod configuredMethod = BungeeMethod.getByName(getConfig().getBungeeMethod());
			if (configuredMethod != BungeeMethod.PLUGINMESSAGING) throw failure;
			Throwable cause = failure.getCause() != null ? failure.getCause() : failure;
			String reason = cause.getMessage() != null ? cause.getMessage() : cause.toString();
			logSevere("Retained HTTP transport could not start (" + reason
					+ "); continuing with the configured PLUGINMESSAGING transport");
			logParkedHttpQueueIfPresent();
			synchronized (this) {
				method = configuredMethod;
				deferredHttpTransportReconciliation = false;
				retainedHttpStartupSettings = null;
				retainedHttpUnstartable = true;
				clearRetainedHttpListenerSettings();
			}
			if (getConfig().getPluginMessageEncryption() && encryptionHandler == null) {
				encryptionHandler = new EncryptionHandler("VotingPlugin",
						new File(getDataFolderPlugin(), "secretkey.key"));
			}
		}
	}

	private void startHttpTransport() {
		try {
			HttpListenerSettings startup = deferredHttpTransportReconciliation
					? retainedHttpStartupSettings : null;
			if (startup == null) {
				startup = new HttpListenerSettings(getConfig().getHttpHost(), getConfig().getHttpPort(),
						getConfig().getHttpPublicEndpoint());
			}
			PreparedHttpTransport prepared = PREPARED_HTTP_TRANSPORTS.remove(httpTransportPreparationKey());
			if (prepared != null && retainedHttpStartupSettings == null) {
				if (!prepared.matches(getConfig())) {
					prepared.close();
					throw new IllegalStateException("Prepared HTTP transport does not match the installed configuration");
				}
				httpTransportServer = prepared.server;
				httpEnrollmentAuthority = prepared.authority;
				prepared.owner.set(this);
				startup = new HttpListenerSettings(prepared.host, prepared.port, prepared.publicEndpoint);
			} else {
				if (prepared != null) prepared.close();
				URI endpoint = validatedHttpEndpoint(startup.publicEndpoint);
				File directory = new File(getDataFolderPlugin(), "http");
				HttpTlsIdentity identity = HttpTlsIdentity.loadOrCreate(directory.toPath(), endpoint.getHost());
				httpEnrollmentAuthority = new HttpEnrollmentAuthority(identity, directory.toPath());
				httpTransportServer = new HttpProxyTransportServer(
						new InetSocketAddress(startup.host, startup.port), identity,
						httpEnrollmentAuthority, directory.toPath().resolve("outgoing-v1"),
						this::handleHttpTransportEnvelope, this::acknowledgeHttpDelivery, httpWireCodec());
				httpTransportServer.start();
			}
			persistRetainedHttpListenerSettings(startup);
			liveHttpHost = startup.host;
			liveHttpPort = startup.port;
			liveHttpPublicEndpoint = startup.publicEndpoint;
			retainedHttpStartupSettings = null;
			logInfo("HTTP transport listening securely on " + liveHttpHost + ":"
					+ httpTransportServer.port() + "; use /votingpluginproxy httpcode <server> for each backend");
		} catch (Exception failure) {
			closeHttpTransport();
			throw new IllegalStateException("HTTP transport could not start securely", failure);
		}
	}

	/** Keeps the authenticated mTLS backend identity attached to security-sensitive proxy routing. */
	protected void handleHttpTransportEnvelope(HttpProxyTransportServer.ReceivedEnvelope received) {
		if (received == null) return;
		JsonEnvelope decrypted = received.envelope();
		HttpProxyTransportServer.ReceivedEnvelope authenticated = new HttpProxyTransportServer.ReceivedEnvelope(
				received.serverId(), received.messageId(), decrypted);
		if (!isAuthenticatedHttpEnvelopeAllowed(authenticated)) {
			debug("Ignored HTTP envelope whose player-presence claim did not match its authenticated backend");
			return;
		}
		if (VotingPluginWire.SUB_CONTROL_ENROLLMENT_REQUEST.equals(decrypted.getSubChannel())) {
			handleControlEnrollmentRequest(received.serverId(), decrypted);
			return;
		}
		dispatchDecryptedGlobalMessage(decrypted);
	}

	private JsonEnvelope decryptCommunicationEnvelope(JsonEnvelope envelope) {
		synchronized (transportSecurityLock) {
			return decryptCommunicationEnvelopeLocked(envelope);
		}
	}

	private JsonEnvelope decryptCommunicationEnvelopeLocked(JsonEnvelope envelope) {
		if (communicationEncryption == null) return envelope;
		TransportEnvelopeEncryption.Decryption decrypted = communicationEncryption.decrypt(envelope);
		if (decrypted.accepted()) return decrypted.envelope();
		if (communicationEncryptionFailureLogged.compareAndSet(false, true)) logSevere(
				"Proxy communication message rejected by encryption policy (" + decrypted.reason() + ")");
		return null;
	}

	private boolean isAuthenticatedHttpEnvelopeAllowed(HttpProxyTransportServer.ReceivedEnvelope received) {
		if (received == null || received.envelope() == null || received.serverId() == null) return false;
		String stampedServer = received.envelope().getFields().getOrDefault(VotingPluginWire.K_SERVER, "");
		if (!received.serverId().equalsIgnoreCase(stampedServer)) return false;
		if (!VotingPluginWire.SUB_LOGIN.equals(received.envelope().getSubChannel())) return true;
		VotingPluginWire.PlayerPresenceEvent event = VotingPluginWire.readPlayerPresenceEvent(received.envelope());
		boolean modern = event.connectionId != null || event.backendIncarnationId != null
				|| event.backendStartedAt != 0L || event.presenceTimestamp != 0L;
		if (!modern || isDedicatedVotingProxyEnabled()) return true;
		// A player-facing proxy has a stronger authority than any backend: its live
		// player connection supplies both the current route and (in online mode) UUID.
		return isLegacyLoginDestinationAuthoritative(event.player, event.uuid, received.serverId());
	}

	private synchronized void closeHttpTransport() {
		HttpProxyTransportServer transport = httpTransportServer;
		httpTransportServer = null;
		httpEnrollmentAuthority = null;
		liveHttpHost = null;
		liveHttpPort = 0;
		liveHttpPublicEndpoint = null;
		if (transport != null) transport.close();
	}

	/**
	 * Starts the candidate HTTP listener before Control publishes an HTTP method
	 * change. The replacement runtime adopts this listener, avoiding a bind/TLS/
	 * queue failure after the old runtime has already been torn down.
	 */
	public synchronized void prepareHttpTransportChange(VotingPluginProxyConfig candidate) {
		cancelPreparedHttpTransportChange();
		PreparedHttpTransport prepared = createPreparedHttpTransport(candidate);
		PREPARED_HTTP_TRANSPORTS.put(httpTransportPreparationKey(), prepared);
	}

	/** Returns whether the live listener already implements this HTTP snapshot. */
	public synchronized boolean hasMatchingLiveHttpTransport(VotingPluginProxyConfig candidate) {
		return candidate != null && httpTransportServer != null
				&& java.util.Objects.equals(liveHttpHost, candidate.getHttpHost())
				&& liveHttpPort == candidate.getHttpPort()
				&& java.util.Objects.equals(liveHttpPublicEndpoint, candidate.getHttpPublicEndpoint());
	}

	/** Returns whether a candidate would collide with the currently bound HTTP listener. */
	public synchronized boolean hasLiveHttpBind(VotingPluginProxyConfig candidate) {
		return candidate != null && httpTransportServer != null
				&& java.util.Objects.equals(liveHttpHost, candidate.getHttpHost())
				&& liveHttpPort == candidate.getHttpPort();
	}

	/** Cancels a candidate listener when configuration publication fails. */
	public synchronized void cancelPreparedHttpTransportChange() {
		PreparedHttpTransport prepared = PREPARED_HTTP_TRANSPORTS.remove(httpTransportPreparationKey());
		if (prepared != null) prepared.close();
	}

	private PreparedHttpTransport createPreparedHttpTransport(VotingPluginProxyConfig candidate) {
		HttpProxyTransportServer server = null;
		try {
			URI endpoint = validatedHttpEndpoint(candidate.getHttpPublicEndpoint());
			File directory = new File(getDataFolderPlugin(), "http");
			HttpTlsIdentity identity = HttpTlsIdentity.loadOrCreate(directory.toPath(), endpoint.getHost());
			HttpEnrollmentAuthority authority = new HttpEnrollmentAuthority(identity, directory.toPath());
			TransportEnvelopeEncryption candidateEncryption = TransportEnvelopeEncryption.load(
					getDataFolderPlugin().toPath().resolve("secretkey.key"),
					TransportEnvelopeEncryption.Domain.PROXY_BACKEND, candidate.getCommunicationEncryption());
			AtomicReference<VotingPluginProxy> owner = new AtomicReference<>();
			HttpEnvelopeWireCodec wireCodec = new TransportEnvelopeHttpCodec(candidateEncryption, reason -> {
				VotingPluginProxy active = owner.get();
				if (active != null && active.communicationEncryptionFailureLogged.compareAndSet(false, true)) {
					active.logSevere("Proxy communication message rejected by encryption policy (" + reason + ")");
				}
			});
			server = new HttpProxyTransportServer(
					new InetSocketAddress(candidate.getHttpHost(), candidate.getHttpPort()), identity, authority,
					directory.toPath().resolve("outgoing-v1"), received -> {
						VotingPluginProxy active = owner.get();
						if (active == null) throw new IllegalStateException("HTTP runtime replacement is not active");
						active.handleHttpTransportEnvelope(received);
					}, (backend, deliveryId) -> {
						VotingPluginProxy active = owner.get();
						if (active == null) throw new IOException("HTTP runtime replacement is not active");
						active.acknowledgeHttpDelivery(backend, deliveryId);
					}, wireCodec);
			server.start();
			return new PreparedHttpTransport(server, authority, owner, candidate.getHttpHost(), candidate.getHttpPort(),
					candidate.getHttpPublicEndpoint());
		} catch (Exception failure) {
			if (server != null) server.close();
			throw new IllegalStateException("HTTP transport could not be prepared securely", failure);
		}
	}

	private HttpEnvelopeWireCodec httpWireCodec() {
		synchronized (transportSecurityLock) {
			if (communicationEncryption == null) {
				throw new IllegalStateException("HTTP communication encryption policy is unavailable");
			}
			return new TransportEnvelopeHttpCodec(communicationEncryption, reason -> {
				if (communicationEncryptionFailureLogged.compareAndSet(false, true)) {
					logSevere("Proxy communication message rejected by encryption policy (" + reason + ")");
				}
			});
		}
	}

	private Path httpTransportPreparationKey() {
		return getDataFolderPlugin().toPath().toAbsolutePath().normalize();
	}

	private URI validatedHttpEndpoint(String publicEndpoint) {
		URI endpoint = URI.create(publicEndpoint);
		if (!"https".equalsIgnoreCase(endpoint.getScheme()) || endpoint.getHost() == null
				|| endpoint.getPort() == 0 || endpoint.getPort() > 65535
				|| endpoint.getUserInfo() != null || endpoint.getQuery() != null || endpoint.getFragment() != null
				|| (endpoint.getPath() != null && !endpoint.getPath().isEmpty() && !"/".equals(endpoint.getPath()))) {
			throw new IllegalArgumentException("HTTP.PublicEndpoint must be an HTTPS origin");
		}
		return endpoint;
	}

	/**
	 * Receives every durable HTTP acknowledgement, including non-vote-party
	 * deliveries. The SimpleAPI queue removes the acknowledged entry immediately
	 * after this callback returns, so defer inspection to the proxy scheduler.
	 */
	protected void acknowledgeHttpDelivery(String server, String deliveryId) throws IOException {
		acknowledgeVotePartyDelivery(server, deliveryId);
		scheduleDeferredHttpTransportReconciliation();
	}

	/** Rebuilds the proxy runtime only after the retained HTTP transport is proven empty. */
	private void invalidateDeferredHttpTransportReconciliation() {
		synchronized (this) {
			httpTransportReconciliationGeneration++;
			httpTransportReconciliationScheduled = false;
			// Older work is fenced by its generation and must not suppress the
			// replacement runtime's own single-flight probe.
			httpTransportReconciliationRunning = false;
		}
	}

	private void scheduleDeferredHttpTransportReconciliation() {
		scheduleDeferredHttpTransportReconciliation(HTTP_TRANSPORT_RECONCILIATION_DELAY_MILLIS);
	}

	private void scheduleDeferredHttpTransportReconciliation(long delayMillis) {
		scheduleDeferredHttpTransportReconciliation(delayMillis, -1L);
	}

	private void scheduleDeferredHttpTransportReconciliation(long delayMillis, long requiredGeneration) {
		ScheduledExecutorService scheduler = getScheduler();
		if (scheduler == null) return;
		long generation;
		synchronized (this) {
			if (requiredGeneration >= 0L && requiredGeneration != httpTransportReconciliationGeneration) return;
			if (!deferredHttpTransportReconciliation || method != BungeeMethod.HTTP
					|| httpTransportReconciliationScheduled || httpTransportReconciliationRunning) return;
			httpTransportReconciliationScheduled = true;
			generation = httpTransportReconciliationGeneration;
		}
		try {
			scheduler.schedule(() -> reconcileDeferredHttpTransport(generation), delayMillis, TimeUnit.MILLISECONDS);
		} catch (RuntimeException unavailable) {
			synchronized (this) {
				if (generation == httpTransportReconciliationGeneration)
					httpTransportReconciliationScheduled = false;
			}
			debug("Unable to schedule deferred HTTP transport reconciliation: " + unavailable.getMessage());
		}
	}

	private void reconcileDeferredHttpTransport(long generation) {
		BungeeMethod configuredMethod;
		boolean stillPending;
		synchronized (this) {
			if (generation != httpTransportReconciliationGeneration) return;
			httpTransportReconciliationScheduled = false;
			if (!enabled || !deferredHttpTransportReconciliation || method != BungeeMethod.HTTP) return;
			configuredMethod = BungeeMethod.getByName(getConfig().getBungeeMethod());
			if (configuredMethod == null) configuredMethod = BungeeMethod.PLUGINMESSAGING;
			retainHttpForPendingDeliveries(configuredMethod);
			stillPending = deferredHttpTransportReconciliation;
			// A cancelled transport change may restore the live HTTP configuration
			// before the manual reload enters this monitor. Nothing needs replacing,
			// and the existing listener must retain ownership of its pending queue.
			if (!stillPending && configuredMethod == BungeeMethod.HTTP && httpTransportServer != null
					&& !hasChangedLiveHttpConfiguration()) return;
			if (!stillPending) httpTransportReconciliationRunning = true;
		}
		if (stillPending) {
			// The acknowledgement callback happens before queue removal. Re-arm the
			// same single-flight probe so the final removal/cached-state clear is
			// observed without relying on another inbound message.
			scheduleDeferredHttpTransportReconciliation(HTTP_TRANSPORT_RECONCILIATION_POLL_MILLIS, generation);
			return;
		}
		synchronized (this) {
			if (generation != httpTransportReconciliationGeneration || !enabled) {
				httpTransportReconciliationRunning = false;
				return;
			}
		}
		try {
			// The concrete platform checks this generation again while holding its
			// reload lock. That closes the gap between this scheduler callback and a
			// manual platform reload/shutdown without introducing lock inversion.
			reloadDeferredHttpTransportCore(generation);
		} catch (RuntimeException reconciliationFailure) {
			debug("Deferred HTTP transport reconciliation failed: " + reconciliationFailure.getMessage());
		} finally {
			boolean retry;
			synchronized (this) {
				retry = generation == httpTransportReconciliationGeneration && enabled
						&& deferredHttpTransportReconciliation && method == BungeeMethod.HTTP;
				if (generation == httpTransportReconciliationGeneration)
					httpTransportReconciliationRunning = false;
			}
			if (retry)
				scheduleDeferredHttpTransportReconciliation(HTTP_TRANSPORT_RECONCILIATION_POLL_MILLIS, generation);
		}
	}

	public String createHttpConnectionCode(String serverId) {
		HttpEnrollmentAuthority authority = httpEnrollmentAuthority;
		if (method != BungeeMethod.HTTP || authority == null) {
			throw new IllegalStateException("The HTTP transport is not running");
		}
		String publicEndpoint = liveHttpPublicEndpoint != null
				? liveHttpPublicEndpoint : getConfig().getHttpPublicEndpoint();
		return authority.createConnectionCode(serverId, URI.create(publicEndpoint), Duration.ofMinutes(15))
				.encode();
	}

	public void revokeHttpBackend(String serverId) {
		HttpEnrollmentAuthority authority = httpEnrollmentAuthority;
		if (method != BungeeMethod.HTTP || authority == null) throw new IllegalStateException("The HTTP transport is not running");
		authority.revoke(HttpTlsIdentity.canonicalServerId(serverId));
	}

	private synchronized void closeSocketClients() {
		HashMap<String, ClientHandler> clients = clientHandles;
		clientHandles = null;
		socketAuthenticators = Map.of();
		stopSocketClients(clients);
	}

	static void stopSocketClients(Map<String, ClientHandler> clients) {
		if (clients == null) return;
		for (ClientHandler client : clients.values()) {
			if (client == null) continue;
			try {
				client.stopConnection();
			} catch (RuntimeException ignored) {
				// Best effort: one broken client must not prevent the remaining sockets from closing.
			}
		}
	}

	private void warnUnsupportedDedicatedVotingProxyMode() {
		if (getConfig().getDedicatedVotingProxy() && (method == null || !method.supportsBackendPresence())) {
			logSevere("DedicatedVotingProxy requires MYSQL, REDIS, MQTT, SOCKETS, or HTTP; PLUGINMESSAGING is disabled for "
					+ "dedicated-proxy routing. Falling back to normal proxy routing.");
		}
	}

	public abstract void runAsync(Runnable run);

	/** Platform name used only for the transport-neutral Control discovery contract. */
	public abstract String getProxyPlatform();

	/** Bounded plugin inventory used only by optional Control diagnostics. */
	public Collection<String> getInstalledPluginNames() {
		return List.of();
	}

	/** Optional platform plugin objects used for reflective management diagnostics. */
	public Collection<Object> getDiagnosticProviders() {
		return List.of();
	}

	public abstract void runConsoleCommand(String command);

	/** Completion boundary used before durable HTTP vote-party command progress is advanced. */
	protected CompletableFuture<Void> runVotePartyConsoleCommand(String command) {
		runConsoleCommand(command);
		return CompletableFuture.completedFuture(null);
	}

	/** Schedules the liveness fence for a platform command whose completion is uncertain. */
	protected void scheduleVotePartyProxyCommandTimeout(Runnable timeout) {
		CompletableFuture.delayedExecutor(60, TimeUnit.SECONDS).execute(timeout);
	}

	public abstract void saveVoteCacheFile();

	public abstract void reloadCore(boolean mysql);

	/** Platform implementations recheck this under their reload lock before replacing the runtime. */
	protected void reloadDeferredHttpTransportCore(long generation) {
		if (isDeferredHttpTransportGenerationCurrent(generation)) reloadCore(true);
	}

	protected synchronized boolean isDeferredHttpTransportGenerationCurrent(long generation) {
		return enabled && generation == httpTransportReconciliationGeneration
				&& httpTransportReconciliationRunning && method == BungeeMethod.HTTP;
	}

	/** True when a changed configured transport must not retire this runtime's live HTTP queue yet. */
	public synchronized boolean isRetainingHttpTransportForDeferredReconciliation() {
		return deferredHttpTransportReconciliation && method == BungeeMethod.HTTP;
	}

	/** An active HTTP runtime changing method or endpoint needs a pre-teardown retention probe. */
	public synchronized boolean requiresHttpRetentionCheckBeforeRuntimeReplacement() {
		BungeeMethod configuredMethod = BungeeMethod.getByName(getConfig().getBungeeMethod());
		if (configuredMethod == null) configuredMethod = BungeeMethod.PLUGINMESSAGING;
		return method == BungeeMethod.HTTP
				&& (configuredMethod != BungeeMethod.HTTP || hasChangedLiveHttpConfiguration());
	}

	/** Strict Control reload path; failures propagate so the caller can restore its backup. */
	public abstract void reloadControlConfiguration() throws Exception;

	public abstract boolean sendPluginMessageData(String server, String channel, byte[] data, boolean queue);

	private static final int PLUGIN_MESSAGE_HARD_LIMIT = 32767;
	private static final int PLUGIN_MESSAGE_SOFT_LIMIT = 30000;

	protected long pluginMessageNanoTime() { return System.nanoTime(); }

	private synchronized void retryPluginMessageOwners(String server) {
		if (method != BungeeMethod.PLUGINMESSAGING) return;
		VoteCacheHandler cache = getVoteCacheHandler();
		if (cache == null) return;
		int start = pluginMessageDispatcher.ownerTurn(server, 6);
		for (int i = 0; i < 6; i++) {
			switch ((start + i) % 6) {
			case 0 -> retryReliableVoteDeliveries(server);
			case 1 -> checkCachedVotes(server);
			case 2 -> retryPendingOnlineBroadcasts(server);
			case 3 -> retryPendingTimeBroadcasts(server);
			case 4 -> {
				ArrayList<String> owners = new ArrayList<>(cache.getOnlineVoteUUIDs());
				int offset = pluginMessageDispatcher.cacheTurn(server, false, owners.size());
				Collections.rotate(owners, -offset);
				for (String uuid : owners) {
					ArrayList<OfflineBungeeVote> votes = cache.getOnlineVotes(uuid);
					if (!votes.isEmpty() && server.equalsIgnoreCase(
							getCurrentPlayerServerForVoteRouting(votes.get(0).getPlayerName()))) {
						checkOnlineVotes(votes.get(0).getPlayerName(), uuid, server);
					}
				}
			}
			case 5 -> retryPluginMessageVotePartyRewards(server);
			default -> throw new IllegalStateException();
			}
		}
	}

	public synchronized void sendPluginMessageServer(String server, int delay, JsonEnvelope envelope) {
		if (runtimeReplacementPrepared || pluginMessageStopped)
			throw new java.util.concurrent.RejectedExecutionException("Proxy runtime is retiring or stopped");
		byte[] frame = encodePluginMessage(envelope);
		if (frame == null) return;
		if (!pluginMessageDispatcher.enqueue(server, frame.length, Math.max(0L, delay) * 5L * 1_000_000L,
                !isReplaceablePluginMessageMetadata(envelope),
				() -> handoffPluginMessageControl(server, envelope))) {
			// This void API sends best-effort controls. A capacity rejection must not
			// cancel fixed-rate probes or abort a broadcast to unrelated backends.
			// Durable votes use their separate admission result and retain their owner.
			long now = pluginMessageNanoTime();
			if (!pluginMessageBackpressureReported
					|| now - pluginMessageBackpressureReportTime >= TimeUnit.SECONDS.toNanos(30)) {
				pluginMessageBackpressureReported = true;
				pluginMessageBackpressureReportTime = now;
				warn("Plugin-message control was not admitted; transport backpressure or scheduler unavailable. Durable vote owners remain queued.");
			}
		}
	}

    private static boolean isReplaceablePluginMessageMetadata(JsonEnvelope envelope) {
        // Only known, effect-free metadata may be discarded with the old runtime.
        // Unknown controls remain fenced, including independently added message families.
        return VotingPluginWire.SUB_SERVER_NAME.equals(envelope.getSubChannel())
                || VotingPluginWire.SUB_STATUS.equals(envelope.getSubChannel())
                || VotingPluginWire.SUB_STATUS_OKAY.equals(envelope.getSubChannel());
    }

	/** Reports an actual paced handoff, never volatile queue admission. */
	protected boolean sendPluginMessageServerNow(String server, JsonEnvelope envelope) {
		if (!pluginMessageDispatcher.hasBudget(server, null, false)) return false;
		if (encodePluginMessage(envelope) == null) return false;
		return pluginMessageDispatcher.trySend(server, () -> handoffPluginMessage(server, envelope));
	}

	private synchronized boolean handoffPluginMessageControl(String server, JsonEnvelope envelope) {
		if (pluginMessageStopped) return false;
		byte[] frame = encodePluginMessage(envelope);
		if (frame == null) {
			logSevere("Queued plugin-message control is no longer encodable under current settings; retiring the invalid control without sending it");
			return true;
		}
		return sendPluginMessageData(server,
				getConfig().getPluginMessageChannel().toLowerCase(Locale.ROOT), frame, false);
	}

	private synchronized boolean handoffPluginMessage(String server, JsonEnvelope envelope) {
		if (pluginMessageStopped) return false;
		byte[] frame = encodePluginMessage(envelope);
		return frame != null && sendPluginMessageData(server,
				getConfig().getPluginMessageChannel().toLowerCase(Locale.ROOT), frame, false);
	}

	private byte[] encodePluginMessage(JsonEnvelope original) {
		try {
			JsonEnvelope envelope = encryptCommunicationEnvelope(original);
			String subChannel = envelope.getSubChannel();
			String payload = JsonEnvelopeCodec.encode(envelope);
			int payloadBytes = payload.getBytes(StandardCharsets.UTF_8).length;
			try (ByteArrayOutputStream bytes = new ByteArrayOutputStream();
					DataOutputStream output = new DataOutputStream(bytes)) {
				boolean encrypted = getConfig().getPluginMessageEncryption() && encryptionHandler != null;
				output.writeUTF(encrypted ? encryptionHandler.encrypt(subChannel) : subChannel);
				output.writeInt(payloadBytes);
				output.writeUTF(encrypted ? encryptionHandler.encrypt(payload) : payload);
				output.flush();
				if (bytes.size() > PLUGIN_MESSAGE_HARD_LIMIT) {
					debug("Plugin-message encoded frame exceeds the transport limit; owner retained");
					return null;
				}
				if (bytes.size() > PLUGIN_MESSAGE_SOFT_LIMIT) debug("Plugin-message encoded frame is near the transport limit");
				return bytes.toByteArray();
			}
		} catch (Exception invalid) {
			debug("Plugin-message frame could not be encoded; owner retained");
			return null;
		}
	}

	static DefaultJedisClientConfig buildRedisClientConfig(VotingPluginProxyConfig configSource) {
		DefaultJedisClientConfig.Builder config = DefaultJedisClientConfig.builder()
				.database(configSource.getRedisDbIndex()).ssl(configSource.getRedisSsl()).connectionTimeoutMillis(2000)
				.socketTimeoutMillis(2000);
		if (configSource.getRedisSsl()) {
			SSLParameters sslParameters = new SSLParameters();
			sslParameters.setEndpointIdentificationAlgorithm("HTTPS");
			config.sslParameters(sslParameters);
		}
		if (configSource.getRedisUsername() != null && !configSource.getRedisUsername().isEmpty()) {
			config.user(configSource.getRedisUsername());
		}
		if (configSource.getRedisPassword() != null && !configSource.getRedisPassword().isEmpty()) {
			config.password(configSource.getRedisPassword());
		}
		return config.build();
	}

	private SharedTransportEnvelopeAuthenticator sharedTransportAuthenticator() {
		SharedTransportEnvelopeAuthenticator authenticator;
		synchronized (transportSecurityLock) {
			authenticator = sharedTransportAuthenticatorLocked();
		}
		warnIfSharedTransportCompatibilityMode(authenticator);
		return authenticator;
	}

	private SharedTransportEnvelopeAuthenticator sharedTransportAuthenticatorLocked() {
		SharedTransportEnvelopeAuthenticator authenticator = sharedTransportAuthenticator;
		if (authenticator == null) {
			authenticator = createSharedTransportAuthenticator(method);
			if (authenticator == null)
				throw new IllegalStateException("Shared transport authentication requested without a shared transport");
			sharedTransportAuthenticator = authenticator;
		}
		return authenticator;
	}

	private SharedTransportEnvelopeAuthenticator createSharedTransportAuthenticator(BungeeMethod configuredMethod) {
		MultiProxyMethod multiProxyMethod = MultiProxyMethod.getByName(getConfig().getMultiProxyMethod());
		boolean sharedTransportConfigured = configuredMethod == BungeeMethod.REDIS || configuredMethod == BungeeMethod.MQTT
				|| (getConfig().getMultiProxySupport() && multiProxyMethod == MultiProxyMethod.REDIS);
		if (!sharedTransportConfigured) return null;
		Mode mode = Mode.parse(getConfig().getSharedTransportAuthentication());
		try {
			return SharedTransportEnvelopeAuthenticator.load(
					getDataFolderPlugin().toPath().resolve("secretkey.key"), mode);
		} catch (IOException authenticationFailure) {
			throw new IllegalStateException("Shared Redis/MQTT transport authentication initialization failed",
					authenticationFailure);
		}
	}

	/** Reject invalid replacement transport keys and authentication settings before retiring this runtime. */
	public void validateReplacementTransportSecurity() {
		BungeeMethod configuredMethod = BungeeMethod.getByName(getConfig().getBungeeMethod());
		if (configuredMethod == null) configuredMethod = BungeeMethod.PLUGINMESSAGING;
		createSharedTransportAuthenticator(configuredMethod);
		checkSignerReplacement(createProxyOriginSigners(configuredMethod), getConfig().getProxyServerName());
		try {
			TransportEnvelopeEncryption.load(getDataFolderPlugin().toPath().resolve("secretkey.key"),
					TransportEnvelopeEncryption.Domain.PROXY_BACKEND, getConfig().getCommunicationEncryption());
		} catch (IOException encryptionFailure) {
			throw new IllegalStateException("Proxy communication encryption initialization failed", encryptionFailure);
		}
	}

	private void warnIfSharedTransportCompatibilityMode(SharedTransportEnvelopeAuthenticator authenticator) {
		if (authenticator != null && authenticator.mode() == Mode.COMPATIBILITY
				&& sharedTransportCompatibilityWarningLogged.compareAndSet(false, true)) log(
				"WARNING: SharedTransportAuthentication is COMPATIBILITY; unsigned Redis/MQTT messages are accepted during this rolling upgrade");
	}

	void acceptSharedTransportEnvelope(JsonEnvelope envelope, Domain domain, String destination,
			java.util.function.Consumer<JsonEnvelope> accepted) {
		SharedTransportEnvelopeAuthenticator authenticator;
		SharedTransportEnvelopeAuthenticator.Verification verification;
		JsonEnvelope decrypted;
		synchronized (transportSecurityLock) {
			authenticator = sharedTransportAuthenticatorLocked();
			verification = authenticator.verify(envelope, domain, destination);
			decrypted = verification.accepted() ? decryptCommunicationEnvelopeLocked(verification.envelope()) : null;
		}
		warnIfSharedTransportCompatibilityMode(authenticator);
		if (!verification.accepted()) {
			if (sharedTransportAuthenticationFailureLogged.compareAndSet(false, true)) log(
					"Shared transport message rejected by envelope authentication (" + verification.rejection() + ")");
			return;
		}
		if (decrypted != null) accepted.accept(decrypted);
	}

	private void dispatchDecryptedGlobalMessage(JsonEnvelope envelope) {
		GlobalMessageProxyHandler handler = globalMessageProxyHandler;
		if (handler == null) throw new IllegalStateException("Proxy message router is not ready");
		if (handler instanceof VotingPluginGlobalMessageProxyHandler votingPluginHandler) {
			votingPluginHandler.onDecryptedMessage(envelope);
		} else {
			handler.onMessage(envelope);
		}
	}

	private final class VotingPluginGlobalMessageProxyHandler extends GlobalMessageProxyHandler {
		@Override
		public void onMessage(JsonEnvelope envelope) {
			JsonEnvelope decrypted = decryptCommunicationEnvelope(envelope);
			if (decrypted != null) super.onMessage(decrypted);
		}

		void onDecryptedMessage(JsonEnvelope envelope) {
			super.onMessage(envelope);
		}

		@Override
		public void sendMessage(String server, int delay, JsonEnvelope envelope) {
			switch (method) {
			case MQTT:
				sendMqttEnvelopeServer(server, envelope);
				break;
			case MYSQL:
				sendMysqlEnvelopeServer(server, envelope);
				break;
			case PLUGINMESSAGING:
				sendPluginMessageServer(server, delay, envelope);
				break;
			case REDIS:
				sendRedisEnvelopeServer(server, envelope);
				break;
			case SOCKETS:
				sendSocketEnvelope(server, envelope);
				break;
			case HTTP:
				sendGenericHttpEnvelope(server, envelope);
				break;
			default:
				break;
			}
		}
	}

	public boolean sendRedisEnvelopeServer(String server, JsonEnvelope envelope) {
		return sendRedisEnvelopeServer(server, envelope, false);
	}

	private boolean sendRedisEnvelopeServer(String server, JsonEnvelope envelope, boolean useRetryCooldown) {
		JedisPool publisherPool = redisPublisherPool;
		if (publisherPool == null || (useRetryCooldown && System.currentTimeMillis() < redisPublisherRetryAfter)) {
			return false;
		}

		try (Jedis jedis = publisherPool.getResource()) {
			String channel;
			JsonEnvelope authenticated;
			synchronized (transportSecurityLock) {
				channel = VotingPluginRedisChannels.backend(getConfig().getRedisPrefix(), server);
				authenticated = sharedTransportAuthenticatorLocked().sign(signProxyOrigin(envelope,
						ProxyOriginEnvelopeSignature.Domain.REDIS, server), Domain.REDIS_PROXY_BACKEND,
						activeProxyName(), channel);
			}
			long subscribers = jedis.publish(channel, JsonEnvelopeCodec.encode(authenticated));
			redisPublisherRetryAfter = 0L;
			return subscribers > 0;
		} catch (Exception e) {
			if (useRetryCooldown) {
				// Standalone broadcasts remain queued, so their retries can be throttled safely.
				redisPublisherRetryAfter = System.currentTimeMillis() + 2000L;
			}
			debug(e.getMessage());
			return false;
		}
	}

	public boolean sendMqttEnvelopeServer(String server, JsonEnvelope envelope) {
		if (mqttHandler == null) {
			return false;
		}
		try {
			String topic = getConfig().getMqttPrefix() + "votingplugin/servers/" + server;
			JsonEnvelope authenticated;
			synchronized (transportSecurityLock) {
				authenticated = sharedTransportAuthenticatorLocked().sign(signProxyOrigin(envelope,
						ProxyOriginEnvelopeSignature.Domain.MQTT, server), Domain.MQTT_PROXY_BACKEND, activeProxyName(), topic);
			}
			mqttHandler.publishEnvelope(topic, authenticated);
			return true;
		} catch (Exception e) {
			if (getConfig().getDebug()) {
				e.printStackTrace();
			}
			return false;
		}
	}

	public boolean sendSocketEnvelopeServer(String server, JsonEnvelope envelope) {
		Map<String, Object> configuration = getConfig().getSpigotServerConfiguration(server);
		if (configuration == null) {
			return false;
		}
		String host = configuration.get("Host") instanceof String ? (String) configuration.get("Host") : "";
		int port = configuration.get("Port") instanceof Number ? ((Number) configuration.get("Port")).intValue() : 1298;
		if (host.isEmpty()) {
			return false;
		}

		String payload = JsonEnvelopeCodec.encode(encryptCommunicationEnvelope(envelope));
		String encoded = encryptionHandler != null ? encryptionHandler.encrypt(payload) : payload;
		try (Socket socket = new Socket()) {
			socket.connect(new InetSocketAddress(host, port), 2000);
			try (DataOutputStream output = new DataOutputStream(socket.getOutputStream())) {
				output.writeUTF(encoded);
				output.flush();
			}
			return true;
		} catch (Exception e) {
			debug(e.getMessage());
			return false;
		}
	}

	public void sendServerNameMessage() {
		for (String s : getAllAvailableServers()) {
			sendPluginMessageServer(s, 1, VotingPluginWire.serverName(s));
		}
	}

	/** Persist known outcomes without repeating an already accepted handoff. */
	private synchronized boolean flushPluginPartyOutcomes() {
		if (pluginPartyOutcomes.isEmpty()) return true;
		Map<UUID, Boolean> outcomes = new LinkedHashMap<>(pluginPartyOutcomes);
		try {
			getVoteCacheHandler().runVotePartyCacheTransaction(() -> {
				var before = getVoteCacheHandler().getPluginMessageVotePartyRewards();
				var after = before;
				for (var outcome : outcomes.entrySet()) {
					if (after.find(outcome.getKey()).isEmpty()) continue;
					after = outcome.getValue() ? after.without(outcome.getKey())
							: after.withState(outcome.getKey(), PendingPluginMessageVotePartyRewards.State.READY);
				}
				getVoteCacheHandler().setPluginMessageVotePartyRewards(after);
				try { saveVotePartyStateDurably(); }
				catch (IOException | RuntimeException failure) {
					getVoteCacheHandler().setPluginMessageVotePartyRewards(before);
					throw new IllegalStateException("Unable to persist plugin-message vote-party outcome", failure);
				}
			});
			outcomes.forEach((id, accepted) -> pluginPartyOutcomes.remove(id, accepted));
			return true;
		} catch (RuntimeException failure) {
			logSevere("Plugin-message vote-party outcome persistence is pending; no uncertain delivery will be replayed");
			return false;
		}
	}

	private synchronized boolean handoffPluginMessageVotePartyReward(
			PendingPluginMessageVotePartyRewards.Delivery expected) {
		if (!enabled || pluginMessageStopped || method != BungeeMethod.PLUGINMESSAGING) return false;
		Boolean known = pluginPartyOutcomes.get(expected.deliveryId());
		if (known != null) {
			flushPluginPartyOutcomes();
			return known;
		}
		String routingServer = resolveVotePartyRoutingServer(expected.server());
		if (!isSomeoneOnlineServerForVoteRouting(routingServer)) return false;
		byte[] frame = encodePluginMessage(VotingPluginWire.votePartyBungee());
		if (frame == null) return false;
		boolean[] retireControl = { false };
		try {
			getVoteCacheHandler().runVotePartyCacheTransaction(() -> {
				var before = getVoteCacheHandler().getPluginMessageVotePartyRewards();
				var current = before.find(expected.deliveryId()).orElse(null);
				if (current == null) { retireControl[0] = true; return; }
				if (!current.batchId().equals(expected.batchId()) || !current.server().equals(expected.server()))
					throw new IllegalStateException("Conflicting plugin-message vote-party identity");
				if (current.state() == PendingPluginMessageVotePartyRewards.State.HANDOFF_FENCED) {
					reportPluginPartyFence(current.deliveryId());
					retireControl[0] = true;
					return;
				}
				getVoteCacheHandler().setPluginMessageVotePartyRewards(before.withState(current.deliveryId(),
						PendingPluginMessageVotePartyRewards.State.HANDOFF_FENCED));
				try { saveVotePartyStateDurably(); }
				catch (IOException | RuntimeException failure) {
					getVoteCacheHandler().setPluginMessageVotePartyRewards(before);
					throw new IllegalStateException("Unable to fence plugin-message vote-party handoff", failure);
				}
				boolean accepted;
				try {
					accepted = sendPluginMessageData(routingServer,
							getConfig().getPluginMessageChannel().toLowerCase(Locale.ROOT), frame, false);
				} catch (RuntimeException ambiguous) {
					reportPluginPartyFence(current.deliveryId());
					retireControl[0] = true;
					return;
				}
				pluginPartyOutcomes.put(current.deliveryId(), accepted);
				flushPluginPartyOutcomes();
				retireControl[0] = accepted;
			});
		} catch (RuntimeException failure) {
			logSevere("Plugin-message vote-party delivery remains owned by its durable cache");
		}
		return retireControl[0];
	}

	private void reportPluginPartyFence(UUID id) {
		if (reportedPluginPartyFences.add(id))
			logSevere("A plugin-message vote-party handoff has an uncertain outcome; retained for reconciliation without automatic replay");
	}

	private synchronized void retryPluginMessageVotePartyRewards(String onlyServer) {
		if (!enabled || pluginMessageStopped || method != BungeeMethod.PLUGINMESSAGING) return;
		if (!flushPluginPartyOutcomes()) { scheduleVotePartyDeliveryRetry(); return; }
		try {
			var pending = getVoteCacheHandler().getPluginMessageVotePartyRewards();
			reportedPluginPartyFences.retainAll(pending.deliveries().stream()
					.map(PendingPluginMessageVotePartyRewards.Delivery::deliveryId).collect(java.util.stream.Collectors.toSet()));
			Set<String> attempted = new HashSet<>();
			for (var delivery : pending.deliveries()) {
				if (delivery.state() == PendingPluginMessageVotePartyRewards.State.HANDOFF_FENCED) {
					reportPluginPartyFence(delivery.deliveryId());
					continue;
				}
				if (onlyServer != null && !delivery.server().equalsIgnoreCase(onlyServer)) continue;
				if (!attempted.add(delivery.server())) continue;
				pluginMessageDispatcher.trySend(delivery.server(), () -> handoffPluginMessageVotePartyReward(delivery));
			}
			scheduleVotePartyDeliveryRetry();
		} catch (RuntimeException failure) {
			logSevere("Plugin-message vote-party cache is unavailable; delivery remains deferred");
		}
	}

	private void stageDirectPluginMessageVoteParty(String server) {
		if (!enabled || pluginMessageStopped || encodePluginMessage(VotingPluginWire.votePartyBungee()) == null) return;
		if (!flushPluginPartyOutcomes()) return;
		try {
			getVoteCacheHandler().runVotePartyCacheTransaction(() -> {
				var before = getVoteCacheHandler().getPluginMessageVotePartyRewards();
				var delivery = new PendingPluginMessageVotePartyRewards.Delivery(UUID.randomUUID(), UUID.randomUUID(),
						server, PendingPluginMessageVotePartyRewards.State.READY);
				getVoteCacheHandler().setPluginMessageVotePartyRewards(before.with(delivery));
				try { saveVotePartyStateDurably(); }
				catch (IOException | RuntimeException failure) {
					getVoteCacheHandler().setPluginMessageVotePartyRewards(before);
					throw new IllegalStateException("Unable to persist plugin-message vote-party intent", failure);
				}
			});
			retryPluginMessageVotePartyRewards(server);
		} catch (RuntimeException failure) {
			logSevere("Plugin-message vote-party intent could not be admitted; no handoff attempted");
		}
	}

	public synchronized void sendVoteParty(String server) {
		if (!isSomeoneOnlineServerForVoteRouting(server)) return;
        if (method == BungeeMethod.PLUGINMESSAGING) {
            stageDirectPluginMessageVoteParty(server);
            return;
        }
		if (method != BungeeMethod.HTTP) {
			globalMessageProxyHandler.sendMessage(server, 1, VotingPluginWire.votePartyBungee());
			return;
		}
		Collection<String> pending = getVoteCachePendingVotePartyRewardIds(server);
		if (pending != null && pending.size() >= MAX_PENDING_VOTE_PARTY_REWARDS) {
			logSevere("HTTP vote-party reward backlog is full for " + server);
			return;
		}
		String deliveryId = UUID.randomUUID().toString();
		// Persist intent before the bounded HTTP queue is attempted. A rejection or
		// restart therefore leaves a retryable reward instead of silently losing it.
		setVoteCachePendingVotePartyReward(server, deliveryId, true);
		try {
			saveVotePartyStateDurably();
		} catch (IOException failure) {
			setVoteCachePendingVotePartyReward(server, deliveryId, false);
			throw new IllegalStateException("Unable to persist HTTP vote-party reward", failure);
		}
		retryPendingVotePartyRewards();
	}

	protected synchronized void retryPendingVotePartyRewards() {
		if (!enabled || method != BungeeMethod.HTTP) return;
		boolean retryRequired = false;
		Collection<String> servers = getVoteCachePendingVotePartyServers();
		if (servers == null) return;
		for (String server : new ArrayList<>(servers)) {
			Collection<String> pendingIds = getVoteCachePendingVotePartyRewardIds(server);
			if (pendingIds == null || pendingIds.isEmpty()) continue;
			String routingServer = resolveVotePartyRoutingServer(server);
			for (String deliveryId : new ArrayList<>(pendingIds)) {
				if (!isSomeoneOnlineServerForVoteRouting(routingServer)
						|| !sendHttpEnvelope(routingServer, deliveryId, VotingPluginWire.votePartyBungee())) {
					retryRequired = true;
					break;
				}
				retryRequired = true;
			}
		}
		if (retryRequired) scheduleVotePartyDeliveryRetry();
	}

	protected synchronized boolean retryPendingVotePartyProxyEffects() {
		if (!enabled) return true;
		if (votePartyProxyCommandInFlight != 0L) return false;
		if (votePartyProxyCommandCompletedUnpersisted
				&& !quarantineInFlightVotePartyProxyCommandForReplacement()) {
			scheduleVotePartyDeliveryRetry();
			return false;
		}
		PendingVotePartyProxyEffects pending;
		try {
			pending = getVoteCachePendingVotePartyProxyEffects();
		} catch (RuntimeException invalid) {
			logSevere("Pending HTTP vote-party proxy effects are invalid; retaining them without execution");
			return false;
		}
		while (!pending.isEmpty()) {
			PendingVotePartyProxyEffects remaining;
			try {
				if (!pending.broadcast().isEmpty()) {
					broadcast(pending.broadcast());
					remaining = new PendingVotePartyProxyEffects("", pending.commands());
				} else {
					CompletableFuture<Void> execution = runVotePartyConsoleCommand(pending.commands().get(0));
					remaining = new PendingVotePartyProxyEffects("", pending.commands().subList(1, pending.commands().size()));
					if (!execution.isDone()) {
						long attempt = ++votePartyProxyCommandAttemptSequence;
						if (attempt == 0L) attempt = ++votePartyProxyCommandAttemptSequence;
						long commandAttempt = attempt;
						votePartyProxyCommandInFlight = commandAttempt;
						votePartyProxyCommandExecution = execution;
						votePartyProxyCommandCompletedUnpersisted = false;
						PendingVotePartyProxyEffects expected = pending;
						PendingVotePartyProxyEffects completed = remaining;
						execution.whenComplete((ignored, failure) ->
								completeVotePartyProxyCommand(commandAttempt, expected, completed, failure));
						long scheduledAttempt = commandAttempt;
						try {
							scheduleVotePartyProxyCommandTimeout(() ->
									quarantineTimedOutVotePartyProxyCommand(scheduledAttempt, expected, completed, execution));
						} catch (RuntimeException unavailable) {
							logSevere("Unable to schedule the HTTP vote-party command liveness fence; the command remains pending");
						}
						return false;
					}
					execution.join();
				}
			} catch (RuntimeException failure) {
				logSevere("A committed HTTP vote-party proxy effect failed and remains pending for retry");
				scheduleVotePartyDeliveryRetry();
				return false;
			}

			if (!persistVotePartyProxyEffectProgress(pending, remaining)) return false;
			pending = remaining;
		}
		return true;
	}

	private void completeVotePartyProxyCommand(long attempt, PendingVotePartyProxyEffects expected,
			PendingVotePartyProxyEffects remaining, Throwable failure) {
		synchronized (this) {
			if (votePartyProxyCommandInFlight != attempt) return;
			votePartyProxyCommandInFlight = 0L;
			votePartyProxyCommandExecution = null;
			if (failure != null) {
				logSevere("A committed HTTP vote-party proxy command failed and remains pending for retry");
				if (enabled) scheduleVotePartyDeliveryRetry();
				return;
			}
			PendingVotePartyProxyEffects current;
			try {
				current = getVoteCachePendingVotePartyProxyEffects();
			} catch (RuntimeException invalid) {
				logSevere("Pending HTTP vote-party proxy effects became invalid while a command was running");
				return;
			}
			if (!current.equals(expected)) {
				logSevere("Pending HTTP vote-party proxy effects changed while a command was running; progress was not advanced");
				return;
			}
			if (!persistVotePartyProxyEffectProgress(expected, remaining)) {
				votePartyProxyCommandCompletedUnpersisted = true;
				if (!enabled) quarantineInFlightVotePartyProxyCommandForReplacement();
				return;
			}
			votePartyProxyCommandCompletedUnpersisted = false;
			if (enabled && retryPendingVotePartyProxyEffects()) {
				if (method == BungeeMethod.HTTP) retryPendingVotePartyRewards();
				if (votePartyVotes >= currentVotePartyVotesRequired) checkVoteParty();
			}
		}
	}

	private void quarantineTimedOutVotePartyProxyCommand(long attempt, PendingVotePartyProxyEffects expected,
			PendingVotePartyProxyEffects remaining, CompletableFuture<Void> execution) {
		synchronized (this) {
			if (!enabled || execution.isDone() || votePartyProxyCommandInFlight != attempt) return;
			PendingVotePartyProxyEffects current;
			PendingVotePartyProxyEffects previousQuarantine;
			try {
				current = getVoteCachePendingVotePartyProxyEffects();
				previousQuarantine = getVoteCacheQuarantinedVotePartyProxyEffects();
			} catch (RuntimeException invalid) {
				logSevere("Pending HTTP vote-party proxy effects became invalid while a command was running");
				return;
			}
			if (!current.equals(expected)) {
				logSevere("Pending HTTP vote-party proxy effects changed while a command was running; the attempt remains fenced");
				return;
			}
			PendingVotePartyProxyEffects quarantine;
			try {
				java.util.List<String> commands = new java.util.ArrayList<>(previousQuarantine.commands());
				commands.add(expected.commands().get(0));
				quarantine = new PendingVotePartyProxyEffects(previousQuarantine.broadcast(), commands);
			} catch (RuntimeException full) {
				logSevere("HTTP vote-party command quarantine is full; the uncertain command remains fenced");
				return;
			}
			setVoteCacheQuarantinedVotePartyProxyEffects(quarantine);
			setVoteCachePendingVotePartyProxyEffects(remaining);
			try {
				saveVotePartyStateDurably();
			} catch (IOException | RuntimeException failure) {
				setVoteCacheQuarantinedVotePartyProxyEffects(previousQuarantine);
				setVoteCachePendingVotePartyProxyEffects(expected);
				logSevere("Unable to durably quarantine an uncertain HTTP vote-party command; the attempt remains fenced");
				return;
			}
			votePartyProxyCommandInFlight = 0L;
			votePartyProxyCommandExecution = null;
			logSevere("An HTTP vote-party proxy command did not complete within 60 seconds and was durably quarantined without retry");
			if (retryPendingVotePartyProxyEffects()) {
				if (method == BungeeMethod.HTTP) retryPendingVotePartyRewards();
				if (votePartyVotes >= currentVotePartyVotesRequired) checkVoteParty();
			}
		}
	}

	protected synchronized boolean quarantineInFlightVotePartyProxyCommandForReplacement() {
		if (votePartyProxyCommandInFlight == 0L && !votePartyProxyCommandCompletedUnpersisted) return true;
		PendingVotePartyProxyEffects pending;
		PendingVotePartyProxyEffects previousQuarantine;
		try {
			pending = getVoteCachePendingVotePartyProxyEffects();
			previousQuarantine = getVoteCacheQuarantinedVotePartyProxyEffects();
			if (pending.commands().isEmpty()) return false;
			java.util.List<String> commands = new java.util.ArrayList<>(previousQuarantine.commands());
			commands.add(pending.commands().get(0));
			PendingVotePartyProxyEffects quarantine = new PendingVotePartyProxyEffects(previousQuarantine.broadcast(), commands);
			PendingVotePartyProxyEffects remaining = new PendingVotePartyProxyEffects("",
					pending.commands().subList(1, pending.commands().size()));
			setVoteCacheQuarantinedVotePartyProxyEffects(quarantine);
			setVoteCachePendingVotePartyProxyEffects(remaining);
			try {
				saveVotePartyStateDurably();
			} catch (IOException | RuntimeException failure) {
				setVoteCacheQuarantinedVotePartyProxyEffects(previousQuarantine);
				setVoteCachePendingVotePartyProxyEffects(pending);
				return false;
			}
			votePartyProxyCommandInFlight = 0L;
			votePartyProxyCommandExecution = null;
			votePartyProxyCommandCompletedUnpersisted = false;
			logSevere("An in-flight HTTP vote-party proxy command was durably quarantined for runtime replacement");
			return true;
		} catch (RuntimeException invalid) {
			return false;
		}
	}

	/** Gives an executing platform command a bounded chance to finish and persist progress before final teardown. */
	protected void awaitInFlightVotePartyProxyCommand() {
		CompletableFuture<Void> execution = votePartyProxyCommandExecution;
		if (execution == null || execution.isDone()) return;
		try {
			execution.get(5, TimeUnit.SECONDS);
		} catch (java.util.concurrent.ExecutionException ignored) {
			// The completion callback retains failed commands for retry.
		} catch (java.util.concurrent.TimeoutException timeout) {
			logSevere("Timed out waiting for an in-flight HTTP vote-party command during final shutdown");
		} catch (InterruptedException interrupted) {
			Thread.currentThread().interrupt();
			logSevere("Interrupted while waiting for an in-flight HTTP vote-party command during final shutdown");
		}
	}

	private boolean persistVotePartyProxyEffectProgress(PendingVotePartyProxyEffects previous,
			PendingVotePartyProxyEffects remaining) {
		setVoteCachePendingVotePartyProxyEffects(remaining);
		try {
			saveVotePartyStateDurably();
			return true;
		} catch (IOException | RuntimeException failure) {
			// Execution succeeded, but its progress was not durably confirmed. Restoring
			// the marker gives at-least-once recovery rather than silently skipping it.
			setVoteCachePendingVotePartyProxyEffects(previous);
			logSevere("Unable to persist HTTP vote-party proxy-effect progress; the effect remains pending");
			scheduleVotePartyDeliveryRetry();
			return false;
		}
	}

	private String resolveVotePartyRoutingServer(String canonicalServer) {
		for (String configuredServer : getAllAvailableServers()) {
			if (configuredServer.equalsIgnoreCase(canonicalServer)) return configuredServer;
		}
		return canonicalServer;
	}

	protected synchronized void acknowledgeVotePartyDelivery(String server, String deliveryId) throws IOException {
		Collection<String> pendingServers = getVoteCachePendingVotePartyServers();
		if (pendingServers == null) return;
		for (String pendingServer : new ArrayList<>(pendingServers)) {
			if (!pendingServer.equalsIgnoreCase(server)) continue;
			Collection<String> pending = getVoteCachePendingVotePartyRewardIds(pendingServer);
			if (pending == null || !pending.contains(deliveryId)) return;
			setVoteCachePendingVotePartyReward(pendingServer, deliveryId, false);
			try {
				saveVotePartyStateDurably();
			} catch (IOException | RuntimeException failure) {
				setVoteCachePendingVotePartyReward(pendingServer, deliveryId, true);
				if (failure instanceof IOException ioFailure) throw ioFailure;
				throw (RuntimeException) failure;
			}
			return;
		}
	}

	private void scheduleVotePartyDeliveryRetry() {
		if (!enabled || votePartyDeliveryRetryScheduled || getScheduler() == null) return;
		boolean pendingProxyEffects;
		try {
			pendingProxyEffects = !getVoteCachePendingVotePartyProxyEffects().isEmpty();
		} catch (RuntimeException invalid) {
			logSevere("Pending HTTP vote-party proxy effects are invalid; automatic execution is disabled");
			return;
		}
		Collection<String> pendingServers = method == BungeeMethod.HTTP ? getVoteCachePendingVotePartyServers() : null;
		boolean pendingPluginRewards = !pluginPartyOutcomes.isEmpty();
		if (method == BungeeMethod.PLUGINMESSAGING) {
			try {
				pendingPluginRewards |= getVoteCacheHandler().getPluginMessageVotePartyRewards().deliveries().stream()
						.anyMatch(delivery -> delivery.state() == PendingPluginMessageVotePartyRewards.State.READY);
			} catch (RuntimeException invalid) {
				logSevere("Plugin-message vote-party cache is unavailable; automatic execution is deferred");
			}
		}
		if (!pendingPluginRewards && !pendingProxyEffects && (pendingServers == null || pendingServers.isEmpty())) return;
		votePartyDeliveryRetryScheduled = true;
		try {
			getScheduler().schedule(() -> {
				synchronized (VotingPluginProxy.this) { votePartyDeliveryRetryScheduled = false; }
				retryPluginMessageVotePartyRewards(null);
				if (retryPendingVotePartyProxyEffects()) {
					if (method == BungeeMethod.HTTP) retryPendingVotePartyRewards();
					if (votePartyVotes >= currentVotePartyVotesRequired) checkVoteParty();
				}
			}, 5, TimeUnit.SECONDS);
		} catch (RuntimeException failure) {
			votePartyDeliveryRetryScheduled = false;
			debug("Unable to schedule HTTP vote-party reward retry: " + failure.getMessage());
		}
	}

	public synchronized void setCurrentVotePartyVotes(int amount) {
		votePartyVotes = amount;
		setVoteCacheVotePartyCurrentVotes(amount);
		debug("Current vote party total: " + votePartyVotes);
	}

	public abstract void setVoteCacheLastUpdated();

	public abstract void setVoteCachePrevDay(int day);

	public abstract void setVoteCachePrevMonth(String text);

	public abstract void setVoteCachePrevWeek(int week);

	public abstract void setVoteCacheVoteCacheIgnoreTime(boolean ignore);

	public abstract void setVoteCacheVotePartyCurrentVotes(int votes);

	public abstract void setVoteCacheVotePartyIncreaseVotesRequired(int votes);

	public abstract void setVoteCachePendingVotePartyReward(String server, String deliveryId, boolean pending);

	public abstract void setVoteCachePendingVotePartyProxyEffects(PendingVotePartyProxyEffects effects);

	public abstract void setVoteCacheQuarantinedVotePartyProxyEffects(PendingVotePartyProxyEffects effects);

	public void status() {
		for (String s : getAllAvailableServers()) {
			if (!isSomeoneOnlineServerForVoteRouting(s)) {
				log("No players on server " + s + " to send test status message, please retest with someone online");
			} else {
				log("Sending request for status message on " + s);
				globalMessageProxyHandler.sendMessage(s, 1, VotingPluginWire.status(s));
			}
		}
	}

	/** Runs a correlated, non-vote round trip over the active backend transport. */
	public CompletableFuture<CommunicationTestResult> testBackendCommunication(String requestedServer,
			long timeoutMillis) {
		String server = requestedServer == null ? "" : requestedServer.trim();
		BungeeMethod activeMethod = method;
		if (server.isEmpty() || !getAllAvailableServers().contains(server)) {
			return CompletableFuture.completedFuture(CommunicationTestResult.failure(server, activeMethod,
					"UNKNOWN_BACKEND", "The backend is not configured on this proxy"));
		}
		if (activeMethod == null || globalMessageProxyHandler == null) {
			return CompletableFuture.completedFuture(CommunicationTestResult.failure(server, activeMethod,
					"TRANSPORT_UNAVAILABLE", "The proxy communication transport is not running"));
		}
		if (activeMethod == BungeeMethod.PLUGINMESSAGING && !isSomeoneOnlineServerForVoteRouting(server)) {
			return CompletableFuture.completedFuture(CommunicationTestResult.failure(server, activeMethod,
					"PLAYER_REQUIRED", "Plugin messaging requires an online player on the selected backend"));
		}
		ScheduledExecutorService scheduler = getScheduler();
		if (scheduler == null) {
			return CompletableFuture.completedFuture(CommunicationTestResult.failure(server, activeMethod,
					"TRANSPORT_UNAVAILABLE", "The proxy scheduler is not running"));
		}
		long boundedTimeout = Math.max(500L, Math.min(timeoutMillis, 30000L));
		UUID requestId = UUID.randomUUID();
		CompletableFuture<CommunicationTestResult> result = new CompletableFuture<>();
		PendingCommunicationTest pending = new PendingCommunicationTest(server, activeMethod, System.nanoTime(), result);
		pendingCommunicationTests.put(requestId, pending);
		result.whenComplete((ignored, failure) -> pendingCommunicationTests.remove(requestId, pending));
		try {
			if (!sendCommunicationTestEnvelopeNow(server, VotingPluginWire.status(server, requestId))) {
				result.complete(CommunicationTestResult.failure(server, activeMethod, "TRANSPORT_UNAVAILABLE",
						"The active transport could not accept the communication test"));
				return result;
			}
			scheduler.schedule(() -> result.complete(CommunicationTestResult.failure(server, activeMethod,
					"TIMEOUT", "No correlated reply arrived before the timeout")), boundedTimeout, TimeUnit.MILLISECONDS);
		} catch (RuntimeException failure) {
			result.complete(CommunicationTestResult.failure(server, activeMethod, "SEND_FAILED",
					"The proxy could not send the communication test"));
		}
		return result;
	}

	/** Sends a diagnostic immediately and reports whether the active transport accepted it. */
	protected boolean sendCommunicationTestEnvelopeNow(String server, JsonEnvelope envelope) {
		return sendProxyBroadcastEnvelopeNow(server, envelope);
	}

	protected void handleStatusOkay(JsonEnvelope message) {
		String server = message.getFields().getOrDefault(VotingPluginWire.K_SERVER, "");
		String request = message.getFields().getOrDefault(VotingPluginWire.K_REQUEST_ID, "");
		if (request.isEmpty()) {
			log("Status okay for " + server);
			return;
		}
		UUID requestId;
		try {
			requestId = UUID.fromString(request);
		} catch (IllegalArgumentException ignored) {
			debug("Ignored status reply with an invalid request ID from " + server);
			return;
		}
		PendingCommunicationTest pending = pendingCommunicationTests.get(requestId);
		if (pending == null || !pending.server().equals(server)) {
			debug("Ignored unexpected status reply from " + server);
			return;
		}
		long roundTripMillis = Math.max(0L,
				TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - pending.startedAtNanos()));
		pending.result().complete(CommunicationTestResult.success(server, pending.method(), roundTripMillis));
	}

	private void cancelCommunicationTests(String message) {
		pendingCommunicationTests.forEach((requestId, pending) -> pending.result().complete(
				CommunicationTestResult.failure(pending.server(), pending.method(), "TRANSPORT_STOPPED", message)));
		pendingCommunicationTests.clear();
	}

	public record CommunicationTestResult(boolean success, String code, String message, String server,
			String method, long roundTripMillis) {
		private static CommunicationTestResult success(String server, BungeeMethod method, long roundTripMillis) {
			return new CommunicationTestResult(true, "OK", "Backend replied over the active transport", server,
					method == null ? "" : method.name(), roundTripMillis);
		}

		private static CommunicationTestResult failure(String server, BungeeMethod method, String code, String message) {
			return new CommunicationTestResult(false, code, message, server,
					method == null ? "" : method.name(), -1L);
		}
	}

	private record PendingCommunicationTest(String server, BungeeMethod method, long startedAtNanos,
			CompletableFuture<CommunicationTestResult> result) { }

	private boolean sendVoteDelayRejected(UUID voteId, String player, String uuid, String service,
			boolean playerOnline, String playerServer) {
		if (!playerOnline || playerServer == null || !getAllAvailableServers().contains(playerServer)) {
			debug("Not sending vote delay rejection for " + player + " because the player is offline");
			return true;
		}

		JsonEnvelope envelope = VotingPluginWire.voteDelayRejected(player, uuid, service, true, voteId);
		return sendVoteEnvelopeAccepted(playerServer, 1, envelope);
	}

	/** Finish a notification-only row without blocking normal rollover work. */
	private boolean finishRejectedQueueRow(VoteTimeQueue rejection) {
		if (retryDelayRejectedVote(rejection, true) != QueuedVoteResult.TERMINAL) return false;
		UUID voteId = rejection.getVoteId();
		if (!rejection.getMultiProxyOrigin().isBlank()) {
			if (!getVoteCacheHandler().hasMultiProxyVoteCompletion(voteId)
					&& !getVoteCacheHandler().markMultiProxyVoteCompletedDurably(voteId)) return false;
			acknowledgeCompletedMultiProxyVote(voteId, rejection.getMultiProxyOrigin());
		}
		if (!getVoteCacheHandler().removeTimeVote(rejection)) return false;
		getVoteCacheHandler().clearTimeVoteCompletion(rejection);
		return true;
	}

	private boolean hasAdmittedDelayRejection(VoteTimeQueue rejection) {
		ReliableVoteDeliveryOutbox outbox = reliableVoteDeliveryOutbox;
		if (outbox == null) return false;
		for (ReliableVoteDeliveryOutbox.Entry entry : outbox.snapshot()) {
			if (!VotingPluginWire.SUB_VOTE_DELAY_REJECTED.equals(entry.envelope().getSubChannel())) continue;
			Map<String, String> fields = entry.envelope().getFields();
			if (rejection.getVoteId().toString().equals(fields.get(VotingPluginWire.K_VOTE_ID))
					&& java.util.Objects.equals(rejection.getService(), fields.get(VotingPluginWire.K_SERVICE))
					&& java.util.Objects.equals(rejection.getUuid(), fields.get(VotingPluginWire.K_UUID))) return true;
		}
		return false;
	}

	/** Retries only the notice for an already rejected occurrence, never its vote effects. */
	private QueuedVoteResult retryDelayRejectedVote(VoteTimeQueue rejection, boolean durableOwner) {
		UUID voteId = rejection.getVoteId();
		if (!durableOwner) {
			// addTimeVoteToCache treats duplicate IDs as success without updating them.
			// Reuse the actual row so an older retained occurrence cannot lose the rejection fence.
			VoteTimeQueue retained = findQueuedVote(voteId);
			if (retained != null) {
				if (!retained.isDelayRejected()) {
					retained.setUuid(rejection.getUuid());
					retained.markDelayRejected();
				}
				return retryDelayRejectedVote(retained, true);
			}
		}
		// Older persisted rejected rows may still carry obsolete broadcast delivery IDs.
		if (rejection.clearRejectedBroadcastIds()) rejection.setDeliveryStateDirty(true);
		if (durableOwner && rejection.isDeliveryStateDirty() && !persistTimeVoteDelivery(rejection)) {
			return QueuedVoteResult.RETRY;
		}
		if (rejection.isProcessed()) {
			liveVoteRetries.remove(voteId);
			return QueuedVoteResult.TERMINAL;
		}
		String player = getProperName(rejection.getUuid(), rejection.getName());
		boolean online = isPlayerOnlineForVoteRouting(player);
		String server = online ? getCurrentPlayerServerForVoteRouting(player) : null;
		// A restart can leave the timed row unprocessed while its notice already owns
		// an outbox entry. Do not admit a second notice if the player changed servers.
		if (hasAdmittedDelayRejection(rejection)
				|| sendVoteDelayRejected(voteId, player, rejection.getUuid(), rejection.getService(), online, server)) {
			if (durableOwner) {
				// Persist completion before deletion so a failed delete cannot resend the notice.
				rejection.setProcessed(true);
				rejection.setMultiProxyCompletionPending(!rejection.getMultiProxyOrigin().isBlank());
				rejection.setDeliveryStateDirty(true);
				if (!persistTimeVoteDelivery(rejection)) return QueuedVoteResult.RETRY;
			}
			liveVoteRetries.remove(voteId);
			return QueuedVoteResult.TERMINAL;
		}
		if (durableOwner) {
			// The durable row owns this notification, even while its backend is unavailable.
			releaseDurablyRetainedDelayRejection(rejection);
			scheduleTimeVoteRetry(true);
			return QueuedVoteResult.RETRY_NONBLOCKING;
		}
		VoteCacheHandler cache = getVoteCacheHandler();
		if (cache != null && cache.addTimeVoteToCache(rejection)) {
			rejection.setDeliveryStateDirty(false);
			liveVoteRetries.remove(voteId);
			scheduleTimeVoteRetry(true);
			// The live caller may finish: the durable row now owns notification delivery.
			return QueuedVoteResult.TERMINAL;
		}
		return QueuedVoteResult.RETRY;
	}

	/** Local admission evidence covers the name, so valid evidence is issued again for the new one. */
	private JsonEnvelope withPlayerName(JsonEnvelope envelope, String playerName) {
		var vote = VotingPluginWire.readVote(envelope);
		if (playerName == null || playerName.equals(vote.player)) return envelope;
		Map<String, String> fields = new HashMap<>(envelope.getFields());
		VoteTotalsSnapshot totals = VoteTotalsSnapshot.parseStorage(vote.totals);
		// Evidence that does not match the queued vote stays as it is and is refused when signing.
		if (hasLocalOriginProof(vote.voteId, vote.player, vote.uuid, vote.service, vote.time, vote.realVote,
				vote.wasOnlineKnown, vote.wasOnline, vote.delayValidationKnown, vote.delayValidated, totals)) {
			stampLocalOriginTotals(vote.voteId, playerName, vote.uuid, vote.service, vote.time, vote.realVote,
					vote.wasOnlineKnown, vote.wasOnline, vote.delayValidationKnown, vote.delayValidated, totals, true);
			String occurrence = vote.totals.substring(VoteOccurrenceMetadata.stripCanonicalSuffix(vote.totals).length());
			fields.put(VotingPluginWire.K_TOTALS, totals.toStorageString() + occurrence);
		}
		fields.put(VotingPluginWire.K_PLAYER, playerName);
		return new JsonEnvelope(envelope.getSubChannel(), envelope.getSchema(), fields);
	}

	private JsonEnvelope cachedVoteEnvelope(OfflineBungeeVote vote, boolean online, boolean broadcast,
			int num, int numberOfVotes) {
		// Older cache rows may have been timestamped by an intermediate receiver.
		// Preserve their normal time, but do not invent date occurrence provenance.
		String payload = VoteOccurrenceMetadata.store(vote.getText(), vote.getCanonicalOccurrenceTime());
		if (vote.hasCachedVoteBatch()) {
			num = vote.getCachedBatchNumber();
			numberOfVotes = vote.getCachedBatchSize();
		}
		String playerName = vote.getPlayerName();
		JsonEnvelope envelope;
		if (vote.isDelayValidationKnown()) {
			envelope = online
					? VotingPluginWire.voteOnline(playerName, vote.getUuid(), vote.getService(), vote.getTime(),
							resolveCachedWasOnline(vote), vote.isRealVote(), payload, vote.getVoteId(),
							getConfig().getBungeeManageTotals(), broadcast, num, numberOfVotes, vote.isDelayValidated())
					: VotingPluginWire.vote(playerName, vote.getUuid(), vote.getService(), vote.getTime(),
							resolveCachedWasOnline(vote), vote.isRealVote(), payload, vote.getVoteId(),
							getConfig().getBungeeManageTotals(), broadcast, num, numberOfVotes, vote.isDelayValidated());
		} else {
			envelope = online
					? VotingPluginWire.voteOnline(playerName, vote.getUuid(), vote.getService(), vote.getTime(),
							resolveCachedWasOnline(vote), vote.isRealVote(), payload, vote.getVoteId(),
							getConfig().getBungeeManageTotals(), broadcast, num, numberOfVotes)
					: VotingPluginWire.vote(playerName, vote.getUuid(), vote.getService(), vote.getTime(),
							resolveCachedWasOnline(vote), vote.isRealVote(), payload, vote.getVoteId(),
							getConfig().getBungeeManageTotals(), broadcast, num, numberOfVotes);
		}
		envelope = withPlayerName(envelope, currentPlayerName(vote));
		// A cache entry is only known to have passed the proxy's delay gate when
		// that decision was persisted with it. Unknown legacy entries must still
		// be checked by the receiving backend.
		if (!vote.isQueueClassificationKnown()) return VotingPluginWire.legacyUnclassifiedDelivery(envelope);
		return vote.isDelayValidationKnown() && vote.isDelayValidated()
				? VotingPluginWire.queuedDelivery(envelope) : envelope;
	}

	public String getWaitUntilDelaySiteFromService(String service) {
		for (String site : getConfig().getWaitUntilVoteDelaySites()) {
			if (getConfig().getWaitUntilVoteDelayService(site).equalsIgnoreCase(service)) {
				return site;
			}
		}
		return "";
	}

	private long getLastVotesTime(String uuid, ArrayList<Column> cols, String site, String service, String player,
			boolean includeTimeChangeQueue) {
		long mostRecentTime = 0;

		if (getVoteCacheHandler().hasOnlineVotes(uuid)) {
			ArrayList<OfflineBungeeVote> onlineVotes = getVoteCacheHandler().getOnlineVotes(uuid);
			for (OfflineBungeeVote vote : onlineVotes) {
				if (vote.getService().equalsIgnoreCase(service)) {
					mostRecentTime = Math.max(mostRecentTime, vote.getTime());
				}
			}
		}

		for (String server : getAllAvailableServers()) {
			for (OfflineBungeeVote vote : getVoteCacheHandler().getVotes(server)) {
				if (vote.getUuid().equals(uuid) && vote.getService().equalsIgnoreCase(service)) {
					mostRecentTime = Math.max(mostRecentTime, vote.getTime());
				}
			}
		}

		if (includeTimeChangeQueue && player != null) {
			for (VoteTimeQueue queuedVote : getVoteCacheHandler().getTimeChangeQueue()) {
				if (!queuedVote.isDelayRejected() && queuedVote.getName().equalsIgnoreCase(player)
						&& queuedVote.getService().equalsIgnoreCase(service)) {
					mostRecentTime = Math.max(mostRecentTime, queuedVote.getTime());
				}
			}
		}

		for (Column d : cols) {
			if (d.getName().equalsIgnoreCase("LastVotes")) {
				DataValue value = d.getValue();
				String[] list = value.getString().split("%line%");
				for (String str : list) {
					String[] data = str.split("//");
					if (data[0].equalsIgnoreCase(site)) {
						mostRecentTime = Math.max(mostRecentTime, Long.valueOf(data[1]));
					}
				}
			}
		}
		return mostRecentTime;
	}

	public boolean checkVoteDelay(String uuid, String service, ArrayList<Column> data) {
		return checkVoteDelay(uuid, null, service, data, false);
	}

	/**
	 * Checks the configured vote delay, optionally including accepted votes waiting
	 * for a GlobalData time change to finish.
	 *
	 * @param uuid player UUID
	 * @param player player name used by the time-change queue
	 * @param service vote service
	 * @param data current player data
	 * @param includeTimeChangeQueue whether queued votes reserve their delay slot
	 * @return true when the vote may be accepted
	 */
	public boolean checkVoteDelay(String uuid, String player, String service, ArrayList<Column> data,
			boolean includeTimeChangeQueue) {
		String site = getWaitUntilDelaySiteFromService(service);
		if (site.isEmpty()) {
			debug("No service site set for " + service + ", skipping vote delay check");
			return true;
		}

		int voteDelay = getConfig().getWaitUntilVoteDelayVoteDelay(site);
		int voteDelayMin = getConfig().getWaitUntilVoteDelayVoteDelayMin(site);

		long lastVote = getLastVotesTime(uuid, data, site, service, player, includeTimeChangeQueue);
		if (lastVote == 0) {
			debug("No last vote time found for " + uuid + "/" + service + ", skipping vote delay check");
			return true;
		}

		try {
			LocalDateTime now = getBungeeTimeChecker().getTime();
			LocalDateTime lastVoteTime = LocalDateTime.ofInstant(Instant.ofEpochMilli(lastVote), ZoneId.systemDefault())
					.plusHours(getConfig().getTimeHourOffSet());

			if (!getConfig().getWaitUntilVoteDelayVoteDelayDaily(site)) {
				if (voteDelay == 0 && voteDelayMin == 0) {
					debug("Vote delay is 0 for " + site + ", skipping vote delay check");
					return true;
				}

				LocalDateTime nextvote = lastVoteTime.plusHours((long) voteDelay).plusMinutes((long) voteDelayMin);
				return now.isAfter(nextvote);
			}
			LocalDateTime resetTime = lastVoteTime.withHour(getConfig().getWaitUntilVoteDelayVoteDelayHour(site))
					.withMinute(0).withSecond(0);
			LocalDateTime resetTimeTomorrow = resetTime.plusHours(24);

			if (lastVoteTime.isBefore(resetTime)) {
				if (now.isAfter(resetTime)) {
					debug("Vote delay is met for " + uuid + "/" + service + ", vote can be processed");
					return true;
				}
			} else {
				if (now.isAfter(resetTimeTomorrow)) {
					debug("Vote delay is met for " + uuid + "/" + service + ", vote can be processed");
					return true;
				}
			}
		} catch (Exception e) {
			e.printStackTrace();
		}

		debug("Vote delay is not met for " + uuid + "/" + service + ", skipping vote");
		return false;
	}

	public synchronized void vote(String player, String service, boolean realVote, boolean timeQueue, long queueTime,
			VoteTotalsSnapshot text, String uuid) {
		UUID voteId = UUID.randomUUID();
		if (vote(player, service, realVote, timeQueue, queueTime, text, uuid, null, voteId) == QueuedVoteResult.RETRY) {
			liveVoteRetries.remove(voteId);
			throw new VoteRetryException();
		}
	}

	public synchronized void vote(String player, String service, boolean realVote, boolean timeQueue, long queueTime,
			VoteTotalsSnapshot text, String uuid, UUID voteId) {
		VoteTimeQueue retained = findQueuedVote(voteId);
		if (vote(player, service, realVote, timeQueue, queueTime, text, uuid, retained, voteId) == QueuedVoteResult.RETRY) {
			throw new VoteRetryException();
		}
	}

	/**
	 * Counts a new vote entered by an administrator, under an ID chosen here.
	 *
	 * @return null when finished, otherwise the ID to pass to {@link #retryManualVote}
	 */
	public synchronized UUID manualVote(String player, String service) {
		UUID voteId = UUID.randomUUID();
		return attemptManualVote(player, service, voteId) ? null : voteId;
	}

	public enum ManualRetryResult { FINISHED, UNFINISHED, NOT_UNFINISHED, MISMATCH }

	/** Repeats a failed manual vote under its original ID. No other ID is accepted, so nothing is counted twice. */
	public synchronized ManualRetryResult retryManualVote(String player, String service, UUID voteId) {
		UnfinishedManualVote unfinished = unfinishedManualVotes.get(voteId);
		if (unfinished == null) return ManualRetryResult.NOT_UNFINISHED;
		if (unfinished.started && !hasUnfinishedState(voteId)) {
			// A queue replay or shutdown settlement completed it in the meantime.
			unfinishedManualVotes.remove(voteId);
			return ManualRetryResult.NOT_UNFINISHED;
		}
		if (!unfinished.requestIdentity.equals(requestIdentity(player, service))) return ManualRetryResult.MISMATCH;
		return attemptManualVote(player, service, voteId) ? ManualRetryResult.FINISHED : ManualRetryResult.UNFINISHED;
	}

	private boolean attemptManualVote(String player, String service, UUID voteId) {
		try {
			vote(player, service, false, true, 0L, null, null, voteId);
			unfinishedManualVotes.remove(voteId);
			return true;
		} catch (VoteRetryException retryable) {
			unfinishedManualVotes.put(voteId,
					new UnfinishedManualVote(requestIdentity(player, service), hasUnfinishedState(voteId)));
			if (unfinishedManualVotes.size() > MAX_LIVE_VOTE_RETRIES) {
				// Forget the oldest attempt that had no effect yet. At most the limit can have one.
				unfinishedManualVotes.entrySet().stream().filter(entry -> !hasUnfinishedState(entry.getKey()))
						.map(Map.Entry::getKey).findFirst().ifPresent(unfinishedManualVotes::remove);
			}
			return false;
		}
	}

	private boolean hasUnfinishedState(UUID voteId) {
		if (liveVoteRetries.containsKey(voteId)) return true;
		VoteTimeQueue queued = findQueuedVote(voteId);
		return queued != null && !queued.isProcessed();
	}

	private static String requestIdentity(String player, String service) {
		return player.toLowerCase(Locale.ROOT) + "\u0000" + service.toLowerCase(Locale.ROOT);
	}

	/** Preserves captured receipt time independently of ordinary processing/cooldown time. */
	public synchronized void vote(String player, String service, boolean realVote, boolean timeQueue, long queueTime,
			VoteTotalsSnapshot text, String uuid, UUID voteId, long occurredAt) {
		VoteTimeQueue retained = findQueuedVote(voteId);
		// Fresh platform Votifier ingress is locally admitted. A recovered queue row
		// must instead verify its existing signed provenance before publication.
		if (vote(player, service, realVote, timeQueue, queueTime, text, uuid, retained, voteId,
				false, false, retained == null, occurredAt) == QueuedVoteResult.RETRY) {
			throw new VoteRetryException();
		}
	}

	/**
	 * Transfers notification-only ownership to a successfully committed platform
	 * emergency journal. Call only after the primary or rescue write succeeds.
	 * Ordinary live retries with uncertain vote effects remain fenced.
	 */
	public synchronized void confirmEmergencyDelayRejectionsRetained(Collection<VoteTimeQueue> retained) {
		for (VoteTimeQueue rejection : retained) releaseDurablyRetainedDelayRejection(rejection);
	}

	private void releaseDurablyRetainedDelayRejection(VoteTimeQueue retained) {
		if (retained == null || !retained.isDelayRejected()) return;
		UUID voteId = retained.getVoteId();
		LiveVoteRetryState retry = liveVoteRetries.get(voteId);
		if (retry != null && retry.delayRejection != null
				&& java.util.Objects.equals(retry.delayRejection.getUuid(), retained.getUuid())
				&& java.util.Objects.equals(retry.delayRejection.getService(), retained.getService())) {
			liveVoteRetries.remove(voteId);
		}
	}

	/** Releases retry-only state after the bounded event-listener retries are exhausted. */
	public synchronized void abandonLiveVoteRetry(UUID voteId) {
		if (voteId != null) liveVoteRetries.remove(voteId);
	}

	/**
	 * Hands a platform-owned Votifier event to the existing durable timed-vote
	 * journal before proxy teardown. The stable ID links any partially completed
	 * live retry to this row, so shutdown settlement and restart replay share one
	 * completion fence.
	 *
	 * @return true once the vote is durably recoverable
	 */
	public synchronized boolean retainIncomingVoteForRestart(PendingIncomingVote pending) {
		if (pending == null || pending.getVoteId() == null) return false;
		VoteCacheHandler cache = getVoteCacheHandler();
		if (cache == null) return false;
		return retainIncomingVoteForRestart(snapshotIncomingVoteForRestart(pending));
	}

	/** Captures the stable identity and partial-effect fences without requiring storage. */
	public synchronized VoteTimeQueue snapshotIncomingVoteForRestart(PendingIncomingVote pending) {
		VoteTimeQueue queued = new VoteTimeQueue(pending.getVoteId(), pending.getPlayer(), pending.getService(),
				pending.getAcceptedAt());
		VoteTotalsSnapshot admitted = new VoteTotalsSnapshot();
		stampLocalOriginTotals(pending.getVoteId(), pending.getPlayer(), "", pending.getService(),
				pending.getAcceptedAt(), true, false, false, false, false, admitted, true);
		if (!admitted.getLocalOriginProof().isEmpty()) queued.setTotals(admitted.toStorageString());
		queued.setCanonicalOccurrenceTime(pending.getAcceptedAt());
		LiveVoteRetryState retry = liveVoteRetries.get(pending.getVoteId());
		if (retry != null) {
			queued.setUuid(retry.uuid == null ? "" : retry.uuid);
			queued.setRealVote(retry.realVote);
			queued.setWasOnline(retry.playerOnline);
			queued.setVotePartyApplied(retry.votePartyApplied);
			queued.setTotalsApplied(retry.totalsApplied);
			queued.getBroadcastForwardedServers().addAll(retry.broadcastForwardedServers);
			if (retry.standaloneBroadcastState != null) {
				queued.setProxyBroadcastHandled(retry.standaloneBroadcastState.isProxyBroadcastHandled());
				queued.getBroadcastTargets().addAll(retry.standaloneBroadcastState.getBroadcastTargets());
				queued.getBroadcastForwardedServers().addAll(
						retry.standaloneBroadcastState.getBroadcastForwardedServers());
			}
			if (retry.pluginMessageRouting) {
				queued.setHttpBroadcastDeliveryId(VotingPluginWire.REWARD_ROUTING_MODE_KEY
						+ (retry.sendVotesToAllServers ? ":all" : ":single"), pending.getVoteId().toString());
				if (retry.rewardServers != null) {
					for (String server : retry.rewardServers)
						queued.setHttpBroadcastDeliveryId(VotingPluginWire.PLANNED_REWARD_TARGET_PREFIX + server,
								pending.getVoteId().toString());
				}
				for (String server : retry.deliveredRewardServers)
					queued.setHttpBroadcastDeliveryId(ACCEPTED_REWARD_PREFIX + server, pending.getVoteId().toString());
                for (String server : retry.retainedVoteUpdateTargets)
                    queued.setHttpBroadcastDeliveryId(ACCEPTED_UPDATE_PREFIX + server, pending.getVoteId().toString());
			}
			queued.setMultiProxyForwardingHandled(retry.multiProxyForwardingHandled);
			if (retry.delayValidationKnown) queued.setDelayValidated(retry.delayValidated);
			if (retry.delayRejection != null) queued.markDelayRejected();
			// Finalize identity and classification before attesting the snapshot,
			// including retries that failed before a totals snapshot was assigned.
			{
				VoteTotalsSnapshot retained = retry.totals == null ? new VoteTotalsSnapshot()
						: VoteTotalsSnapshot.parseStorage(retry.totals.toStorageString());
				stampLocalOriginTotals(queued.getVoteId(), queued.getName(), queued.getUuid(), queued.getService(),
						queued.getTime(), queued.isRealVote(), queued.isWasOnlineKnown(), queued.isWasOnline(),
						queued.isDelayValidationKnown(), queued.isDelayValidated(), retained, retry.localProxyOrigin);
				queued.setTotals(retained.toStorageString());
			}
			if (retry.canonicalOccurrenceTime != 0L) queued.setCanonicalOccurrenceTime(retry.canonicalOccurrenceTime);
		}
		return queued;
	}

	/** Imports a platform emergency-journal record into the normal durable cache. */
	public synchronized boolean retainIncomingVoteForRestart(VoteTimeQueue recovery) {
		if (recovery == null || recovery.getVoteId() == null) return false;
		VoteCacheHandler cache = getVoteCacheHandler();
		if (cache == null) return false;
		VoteTimeQueue queued = null;
		for (VoteTimeQueue candidate : cache.getTimeChangeQueue()) {
			if (recovery.getVoteId().equals(candidate.getVoteId())) {
				queued = candidate;
				break;
			}
		}
		if (queued == null) {
			queued = recovery;
			if (!cache.addTimeVoteToCache(queued)) return false;
			if (queued.isDelayRejected()) {
				queued.setDeliveryStateDirty(false);
				releaseDurablyRetainedDelayRejection(queued);
			}
			return true;
		}
		LiveVoteRetryState retry = liveVoteRetries.get(recovery.getVoteId());
		if (retry == null && !recovery.isDelayRejected() && !recovery.isVotePartyApplied() && !recovery.isTotalsApplied()
				&& recovery.isRealVote() && !recovery.isWasOnlineKnown()
				&& (recovery.getUuid() == null || recovery.getUuid().isEmpty())
				&& isAdmissionOnlyRecoveryTotals(recovery.getTotals(), recovery.getTime())) return true;
		VoteTimeQueue state = retry == null ? recovery
				: snapshotIncomingVoteForRestart(new PendingIncomingVote(recovery.getVoteId(), recovery.getName(),
						recovery.getService(), recovery.getTime()));
		queued.setUuid(state.getUuid());
		queued.setRealVote(state.isRealVote());
		if (state.isWasOnlineKnown()) queued.setWasOnline(state.isWasOnline());
		queued.setVotePartyApplied(state.isVotePartyApplied());
		queued.setTotalsApplied(state.isTotalsApplied());
		queued.setTotals(state.getTotals());
		if (state.isProxyBroadcastHandled()) {
			queued.setProxyBroadcastHandled(true);
			queued.getBroadcastTargets().addAll(state.getBroadcastTargets());
		}
		queued.getBroadcastForwardedServers().addAll(state.getBroadcastForwardedServers());
		for (Map.Entry<String, String> marker : state.getHttpBroadcastDeliveryIds().entrySet())
			if (marker.getKey().startsWith(VotingPluginWire.REWARD_QUEUE_METADATA_PREFIX))
				queued.setHttpBroadcastDeliveryId(marker.getKey(), marker.getValue());
		queued.setMultiProxyForwardingHandled(state.isMultiProxyForwardingHandled());
		if (state.isDelayValidationKnown()) queued.setDelayValidated(state.isDelayValidated());
		if (state.isDelayRejected()) queued.markDelayRejected();
		queued.setDeliveryStateDirty(true);
		if (!cache.updateTimeVote(queued)) return false;
		if (queued.isDelayRejected()) {
			queued.setDeliveryStateDirty(false);
			releaseDurablyRetainedDelayRejection(queued);
		} else if (retry != null) retry.queuedVote = queued;
		return true;
	}

	enum QueuedVoteResult {
		SUCCESS, RETRY, RETRY_NONBLOCKING, TERMINAL
	}

	private static boolean isAdmissionOnlyRecoveryTotals(String stored, long acceptedAt) {
		if (!VoteOccurrenceMetadata.hasPayload(stored)) return true;
		// A signed admission-only snapshot is created from the captured receipt time.
		// Another occurrence timestamp (even a syntactically valid one) is not
		// evidence that the record is still just admission, not a later checkpoint.
		Long occurrence = VoteOccurrenceMetadata.read(stored);
		if (acceptedAt <= 0L || occurrence == null || occurrence.longValue() != acceptedAt) return false;
		String totals = VoteOccurrenceMetadata.stripCanonicalSuffix(stored);
		VoteTotalsSnapshot parsed = VoteTotalsSnapshot.parseStorage(totals);
		if (!parsed.isLocalProxyOrigin()
				|| !parsed.getLocalOriginProof().matches("[A-Za-z0-9_-]+\\.[A-Za-z0-9_-]{86}")) return false;
		VoteTotalsSnapshot admission = new VoteTotalsSnapshot();
		admission.setLocalProxyOrigin(true);
		admission.setLocalOriginProof(parsed.getLocalOriginProof());
		// Match only the exact zero snapshot emitted before any effects. The storage
		// parser is deliberately lenient, so parsed zeros alone are not sufficient.
		// This preserves an existing owner; it does not authenticate incoming data.
		return totals.equals(admission.toStorageString());
	}

	protected QueuedVoteResult replayQueuedVote(VoteTimeQueue vote, VoteTotalsSnapshot totals, boolean realVote) {
		return vote(vote.getName(), vote.getService(), realVote, false, vote.getTime(), totals, vote.getUuid(), vote);
	}

	private synchronized QueuedVoteResult vote(String player, String service, boolean realVote, boolean timeQueue, long queueTime,
			VoteTotalsSnapshot text, String uuid, VoteTimeQueue queuedVote) {
		return vote(player, service, realVote, timeQueue, queueTime, text, uuid, queuedVote, null);
	}

	private synchronized QueuedVoteResult vote(String player, String service, boolean realVote, boolean timeQueue,
			long queueTime, VoteTotalsSnapshot text, String uuid, VoteTimeQueue queuedVote, UUID requestedVoteId) {
		return vote(player, service, realVote, timeQueue, queueTime, text, uuid, queuedVote, requestedVoteId, false,
				false, queuedVote == null);
	}

	private synchronized QueuedVoteResult vote(String player, String service, boolean realVote, boolean timeQueue,
			long queueTime, VoteTotalsSnapshot text, String uuid, VoteTimeQueue queuedVote, UUID requestedVoteId,
			boolean upstreamDelayValidated, boolean upstreamDelayValidationKnown) {
		return vote(player, service, realVote, timeQueue, queueTime, text, uuid, queuedVote, requestedVoteId,
				upstreamDelayValidated, upstreamDelayValidationKnown, false);
	}

	private synchronized QueuedVoteResult vote(String player, String service, boolean realVote, boolean timeQueue,
			long queueTime, VoteTotalsSnapshot text, String uuid, VoteTimeQueue queuedVote, UUID requestedVoteId,
			boolean upstreamDelayValidated, boolean upstreamDelayValidationKnown, boolean locallyAdmitted) {
		return vote(player, service, realVote, timeQueue, queueTime, text, uuid, queuedVote, requestedVoteId,
				upstreamDelayValidated, upstreamDelayValidationKnown, locallyAdmitted, 0L);
	}

	private synchronized QueuedVoteResult vote(String player, String service, boolean realVote, boolean timeQueue,
			long queueTime, VoteTotalsSnapshot text, String uuid, VoteTimeQueue queuedVote, UUID requestedVoteId,
			boolean upstreamDelayValidated, boolean upstreamDelayValidationKnown, boolean locallyAdmitted,
			long upstreamOccurrenceTime) {
		try {
			String requestPlayer = player;
			if (!ServiceSiteValidator.isValid(service)) {
				warn("Rejected vote with invalid service site '" + ServiceSiteValidator.sanitizeForLog(service) + "'");
				return QueuedVoteResult.TERMINAL;
			}
			if (!MinecraftUsernameValidator.isValid(player, getConfig().getBedrockPlayerPrefix())) {
				warn("Rejected vote with invalid Minecraft username '"
						+ MinecraftUsernameValidator.sanitizeForLog(player) + "' from service '"
						+ MinecraftUsernameValidator.sanitizeForLog(service) + "'");
				return QueuedVoteResult.TERMINAL;
			}
			String requestIdentity = requestIdentity(player, service);
			// A platform listener can receive a vote in the small interval after the
			// replacement gate succeeds and before the platform publishes its fresh
			// runtime. Tell its bounded retry wrapper to retry against that fresh
			// runtime rather than creating state that would be lost with this one.
			if (runtimeReplacementPrepared) return QueuedVoteResult.RETRY;

			UUID voteId = queuedVote == null ? null : queuedVote.getVoteId();
			if (voteId == null) {
				voteId = requestedVoteId == null
						? queuedVote == null ? UUID.randomUUID() : legacyTimedVoteId(queuedVote)
						: requestedVoteId;
				if (queuedVote != null && !getVoteCacheHandler().assignLegacyTimeVoteId(queuedVote, voteId)) {
					warn("Unable to assign a stable ID to a legacy timed vote; retaining it for retry");
					return QueuedVoteResult.RETRY;
				}
			}
			LiveVoteRetryState retryState = liveVoteRetries.get(voteId);
			boolean localProxyOrigin = retryState != null ? retryState.localProxyOrigin
					: queuedVote != null ? hasLocalOriginProof(queuedVote)
					: locallyAdmitted;
			if (retryState != null && !requestIdentity.equals(retryState.requestIdentity)) {
				throw new IllegalArgumentException("Retry ID does not match the original vote");
			}
			if (queuedVote != null && queuedVote.isDelayRejected()) {
				return retryDelayRejectedVote(queuedVote, true);
			}
			if (retryState != null && retryState.delayRejection != null) {
				if (queuedVote != null) {
					queuedVote.setUuid(retryState.delayRejection.getUuid());
					queuedVote.markDelayRejected();
					return retryDelayRejectedVote(queuedVote, true);
				}
				return retryDelayRejectedVote(retryState.delayRejection, false);
			}
			boolean resumingAfterTotals = retryState != null
					|| queuedVote != null && queuedVote.isTotalsApplied();

			// UUID resolution
			if (!getConfig().getOnlineMode()) {
				uuid = getUUID(player);
			}

			if (uuid == null || uuid.isEmpty()) {
				uuid = getUUID(player);

				// Bedrock prefix auto-detect
				if (uuid.isEmpty() && !getConfig().getBedrockPlayerPrefix().isEmpty()
						&& !player.startsWith(getConfig().getBedrockPlayerPrefix())) {
					String uuid1 = getUUID(getConfig().getBedrockPlayerPrefix() + player);
					if (!uuid1.isEmpty()) {
						debug("Detected bedrock player without prefix, adjusting...");
						player = getConfig().getBedrockPlayerPrefix() + player;
						uuid = uuid1;
					}
				}
			}

			if (uuid.isEmpty()) {
				if (player.startsWith(getConfig().getBedrockPlayerPrefix())) {
					log("Ignoring vote since unable to get UUID of bedrock player");
					return QueuedVoteResult.TERMINAL;
				}
				if (!getConfig().getAllowUnJoined()) {
					log("Ignoring vote from " + player + " since player hasn't joined before");
					return QueuedVoteResult.TERMINAL;
				}
				if (!getConfig().getUUIDLookup()) {
					log("Failed to get uuid for " + player);
					return QueuedVoteResult.TERMINAL;
				}

				debug("Fetching UUID online, since allowunjoined is enabled");
				UUID u = null;
				try {
					if (getConfig().getOnlineMode()) {
						u = fetchUUID(player);
					}
				} catch (Exception e) {
					if (getConfig().getDebug()) {
						e.printStackTrace();
					}
				}
				if (u == null) {
					debug("Failed to get uuid for " + player);
					return QueuedVoteResult.TERMINAL;
				}
				uuid = u.toString();
			}

			// Normalize UUID string if possible
			try {
				if (uuid != null && !uuid.isEmpty() && !uuid.equalsIgnoreCase("null")) {
					uuid = UUID.fromString(uuid.trim()).toString();
				}
			} catch (Exception ignored) {
				// ignore
			}

			player = getProperName(uuid, replaceOldName(uuid, player));

			// Cache online state/server once. In-memory retries reuse the original sample.
			final boolean playerOnline = retryState != null
					? retryState.playerOnline
					: queuedVote != null && queuedVote.isWasOnlineKnown()
							? queuedVote.isWasOnline()
							: isPlayerOnlineForVoteRouting(player);
			Set<String> restoredAcceptedServers = restoreAcceptedRewardServers(queuedVote, voteId);
			boolean sendVotesToAllServers = retryState != null
                    && (method == BungeeMethod.PLUGINMESSAGING || retryState.pluginMessageRouting)
					? retryState.sendVotesToAllServers
					: restoreRewardRoutingMode(queuedVote, voteId, restoredAcceptedServers);
			String acceptedRewardServer = null;
			if (!sendVotesToAllServers) {
				if (retryState != null && !retryState.deliveredRewardServers.isEmpty())
					acceptedRewardServer = retryState.deliveredRewardServers.iterator().next();
				else if (!restoredAcceptedServers.isEmpty())
					acceptedRewardServer = restoredAcceptedServers.iterator().next();
			}
			final String playerServer = acceptedRewardServer != null ? acceptedRewardServer
					: playerOnline ? getCurrentPlayerServerForVoteRouting(player) : null;
			long time = retryState != null ? retryState.time
					: (queueTime != 0 ? queueTime
							: LocalDateTime.now().atZone(ZoneId.systemDefault()).toInstant().toEpochMilli());

			MultiProxyVoteRetry forwardedOccurrence = multiProxyVoteRetries.get(voteId);
			long canonicalOccurrenceTime = retryState != null ? retryState.canonicalOccurrenceTime
					: upstreamOccurrenceTime != 0L ? upstreamOccurrenceTime
					: forwardedOccurrence != null ? forwardedOccurrence.canonicalOccurrenceTime
					: queuedVote == null ? time
					: queuedVote.getCanonicalOccurrenceTime() == 0L ? -1L : queuedVote.getCanonicalOccurrenceTime();

			Set<String> broadcastTargets = queuedVote == null ? new LinkedHashSet<>()
					: new LinkedHashSet<>(queuedVote.getBroadcastTargets());
			Set<String> broadcastForwardedServers = queuedVote == null ? new LinkedHashSet<>()
					: new LinkedHashSet<>(queuedVote.getBroadcastForwardedServers());
			if (retryState != null) {
				broadcastForwardedServers.addAll(retryState.broadcastForwardedServers);
			}
			boolean proxyBroadcastHandled = queuedVote != null && queuedVote.isProxyBroadcastHandled();
			boolean processesTotals = getConfig().getPrimaryServer() || !getConfig().getMultiProxySupport();
			boolean managesTotals = processesTotals && getConfig().getBungeeManageTotals();
			boolean carriedDelayValidationKnown = retryState != null ? retryState.delayValidationKnown
					: (queuedVote != null && queuedVote.isDelayValidationKnown()) || upstreamDelayValidationKnown;
			boolean carriedDelayValidated = retryState != null ? retryState.delayValidated
					: queuedVote != null && queuedVote.isDelayValidationKnown()
							? queuedVote.isDelayValidated() : upstreamDelayValidated;
			boolean localDelayValidationKnown = managesTotals
					&& !getWaitUntilDelaySiteFromService(service).isEmpty();
			boolean authoritativeDelayValidated = localDelayValidationKnown
					|| carriedDelayValidationKnown && carriedDelayValidated;
			boolean authoritativeDelayValidationKnown = localDelayValidationKnown || carriedDelayValidationKnown;
			boolean canValidateStandaloneBroadcast = canForwardStandaloneBroadcast(managesTotals);
			ArrayList<Column> data = null;
			boolean queueForTimeChange = false;

			// A completion callback can wipe totals and replay older queued votes. Run it
			// before loading this vote's database snapshot so the calculations below use
			// the post-rollover state.
			if (!resumingAfterTotals && getConfig().getGlobalDataEnabled()
					&& getGlobalDataHandler().isTimeChangedHappened()) {
				getGlobalDataHandler().checkForFinishedTimeChanges();
				queueForTimeChange = timeQueue && getGlobalDataHandler().isTimeChangedHappened();
			}

			// Validate the vote before any immediate announcement. This keeps duplicate
			// votes rejected by the delay check out of the GlobalData rollover queue and
			// prevents announcing a vote that will not be processed.
			if (!resumingAfterTotals && managesTotals) {
				if (getProxyMySQL() == null) {
					logSevere("Mysql is not loaded correctly, stopping vote processing");
					return QueuedVoteResult.RETRY;
				}

				if (!getProxyMySQL().containsKeyQuery(uuid)) {
					getProxyMySQL().update(uuid, "PlayerName", new DataValueString(player));
					getProxyMySQL().getUuids().add(uuid);
				}

				data = getProxyMySQL().getExactQuery(new Column("uuid", new DataValueString(uuid)));
				// A fresh live occurrence must have room for a retry fence before we
				// evaluate its delay. Existing rows already have a queue owner.
				if (queuedVote == null && liveVoteRetries.size() >= MAX_LIVE_VOTE_RETRIES) {
					return QueuedVoteResult.RETRY;
				}
				if (!checkVoteDelay(uuid, player, service, data, queuedVote == null)) {
					log("Vote delay is not met for " + player + "/" + service + ", skipping vote");
					VoteTimeQueue rejection = queuedVote == null
							? new VoteTimeQueue(voteId, requestPlayer, service, time) : queuedVote;
					rejection.setUuid(uuid);
					rejection.setRealVote(realVote);
					rejection.setCanonicalOccurrenceTime(canonicalOccurrenceTime);
					if (forwardedOccurrence != null) rejection.setMultiProxyOrigin(forwardedOccurrence.origin);
					rejection.markDelayRejected();
					if (queuedVote == null) {
						// Reserve the decision before any transport or cache admission attempt.
						// A failure leaves the stable-ID retry and shutdown snapshot fenced.
						LiveVoteRetryState rejected = new LiveVoteRetryState();
						rejected.requestIdentity = requestIdentity;
						rejected.player = requestPlayer;
						rejected.service = service;
						rejected.uuid = uuid;
						rejected.time = time;
						rejected.canonicalOccurrenceTime = canonicalOccurrenceTime;
						rejected.realVote = realVote;
						rejected.playerOnline = playerOnline;
						rejected.delayRejection = rejection;
						liveVoteRetries.put(voteId, rejected);
					}
					return retryDelayRejectedVote(rejection, queuedVote != null);
				}
			}

			// Forward an accepted offline broadcast before the still-active GlobalData
			// change queues the reward/totals work. The queued delivery state prevents
			// replaying broadcasts that already reached a backend.
			if (queueForTimeChange) {
				VoteTotalsSnapshot projectedTotals = managesTotals ? getProjectedRolloverTotals(data, player) : text;
				if (projectedTotals == null) projectedTotals = new VoteTotalsSnapshot();
				stampLocalOriginTotals(voteId, player, uuid, service, time, realVote, true, playerOnline,
						authoritativeDelayValidationKnown, authoritativeDelayValidated, projectedTotals, localProxyOrigin);
				if (canValidateStandaloneBroadcast && proxyBroadcastDecider.usesImmediateForwarding(playerOnline)) {
					broadcastTargets.addAll(proxyBroadcastDecider.resolveTargets(false, null));
					proxyBroadcastHandled = true;
				}
				VoteTimeQueue delayedVote = new VoteTimeQueue(voteId, player, service, time,
						proxyBroadcastHandled, broadcastTargets, broadcastForwardedServers,
						projectedTotals == null ? "" : projectedTotals.toString(), false, uuid);
				if (canonicalOccurrenceTime != 0L) delayedVote.setCanonicalOccurrenceTime(canonicalOccurrenceTime);
				delayedVote.setRealVote(realVote);
				delayedVote.setWasOnline(playerOnline);
				if (authoritativeDelayValidationKnown) {
					delayedVote.setDelayValidated(authoritativeDelayValidated);
				}
				if (!getVoteCacheHandler().addTimeVoteToCache(delayedVote)) {
					logSevere("Unable to persist queued rollover vote for " + player + "/" + service
							+ "; skipping proxy broadcast");
					return QueuedVoteResult.RETRY;
				}
				if (proxyBroadcastHandled) {
					for (String target : broadcastTargets) {
						Set<String> forwarded = sendProxyBroadcast(Collections.singleton(target), uuid, player,
								service, time, projectedTotals == null ? "" : projectedTotals.toString(), false, delayedVote);
						boolean newlyForwarded = delayedVote.getBroadcastForwardedServers().addAll(forwarded);
						broadcastForwardedServers.addAll(forwarded);
						if (newlyForwarded || delayedVote.isDeliveryStateDirty()) {
							persistTimeVoteDelivery(delayedVote);
						}
					}
				}
				log("Caching vote from " + player + "/" + service
						+ " because time change is happening right now");
				return QueuedVoteResult.SUCCESS;
			}

			if (retryState == null) {
				if (liveVoteRetries.size() >= MAX_LIVE_VOTE_RETRIES) return QueuedVoteResult.RETRY;
				retryState = new LiveVoteRetryState();
				retryState.requestIdentity = requestIdentity;
                retryState.pluginMessageRouting = method == BungeeMethod.PLUGINMESSAGING
                        || hasPluginMessageRoutingMetadata(queuedVote);
				retryState.sendVotesToAllServers = sendVotesToAllServers;
				if (sendVotesToAllServers) {
					retryState.rewardServers = queuedVote != null
							&& queuedVote.getHttpBroadcastDeliveryId(VotingPluginWire.REWARD_ROUTING_MODE_KEY + ":all") != null
							? restorePlannedRewardServers(queuedVote, voteId) : new LinkedHashSet<>(getAllAvailableServers());
				}
				if (queuedVote != null && queuedVote.isTotalsApplied()) {
                    retryState.totals = text != null ? text : VoteOccurrenceMetadata.hasPayload(queuedVote.getTotals())
                            ? VoteTotalsSnapshot.parseStorage(queuedVote.getTotals()) : null;
				}
				retryState.localProxyOrigin = localProxyOrigin;
				retryState.player = requestPlayer;
				retryState.service = service;
				retryState.uuid = uuid;
				retryState.time = time;
				retryState.canonicalOccurrenceTime = canonicalOccurrenceTime;
				retryState.realVote = realVote;
				retryState.playerOnline = playerOnline;
				retryState.delayValidated = authoritativeDelayValidated;
				retryState.delayValidationKnown = authoritativeDelayValidationKnown;
				liveVoteRetries.put(voteId, retryState);
			}
            retryState.pluginMessageRouting |= method == BungeeMethod.PLUGINMESSAGING;
			if (queuedVote != null) {
				retryState.queuedVote = queuedVote;
                if (queuedVote.getUuid() == null || queuedVote.getUuid().isBlank()) {
                    queuedVote.setUuid(uuid);
                    queuedVote.setDeliveryStateDirty(true);
                }
				retryState.multiProxyForwardingHandled |= queuedVote.isMultiProxyForwardingHandled();
				retryState.votePartyApplied |= queuedVote.isVotePartyApplied();
				retryState.totalsApplied |= queuedVote.isTotalsApplied();
				retryState.deliveredRewardServers.addAll(restoredAcceptedServers);
                for (Map.Entry<String, String> marker : queuedVote.getHttpBroadcastDeliveryIds().entrySet()) {
                    if (!marker.getKey().startsWith(ACCEPTED_UPDATE_PREFIX)) continue;
                    if (!voteId.toString().equals(marker.getValue()))
                        throw new IllegalStateException("Update admission marker does not match its vote occurrence");
                    retryState.retainedVoteUpdateTargets.add(resolveRewardServer(
                            marker.getKey().substring(ACCEPTED_UPDATE_PREFIX.length())));
                }
                if (reliableVoteDeliveryOutbox != null) {
                    for (ReliableVoteDeliveryOutbox.Entry entry : reliableVoteDeliveryOutbox.snapshot()) {
                        if (VotingPluginWire.SUB_VOTE_UPDATE.equals(entry.envelope().getSubChannel())
                                && voteId.toString().equals(entry.envelope().getFields().get(VotingPluginWire.K_VOTE_ID))) {
                            if (!persistTimedReceiptOwner(entry)) return QueuedVoteResult.RETRY;
                            retryState.retainedVoteUpdateTargets.add(entry.server());
                        }
                    }
                }
			}
			if (!retryState.votePartyApplied) {
				// Fence the side effect before invoking it. If the call reports an
				// indeterminate failure, a listener retry must not increment the party again.
				retryState.votePartyApplied = true;
				addVoteParty();
			}

			if (!retryState.totalsApplied) {
				// Totals processing (primary server OR no multiproxy)
				if (processesTotals) {
				if (managesTotals) {
					if (resumingAfterTotals) {
						// Another vote can have been saved since the failed attempt.
						data = getProxyMySQL().getExactQuery(new Column("uuid", new DataValueString(uuid)));
					}
					int allTimeTotal = getValue(data, "AllTimeTotal", 1);
					int monthTotal = getValue(data, "MonthTotal", 1);

					int dateMonthTotal = -1;
					if (getConfig().getStoreMonthTotalsWithDate()) {
						if (getConfig().getUseMonthDateTotalsAsPrimaryTotal()) {
							dateMonthTotal = getValue(data, getMonthTotalsWithDatePath(), 1);
						} else {
							dateMonthTotal = monthTotal;
						}
					}

					int weeklyTotal = getValue(data, "WeeklyTotal", 1);
					int dailyTotal = getValue(data, "DailyTotal", 1);
					int points = getValue(data, "Points", getConfig().getPointsOnVote());

					int maxVotes = getConfig().getMaxAmountOfVotesPerDay();
					if (maxVotes > 0) {
						LocalDateTime cTime = getBungeeTimeChecker().getTime();
						int days = cTime.getDayOfMonth();
						if (monthTotal > days * maxVotes) {
							monthTotal = days * maxVotes;
						}
					}

					if (getConfig().getLimitVotePoints() > 0 && points > getConfig().getLimitVotePoints()) {
						points = getConfig().getLimitVotePoints();
					}

					text = new VoteTotalsSnapshot(allTimeTotal, monthTotal, weeklyTotal, dailyTotal, points,
							votePartyVotes, currentVotePartyVotesRequired, dateMonthTotal);
					text.setCommitRevision(nextTotalsRevision());

					ArrayList<Column> update = new ArrayList<>();
					update.add(new Column("AllTimeTotal", new DataValueInt(allTimeTotal)));
					update.add(new Column("MonthTotal", new DataValueInt(monthTotal)));
					if (getConfig().getStoreMonthTotalsWithDate()) {
						update.add(new Column(getMonthTotalsWithDatePath(), new DataValueInt(dateMonthTotal)));
					}
					update.add(new Column("WeeklyTotal", new DataValueInt(weeklyTotal)));
					update.add(new Column("DailyTotal", new DataValueInt(dailyTotal)));
					update.add(new Column("Points", new DataValueInt(points)));

					debug("Setting totals " + text.toString() + ", voteId=" + voteId + " for " + player + "/"
							+ service);
					stampLocalOriginTotals(voteId, player, uuid, service, time, realVote, true, playerOnline,
					authoritativeDelayValidationKnown, authoritativeDelayValidated, text, localProxyOrigin);
					retryState.totals = text;
					retryState.totalsApplied = true;
					getProxyMySQL().update(uuid, update);
				} else {
					text = new VoteTotalsSnapshot(0, 0, 0, 0, 0, votePartyVotes, currentVotePartyVotesRequired, 0);
				}
				}
				if (text == null) {
					text = new VoteTotalsSnapshot(0, 0, 0, 0, 0, votePartyVotes, currentVotePartyVotesRequired, 0);
				}
				if (!retryState.totalsApplied) {
					stampLocalOriginTotals(voteId, player, uuid, service, time, realVote, true, playerOnline,
							authoritativeDelayValidationKnown, authoritativeDelayValidated, text, localProxyOrigin);
					retryState.totals = text;
					retryState.totalsApplied = true;
				}
			} else {
				text = retryState.totals;
				if (text == null) text = new VoteTotalsSnapshot(0, 0, 0, 0, 0, votePartyVotes, currentVotePartyVotesRequired, 0);
				stampLocalOriginTotals(voteId, player, uuid, service, time, realVote, true, playerOnline,
						authoritativeDelayValidationKnown, authoritativeDelayValidated, text, localProxyOrigin);
			}
			String votePayload = canonicalOccurrenceTime == 0L ? text.toString()
					: VoteOccurrenceMetadata.store(text.toString(), canonicalOccurrenceTime);

			VoteLogStatus voteStatus = VoteLogStatus.IMMEDIATE;
			boolean standaloneProxyBroadcast = canValidateStandaloneBroadcast && (proxyBroadcastHandled
					|| proxyBroadcastDecider.usesImmediateForwarding(playerOnline));
			if (sendVotesToAllServers && retryState.rewardServers == null) {
				retryState.rewardServers = new LinkedHashSet<>(getAllAvailableServers());
			}
			Set<String> rewardServers = retryState.rewardServers == null
					? Collections.emptySet() : retryState.rewardServers;
			Set<String> proxyBroadcastTargets = Collections.emptySet();
			OfflineBungeeVote standaloneBroadcastState = null;
			boolean standaloneBroadcastStatePersisted = false;
			if (standaloneProxyBroadcast) {
				// A handled queued broadcast was necessarily sampled while the player was
				// offline. Retry only targets that did not previously accept delivery.
				proxyBroadcastTargets = proxyBroadcastHandled ? new LinkedHashSet<>(broadcastTargets)
						: proxyBroadcastDecider.resolveTargets(false, null);
				Set<String> remainingTargets = new LinkedHashSet<>(proxyBroadcastTargets);
				remainingTargets.removeAll(broadcastForwardedServers);
				standaloneBroadcastState = retryState.standaloneBroadcastState;
				if (standaloneBroadcastState == null
                        && (method == BungeeMethod.PLUGINMESSAGING || retryState.pluginMessageRouting)) {
					standaloneBroadcastState = findCachedBroadcastOwner(uuid, voteId);
					if (standaloneBroadcastState != null) {
						if (!standaloneBroadcastState.isProxyBroadcastHandled()) {
							standaloneBroadcastState.setProxyBroadcastHandled(true);
							standaloneBroadcastState.setBroadcastTargets(proxyBroadcastTargets);
							standaloneBroadcastState.setDeliveryStateDirty(true);
						}
						retryState.standaloneBroadcastState = standaloneBroadcastState;
						retryState.rewardJournalOwner = standaloneBroadcastState;
					}
				}
				if (standaloneBroadcastState == null) {
					standaloneBroadcastState = new OfflineBungeeVote(voteId, player, uuid, service, time, realVote,
							text == null ? "" : votePayload, false, true, proxyBroadcastTargets,
							broadcastForwardedServers, !sendVotesToAllServers, Collections.emptyMap(), queuedVote == null
								? Collections.emptyMap() : queuedVote.getHttpBroadcastDeliveryIds());
					standaloneBroadcastState.setWasOnline(playerOnline);
					if (retryState.delayValidationKnown) {
						standaloneBroadcastState.setDelayValidated(authoritativeDelayValidated);
					}
					retryState.standaloneBroadcastState = standaloneBroadcastState;
					retryState.rewardJournalOwner = standaloneBroadcastState;
				} else {
					proxyBroadcastTargets = new LinkedHashSet<>(standaloneBroadcastState.getBroadcastTargets());
					broadcastForwardedServers.addAll(standaloneBroadcastState.getBroadcastForwardedServers());
					remainingTargets = new LinkedHashSet<>(proxyBroadcastTargets);
					remainingTargets.removeAll(broadcastForwardedServers);
				}
				if (sendVotesToAllServers && !retryState.rewardJournalsDurable)
					markPendingRewardJournalTargets(standaloneBroadcastState, rewardServers, retryState.deliveredRewardServers);
				// The canonical broadcast journal must reach durable storage before the
				// first target sees the message. Otherwise a proxy crash after one accepted
				// send can permanently lose every remaining target.
				standaloneBroadcastStatePersisted = persistAndSendStandaloneBroadcast(uuid,
						standaloneBroadcastState, remainingTargets, broadcastForwardedServers);
				retryState.broadcastForwardedServers.addAll(broadcastForwardedServers);
				if (!standaloneBroadcastStatePersisted) {
					logSevere("Unable to durably journal standalone broadcast for " + uuid);
					return QueuedVoteResult.RETRY;
				}
				if (queuedVote != null) {
					// Keep the source row's in-memory completion state aligned with the
					// canonical broadcast journal. If persisting the final processed marker
					// fails, processQueue can retry that marker without publishing an already
					// accepted broadcast again.
					queuedVote.getBroadcastForwardedServers().addAll(broadcastForwardedServers);
					for (String forwardedServer : broadcastForwardedServers) {
						queuedVote.setHttpBroadcastDeliveryId(forwardedServer, null);
					}
				}
			}

			// ===========================
			// Send vote(s) to backend(s)
			// ===========================
			if (sendVotesToAllServers) {
				OfflineBungeeVote rewardJournalOwner = retryState.rewardJournalOwner;
				if (rewardJournalOwner == null) {
					if (method == BungeeMethod.PLUGINMESSAGING || retryState.pluginMessageRouting)
                        rewardJournalOwner = findCachedBroadcastOwner(uuid, voteId);
					if (rewardJournalOwner == null) rewardJournalOwner = createCachedRewardVote(voteId, player, uuid, service, time, realVote,
							votePayload, false, playerOnline);
					if (retryState.delayValidationKnown) rewardJournalOwner.setDelayValidated(authoritativeDelayValidated);
					markPendingRewardJournalTargets(rewardJournalOwner, rewardServers, retryState.deliveredRewardServers);
					retryState.rewardJournalOwner = rewardJournalOwner;
					if (!getVoteCacheHandler().addOnlineVoteDurably(uuid, rewardJournalOwner)) {
						if (getVoteCacheHandler().retainOnlineVoteForPersistenceRetry(uuid, rewardJournalOwner)) {
							scheduleCachedVoteDeliveryRetry();
						}
						return QueuedVoteResult.RETRY;
					}
					if (rewardJournalOwner.isDeliveryStateDirty() && !persistOnlineVoteDelivery(uuid, rewardJournalOwner))
						return QueuedVoteResult.RETRY;
				}
				for (String server : rewardServers) {
					if (retryState.deliveredRewardServers.contains(server)) continue;
					OfflineBungeeVote rewardState = retryState.rewardStates.get(server.toLowerCase(Locale.ROOT));
					if (rewardState == null) {
						rewardState = createCachedRewardVote(voteId, player, uuid, service, time,
								realVote, votePayload, standaloneProxyBroadcast, playerOnline);
						if (retryState.delayValidationKnown) rewardState.setDelayValidated(authoritativeDelayValidated);
						retryState.rewardStates.put(server.toLowerCase(Locale.ROOT), rewardState);
					}
					// Every target begins as pending so a crash before its send cannot lose
					// the reward. Accepted deliveries are marked complete below.
					rewardState.setRewardDelivered(false);
					if (rewardState.getHttpDeliveryId(server) == null) {
						rewardState.setHttpDeliveryId(server, rewardJournalDeliveryId(rewardJournalOwner, server));
					}
					if (!getVoteCacheHandler().addServerVoteDurably(server, rewardState)) {
						if (getVoteCacheHandler().retainServerVoteForPersistenceRetry(server, rewardState)) {
							scheduleCachedVoteDeliveryRetry();
						}
						logSevere("Unable to durably journal vote reward for " + server);
						return QueuedVoteResult.RETRY;
					}
				}
				if (!retryState.rewardJournalsDurable) {
					// The source owner is removable only after every target-specific row is durable.
					rewardJournalOwner.setRewardDelivered(true);
					rewardJournalOwner.setDeliveryStateDirty(true);
					if (!persistOnlineVoteDelivery(uuid, rewardJournalOwner)) return QueuedVoteResult.RETRY;
					retryState.rewardJournalsDurable = true;
					if (!rewardJournalOwner.isProxyBroadcastHandled() || rewardJournalOwner.isProxyBroadcastComplete()) {
						if (!getVoteCacheHandler().tryRemoveOnlineVote(uuid, rewardJournalOwner)) {
							scheduleCachedVoteDeliveryRetry();
						}
					}
				}
				for (String s : rewardServers) {
					if (retryState.deliveredRewardServers.contains(s)) continue;

					boolean forceCache = getConfig().getWaitForUserOnline()
							&& (!playerOnline || playerServer == null || !playerServer.equalsIgnoreCase(s));

					if (forceCache) {
						debug("Forcing vote to cache for server " + s);
					}

					if ((!isSomeoneOnlineServerForVoteRouting(s) && method.requiresPlayerOnline()) || forceCache) {
						voteStatus = VoteLogStatus.CACHED;
						debug("Caching vote for " + player + " on " + service + " for " + s);
					} else {
						boolean broadcastHere = !broadcastForwardedServers.contains(s);
						if (broadcastHere && getConfig().getProxyBroadcastEnabled()) {
							Set<String> targets = standaloneProxyBroadcast ? proxyBroadcastTargets
									: proxyBroadcastDecider.resolveTargets(playerOnline, playerServer);
							broadcastHere = proxyBroadcastDecider.shouldBroadcast(s, targets);
						}

						OfflineBungeeVote pendingVote = retryState.rewardStates.get(s.toLowerCase(Locale.ROOT));
						JsonEnvelope rewardEnvelope = retryState.delayValidationKnown
								? VotingPluginWire.vote(player, uuid, service, time, playerOnline, realVote, votePayload,
										voteId, getConfig().getBungeeManageTotals(), broadcastHere, 1, 1,
										authoritativeDelayValidated)
								: VotingPluginWire.vote(player, uuid, service, time, playerOnline, realVote, votePayload,
										voteId, getConfig().getBungeeManageTotals(), broadcastHere, 1, 1);
						boolean rewardAccepted = sendVoteEnvelopeAccepted(s, 2, rewardEnvelope, pendingVote);
						if (!rewardAccepted) {
							pendingVote.setRewardDelivered(false);
							pendingVote.setDeliveryStateDirty(true);
							if (!persistServerVoteDelivery(s, pendingVote)) {
								logSevere("Unable to persist the rejected vote delivery for " + s);
								return QueuedVoteResult.RETRY;
							}
							voteStatus = VoteLogStatus.CACHED;
							debug("Caching vote after the transport rejected delivery for " + s);
						} else {
							pendingVote.setRewardDelivered(true);
							retryState.deliveredRewardServers.add(s);
							pendingVote.setDeliveryStateDirty(true);
							if (!persistQueuedRewardAcceptance(retryState, voteId)) return QueuedVoteResult.RETRY;
							if (!persistServerVoteDelivery(s, pendingVote)) return QueuedVoteResult.RETRY;
							getVoteCacheHandler().removeServerVotes(s,
									new ArrayList<>(Collections.singletonList(pendingVote)));
						}
					}
				}
			} else {
				// Single-server mode: online goes to player server; otherwise queue as "online
				// vote"
				if (acceptedRewardServer != null
						|| playerOnline && playerServer != null && getAllAvailableServers().contains(playerServer)) {
					String server = playerServer;

					boolean broadcastHere = !broadcastForwardedServers.contains(server);
					if (broadcastHere && getConfig().getProxyBroadcastEnabled()) {
						Set<String> targets = standaloneProxyBroadcast ? proxyBroadcastTargets
								: proxyBroadcastDecider.resolveTargets(true, playerServer);
						broadcastHere = proxyBroadcastDecider.shouldBroadcast(server, targets);
					}

					OfflineBungeeVote pendingVote = retryState.rewardStates.get(server.toLowerCase(Locale.ROOT));
					if (pendingVote == null
                            && (method == BungeeMethod.PLUGINMESSAGING || retryState.pluginMessageRouting)) {
						pendingVote = findCachedBroadcastOwner(uuid, voteId);
						if (pendingVote != null) retryState.rewardStates.put(server.toLowerCase(Locale.ROOT), pendingVote);
					}
					if (pendingVote == null) {
						pendingVote = standaloneProxyBroadcast
							? new OfflineBungeeVote(voteId, player, uuid, service, time, realVote, votePayload, false,
									true, proxyBroadcastTargets, broadcastForwardedServers, false, Collections.emptyMap(),
									standaloneBroadcastState.getHttpBroadcastDeliveryIds())
							: createCachedRewardVote(voteId, player, uuid, service, time, realVote, votePayload, false, playerOnline);
						retryState.rewardStates.put(server.toLowerCase(Locale.ROOT), pendingVote);
					}
					pendingVote.setWasOnline(playerOnline);
					if (retryState.delayValidationKnown) pendingVote.setDelayValidated(authoritativeDelayValidated);
					boolean rewardAccepted = retryState.deliveredRewardServers.contains(server);
					if (!rewardAccepted) {
						JsonEnvelope rewardEnvelope = retryState.delayValidationKnown
								? VotingPluginWire.voteOnline(player, uuid, service, time, playerOnline, realVote,
										votePayload, voteId, getConfig().getBungeeManageTotals(), broadcastHere, 1, 1,
										authoritativeDelayValidated)
								: VotingPluginWire.voteOnline(player, uuid, service, time, playerOnline, realVote,
										votePayload, voteId, getConfig().getBungeeManageTotals(), broadcastHere, 1, 1);
						rewardAccepted = sendVoteEnvelopeAccepted(server, 1, rewardEnvelope, pendingVote);
						if (rewardAccepted) {
							retryState.deliveredRewardServers.add(server);
						}
					}
					if (rewardAccepted) {
						pendingVote.setRewardDelivered(true);
						pendingVote.setDeliveryStateDirty(true);
						retryState.deliveredRewardServers.add(server);
						if (!persistQueuedRewardAcceptance(retryState, voteId)) return QueuedVoteResult.RETRY;
						if ((method == BungeeMethod.PLUGINMESSAGING || retryState.pluginMessageRouting)
                                && findCachedBroadcastOwner(uuid, voteId) == pendingVote
								&& !persistOnlineVoteDelivery(uuid, pendingVote)) return QueuedVoteResult.RETRY;
					}
					if (!rewardAccepted) {
						if (standaloneBroadcastState != null) {
							standaloneBroadcastState.setRewardDelivered(false);
							standaloneBroadcastState.setDeliveryStateDirty(true);
							if (!persistOnlineVoteDelivery(uuid, standaloneBroadcastState)) {
								return QueuedVoteResult.RETRY;
							}
						}
						if (!getVoteCacheHandler().addOnlineVoteDurably(uuid, pendingVote)) {
							if (getVoteCacheHandler().retainOnlineVoteForPersistenceRetry(uuid, pendingVote)) {
								scheduleCachedVoteDeliveryRetry();
							}
							logSevere("Unable to durably cache the rejected online vote delivery for " + uuid);
							return QueuedVoteResult.RETRY;
						}
						voteStatus = VoteLogStatus.CACHED;
						standaloneBroadcastStatePersisted |= standaloneBroadcastState != null;
						debug("Caching online vote after the transport rejected delivery for " + server);
					} else if (standaloneBroadcastState != null
							&& standaloneBroadcastState.isProxyBroadcastComplete()) {
						getVoteCacheHandler().removeOnlineVote(uuid, standaloneBroadcastState);
					}

					if (rewardAccepted && canValidateStandaloneBroadcast && getConfig().getProxyBroadcastEnabled()
							&& !standaloneProxyBroadcast) {
						Set<String> targets = proxyBroadcastDecider.resolveTargets(true, playerServer);

						if (method == BungeeMethod.PLUGINMESSAGING) {
							targets = new LinkedHashSet<>(targets);
							targets.removeIf(target -> target.equalsIgnoreCase(server)
									|| getConfig().getBlockedServers().contains(target));
							standaloneBroadcastState = retryState.standaloneBroadcastState;
							if (standaloneBroadcastState == null) {
								standaloneBroadcastState = findCachedBroadcastOwner(uuid, voteId);
								if (standaloneBroadcastState != null) {
									if (!standaloneBroadcastState.isProxyBroadcastHandled()) {
										standaloneBroadcastState.setProxyBroadcastHandled(true);
										standaloneBroadcastState.setBroadcastTargets(targets);
										standaloneBroadcastState.setRewardDelivered(true);
										standaloneBroadcastState.setDeliveryStateDirty(true);
									}
									retryState.standaloneBroadcastState = standaloneBroadcastState;
								}
							}
							if (standaloneBroadcastState == null) {
								standaloneBroadcastState = new OfflineBungeeVote(voteId, player, uuid, service, time,
										realVote, votePayload, false, true, targets, broadcastForwardedServers,
										true, Collections.emptyMap(), Collections.emptyMap());
								standaloneBroadcastState.setWasOnline(true);
								retryState.standaloneBroadcastState = standaloneBroadcastState;
							}
							Set<String> remaining = new LinkedHashSet<>(standaloneBroadcastState.getBroadcastTargets());
							remaining.removeAll(standaloneBroadcastState.getBroadcastForwardedServers());
							standaloneBroadcastStatePersisted = persistAndSendStandaloneBroadcast(uuid,
									standaloneBroadcastState, remaining, broadcastForwardedServers);
							retryState.broadcastForwardedServers.addAll(broadcastForwardedServers);
							if (!standaloneBroadcastStatePersisted) return QueuedVoteResult.RETRY;
						} else {
							int bDelay = 2;
							for (String targetServer : targets) {
								// avoid double-broadcast on the same server that already got the voteOnline
								if (targetServer.equalsIgnoreCase(server)) {
									continue;
								}
								if (getConfig().getBlockedServers().contains(targetServer)) {
									continue;
								}
								if (broadcastForwardedServers.contains(targetServer)) {
									continue;
								}

								JsonEnvelope broadcast = VotingPluginWire.voteBroadcast(uuid, player, service, time,
										text == null ? "" : votePayload, true);
								if (method == BungeeMethod.HTTP) {
									boolean forwarded = sendStableHttpEnvelope(targetServer,
											stableLiveHttpBroadcastDeliveryId(voteId, targetServer), broadcast);
									if (!forwarded) {
										retryState.broadcastForwardedServers.addAll(broadcastForwardedServers);
										return queuedVote == null ? QueuedVoteResult.RETRY
												: QueuedVoteResult.RETRY_NONBLOCKING;
									}
									broadcastForwardedServers.add(targetServer);
									retryState.broadcastForwardedServers.add(targetServer);
								} else {
									globalMessageProxyHandler.sendMessage(targetServer, bDelay, broadcast);
								}
								bDelay++;
							}
						}
					}
					// multiproxy: envelope-only clear vote
					if (rewardAccepted && getConfig().getMultiProxySupport() && getConfig().getMultiProxyOneGlobalReward()) {
						multiProxyHandler.sendClearVote(uuid, player);
					}
				} else {
					voteStatus = VoteLogStatus.CACHED;
					if (standaloneBroadcastState != null) {
						standaloneBroadcastState.setRewardDelivered(false);
						standaloneBroadcastState.setDeliveryStateDirty(true);
						if (!persistOnlineVoteDelivery(uuid, standaloneBroadcastState)) {
							return QueuedVoteResult.RETRY;
						}
					}
					OfflineBungeeVote cachedReward = standaloneProxyBroadcast
							? new OfflineBungeeVote(voteId, player, uuid, service, time, realVote, votePayload, false,
									true, proxyBroadcastTargets, broadcastForwardedServers, false, Collections.emptyMap(),
									standaloneBroadcastState.getHttpBroadcastDeliveryIds())
							: createCachedRewardVote(voteId, player, uuid, service, time, realVote, votePayload, false, playerOnline);
					cachedReward.setWasOnline(playerOnline);
					if (retryState.delayValidationKnown) cachedReward.setDelayValidated(authoritativeDelayValidated);
					retryState.pendingOnlineRewardState = cachedReward;
					boolean cachedDurably = getVoteCacheHandler().addOnlineVoteDurably(uuid, cachedReward);
					if (!cachedDurably) {
						if (getVoteCacheHandler().retainOnlineVoteForPersistenceRetry(uuid, cachedReward)) {
							scheduleCachedVoteDeliveryRetry();
						}
						logSevere("Unable to durably cache online vote for " + uuid
								+ "; retaining it for persistence retry");
						return QueuedVoteResult.RETRY;
					}
					retryState.pendingOnlineRewardState = null;
					standaloneBroadcastStatePersisted |= standaloneBroadcastState != null;
					debug("Caching online vote for " + player + " on " + service);
				}

				if (method == BungeeMethod.PLUGINMESSAGING || retryState.pluginMessageRouting) {
					if (!retryState.voteUpdatesAdmitted) {
						if (retryState.voteUpdateEnvelope == null) {
							retryState.voteUpdateEnvelope = VotingPluginWire.voteUpdate(uuid, votePartyVotes,
									currentVotePartyVotesRequired, service, time, text.toString())
									.toBuilder().put(VotingPluginWire.K_VOTE_ID, voteId).build();
							retryState.voteUpdateTargets = new LinkedHashSet<>(getAllAvailableServers());
						}
						byte[] frame = encodePluginMessage(retryState.voteUpdateEnvelope);
						if (frame == null) return QueuedVoteResult.RETRY;
						// Unavailable targets belong to the durable outbox, not to
						// indefinitely retained dispatcher controls. Keep partial
						// admission identities across same-process vote retries.
						for (String target : retryState.voteUpdateTargets) {
							if (retryState.retainedVoteUpdateTargets.contains(target)) continue;
							if (reliableVoteDeliveryOutbox == null
									|| !reliableVoteDeliveryOutbox.retainUpdate(target, retryState.voteUpdateEnvelope,
                                    isSomeoneOnlineServerForVoteRouting(target)))
								return QueuedVoteResult.RETRY;
							retryState.retainedVoteUpdateTargets.add(target);
						}
						retryState.voteUpdatesAdmitted = true;
						retryReliableVoteDeliveries();
					}
				} else {
					int delay = 2;
					for (String s : getAllAvailableServers()) {
						globalMessageProxyHandler.sendMessage(s, delay + 1, VotingPluginWire.voteUpdate(uuid,
								votePartyVotes, currentVotePartyVotesRequired, service, time, text.toString()));
						delay += 2;
					}
				}
			}

			if (!persistUncachedStandaloneBroadcast(uuid, standaloneBroadcastState,
					standaloneBroadcastStatePersisted)) {
				logSevere("Unable to durably cache the pending standalone broadcast for " + uuid);
				return QueuedVoteResult.RETRY;
			}

			// Vote logging
			if (voteLogMysqlTable != null && getConfig().getVoteLoggingEnabled()) {
				voteLogMysqlTable.logVote(voteId, voteStatus, service, uuid, player, time,
						getVoteCacheHandler().getProxyCachedTotal(uuid));
			}

			// ===========================
			// Multiproxy forwarding
			// ===========================
			if (!retryState.multiProxyForwardingHandled && getConfig().getMultiProxySupport()
					&& getConfig().getPrimaryServer()
					// An overflowed received envelope carries its sender in this field. It
					// must be acknowledged after local completion, never forwarded again.
					&& (queuedVote == null || queuedVote.getMultiProxyOrigin().isBlank())) {
				if (!getConfig().getMultiProxyOneGlobalReward()) {
					debug("Sending global proxy vote envelope");
					if (!beginMultiProxyForwarding(retryState,
							queuedVote == null ? retryState.queuedVote : queuedVote, player, uuid, service, time, realVote,
							text, authoritativeDelayValidated, authoritativeDelayValidationKnown)) {
						return QueuedVoteResult.RETRY;
					}
				} else {
					// Only send to other proxies if the player DID NOT already receive reward on a
					// backend
					boolean shouldSend = true;
					if (playerOnline && playerServer != null) {
						if (!getConfig().getBlockedServers().contains(playerServer)) {
							shouldSend = false;
						}
					}

					if (shouldSend) {
						debug("Sending global proxy voteonline envelope");
						if (!beginMultiProxyForwarding(retryState,
								queuedVote == null ? retryState.queuedVote : queuedVote, player, uuid, service, time, realVote,
								text, authoritativeDelayValidated, authoritativeDelayValidationKnown)) {
							return QueuedVoteResult.RETRY;
						}
					} else {
						debug("Not sending global proxy message for voteonline, player already got reward");
						if (!markMultiProxyForwardingHandled(retryState, queuedVote)) return QueuedVoteResult.RETRY;
					}
				}
			}
			if (queuedVote != null) {
				queuedVote.setProcessed(true);
				if (!queuedVote.getMultiProxyOrigin().isBlank()) {
					// Persist the receiver's completion phase with the processed fence. A
					// failed tombstone write must resume completion, never skip to deletion.
					queuedVote.setMultiProxyCompletionPending(true);
				}
				if (!persistTimeVoteDelivery(queuedVote)) {
					if (!queuedVote.getMultiProxyOrigin().isBlank()) {
						// The receiver may delete its queue row only after a durable completion
						// fence exists. That tombstone also makes a sender retry idempotent.
						if (getVoteCacheHandler().hasMultiProxyVoteCompletion(voteId)
								|| getVoteCacheHandler().markMultiProxyVoteCompletedDurably(voteId)) {
							acknowledgeCompletedMultiProxyVote(voteId, queuedVote.getMultiProxyOrigin());
							if (getVoteCacheHandler().removeTimeVote(queuedVote)) {
								liveVoteRetries.remove(voteId);
								return QueuedVoteResult.SUCCESS;
							}
						}
						warn("Unable to persist completed forwarded vote " + queuedVote.getVoteId()
								+ "; retaining its receiver completion fence for retry");
						return QueuedVoteResult.RETRY;
					}
					// Deleting the completed source row is itself a durable completion
					// record. Prefer that fallback when updating the marker is unavailable.
					if (getVoteCacheHandler().removeTimeVote(queuedVote)) {
						liveVoteRetries.remove(voteId);
						return QueuedVoteResult.SUCCESS;
					}
					if (getVoteCacheHandler().markTimeVoteCompletedDurably(queuedVote)) {
						liveVoteRetries.remove(voteId);
						return QueuedVoteResult.SUCCESS;
					}
					warn("Unable to persist or remove completed rollover vote " + queuedVote.getVoteId()
							+ "; retaining its live completion fence for retry");
					return QueuedVoteResult.RETRY;
				}
			}
			liveVoteRetries.remove(voteId);
			return QueuedVoteResult.SUCCESS;
		} catch (IllegalArgumentException e) {
			throw e;
		} catch (Exception e) {
			e.printStackTrace();
			return QueuedVoteResult.RETRY;
		}
	}

	private UUID legacyTimedVoteId(VoteTimeQueue vote) {
		return vote.legacyTimedVoteId();
	}

	/**
	 * Preserves the established internal signature for characterization tests that
	 * exercise the forwarding boundary. New production callers pass the primary
	 * proxy's delay decision explicitly.
	 */
	@SuppressWarnings("unused")
	private boolean beginMultiProxyForwarding(LiveVoteRetryState retryState, VoteTimeQueue queuedVote, String player,
			String uuid, String service, long time, boolean realVote, VoteTotalsSnapshot totals) {
		boolean delayValidationKnown = getConfig().getBungeeManageTotals()
				&& !getWaitUntilDelaySiteFromService(service).isEmpty();
		return beginMultiProxyForwarding(retryState, queuedVote, player, uuid, service, time, realVote, totals,
				delayValidationKnown, delayValidationKnown);
	}

	/**
	 * Creates/persists the sender outbox before the first publish. Redis and socket
	 * publish APIs are fire-and-forget, so their return value is never a delivery
	 * acknowledgement. The record stays until every configured peer confirms its
	 * own durable completion by stable vote ID.
	 */
	private boolean beginMultiProxyForwarding(LiveVoteRetryState retryState, VoteTimeQueue queuedVote, String player,
			String uuid, String service, long time, boolean realVote, VoteTotalsSnapshot totals,
			boolean delayValidated, boolean delayValidationKnown) {
		if (multiProxyHandler == null) return false;
		String forwardingTotals = VoteOccurrenceMetadata.store(totals == null ? "" : totals.toString(),
				retryState != null && retryState.canonicalOccurrenceTime != 0
						? retryState.canonicalOccurrenceTime : queuedVote == null ? time
								: queuedVote.getCanonicalOccurrenceTime());
		// A corrupt or unpersistable peer-classification file cannot safely identify
		// which targets are legacy.  Stop before creating an ACK outbox that a legacy
		// peer could never complete; the handler emits the operator recovery message.
		if (multiProxyHandler.isMultiProxyVoteCapabilityRecoveryBlocked()) return false;
		Set<String> recipients = multiProxyHandler.getMultiProxyVoteRecipients();
		Set<String> renewingRecipients = multiProxyHandler.getMultiProxyVoteRecipientsAwaitingCapabilityRenewal();
		Set<String> discoveringRecipients = multiProxyHandler.getMultiProxyVoteRecipientsAwaitingCapabilityDiscovery();
		// Query discovery before advertising. A retry that reaches the durable
		// deadline must classify the peer rather than sending a final handshake and
		// immediately falling through to legacy; live discovery instead renews early
		// with a bounded settling interval for asynchronous Redis replies.
		if (!discoveringRecipients.isEmpty()) {
			multiProxyHandler.renewMultiProxyVoteCapabilityDiscoveryIfDue();
		} else if (!renewingRecipients.isEmpty()) {
			multiProxyHandler.renewMultiProxyVoteCapabilityIfDue();
		}
		// Recording a first-observation deadline can itself fail and transition the
		// handler into recovery-blocked state. Recheck before interpreting an empty
		// discovery set as permission to use the lossy legacy route.
		if (multiProxyHandler.isMultiProxyVoteCapabilityRecoveryBlocked()) return false;
		Set<String> configuredRecipients = multiProxyHandler.getConfiguredMultiProxyVoteRecipients();
		// Keep custom MultiProxyHandler integrations that override only the
		// established recipient method source-compatible while the base handler
		// learns capabilities.
		if (configuredRecipients.isEmpty() && !recipients.isEmpty()) configuredRecipients.addAll(recipients);
		if (configuredRecipients.isEmpty()) return true;
		if (!discoveringRecipients.isEmpty()) {
			// Do not publish any part of this vote while a newly configured peer can
			// still complete the capability handshake. Capturing only the known peers
			// now would make the later legacy fallback hard to fence without a second,
			// duplicate-prone outbox. The durable peer deadline bounds this retry even
			// across a proxy restart.
			if (admitMultiProxyDiscoveryOutbox(retryState, queuedVote, player, uuid, service, time, realVote, totals,
					delayValidated, delayValidationKnown)
					!= null) scheduleTimeVoteRetry();
			return false;
		}
		Set<String> durableRecipients = new LinkedHashSet<>(recipients);
		durableRecipients.addAll(renewingRecipients);
		Set<String> legacyRecipients = new LinkedHashSet<>(configuredRecipients);
		legacyRecipients.removeAll(durableRecipients);
		VoteTimeQueue outbox = queuedVote;
		if (outbox != null && outbox.isMultiProxyCapabilityDiscoveryPending()
				&& !resolveMultiProxyDiscoveryOutbox(outbox)) return false;
		if (durableRecipients.isEmpty()
				&& (outbox == null || !outbox.isMultiProxyForwardingRequired())) {
			// Older peers do not understand acknowledgements. Preserve their historical
			// fire-and-forget route instead of creating an outbox they can never ACK.
			return multiProxyHandler.sendMultiProxyEnvelopeAccepted(VotingPluginWire.vote(player, uuid, service, time,
					false, realVote, forwardingTotals, findLiveVoteId(retryState), false, false,
					1, 1), legacyRecipients);
		}
		if (outbox == null) {
			outbox = new VoteTimeQueue(null, player, service, time, false, Collections.emptySet(),
					Collections.emptySet(), forwardingTotals, true, uuid);
			// The live retry key is the stable vote ID; copy it from the enclosing state
			// by locating its identity rather than creating a new duplicate record.
			outbox.setVoteId(findLiveVoteId(retryState));
			outbox.requireMultiProxyAcknowledgements(getConfig().getProxyServerName(), durableRecipients);
			outbox.setMultiProxyLegacyPendingRecipients(legacyRecipients);
			outbox.setRealVote(realVote);
			if (delayValidationKnown) outbox.setDelayValidated(delayValidated);
			outbox.setDeliveryStateDirty(true);
			retryState.queuedVote = outbox;
			if (outbox.getVoteId() == null || !getVoteCacheHandler().addTimeVoteToCache(outbox)) return false;
		} else {
			boolean alreadyQueued = false;
			for (VoteTimeQueue candidate : getVoteCacheHandler().getTimeChangeQueue()) {
				if (candidate != null && java.util.Objects.equals(outbox.getVoteId(), candidate.getVoteId())) {
					alreadyQueued = true;
					break;
				}
			}
			if (!alreadyQueued && !getVoteCacheHandler().addTimeVoteToCache(outbox)) {
				// A previous durable admission may have failed after the retry state kept
				// this object in memory. Re-admit it before any publish;
				// addTimeVoteToCache is idempotent for an already-durable queue entry.
				return false;
			}
		}
		if (outbox.isMultiProxyCapabilityDiscoveryPending()) {
			// A crash can leave this row before classification. Resolve and persist the
			// recipient split before publishing either route.
			if (!resolveMultiProxyDiscoveryOutbox(outbox)) return false;
		} else if (!outbox.isMultiProxyForwardingRequired()) {
			outbox.requireMultiProxyAcknowledgements(getConfig().getProxyServerName(), durableRecipients);
			outbox.setMultiProxyLegacyPendingRecipients(legacyRecipients);
			outbox.setRealVote(realVote);
			if (delayValidationKnown) outbox.setDelayValidated(delayValidated);
			outbox.setProcessed(true);
			outbox.setDeliveryStateDirty(true);
			if (!persistTimeVoteDelivery(outbox)) return false;
		}
		if (outbox.hasCompletedMultiProxyAcknowledgements()) {
			return finishMultiProxyRetirement(retryState, outbox);
		}
		// A successful publish only means the transport accepted the invocation.
		// Keep the durable row and wait for an acknowledgement before continuing.
		if (!outbox.getMultiProxyLegacyPendingRecipients().isEmpty()) {
			// Never retry this legacy copy as part of the ACK outbox: a legacy peer has
			// no receiver dedupe/ACK contract, while capable peers stay fully durable.
			// Clear the replayable set durably before publishing. If the transport
			// rejects synchronously, restore it for retry; a process crash retains the
			// historical legacy at-most-once behavior instead of duplicating rewards.
			Set<String> legacyPending = new LinkedHashSet<>(outbox.getMultiProxyLegacyPendingRecipients());
			outbox.setMultiProxyLegacyPendingRecipients(Collections.emptySet());
			outbox.setDeliveryStateDirty(true);
			if (!persistTimeVoteDelivery(outbox)) return false;
			if (!multiProxyHandler.sendMultiProxyEnvelopeAccepted(VotingPluginWire.vote(player, uuid, service, time,
					false, realVote, forwardingTotals, outbox.getVoteId(), false, false, 1, 1),
					legacyPending)) {
				outbox.setMultiProxyLegacyPendingRecipients(legacyPending);
				outbox.setDeliveryStateDirty(true);
				persistTimeVoteDelivery(outbox);
				return false;
			}
		}
		if (outbox.getMultiProxyRecipients().isEmpty()) {
			// Discovery resolved every peer to the legacy route. There can be no ACK
			// retirement phase, so retire the durable intent after the one-way copy was
			// durably marked accepted.
			boolean handled = markMultiProxyForwardingHandled(retryState, outbox);
			if (handled) scheduleTimeVoteRetry();
			return handled;
		}
		if (!sendDurableMultiProxyOutbox(outbox)) return false;
		scheduleTimeVoteRetry();
		return false;
	}

	/**
	 * Persists a forwarding intent before the first discovery-induced retry. The
	 * local vote effects have already completed at this point; without this row a
	 * shutdown between the retry result and the next listener attempt loses the
	 * only record that the vote still needs forwarding.
	 */
	private VoteTimeQueue admitMultiProxyDiscoveryOutbox(LiveVoteRetryState retryState, VoteTimeQueue queuedVote,
			String player, String uuid, String service, long time, boolean realVote, VoteTotalsSnapshot totals,
			boolean delayValidated, boolean delayValidationKnown) {
		String forwardingTotals = VoteOccurrenceMetadata.store(totals == null ? "" : totals.toString(),
				retryState != null && retryState.canonicalOccurrenceTime != 0
						? retryState.canonicalOccurrenceTime : queuedVote == null ? time
								: queuedVote.getCanonicalOccurrenceTime());
		VoteTimeQueue outbox = queuedVote;
		if (outbox == null) {
			outbox = new VoteTimeQueue(null, player, service, time, false, Collections.emptySet(),
					Collections.emptySet(), forwardingTotals, true, uuid);
			outbox.setVoteId(findLiveVoteId(retryState));
			if (outbox.getVoteId() == null) return null;
			retryState.queuedVote = outbox;
		}
		outbox.requireMultiProxyAcknowledgements(getConfig().getProxyServerName(), Collections.emptySet());
		outbox.setMultiProxyCapabilityDiscoveryPending(true);
		outbox.setMultiProxyLegacyPendingRecipients(Collections.emptySet());
		outbox.setRealVote(realVote);
		if (delayValidationKnown) outbox.setDelayValidated(delayValidated);
		outbox.setProcessed(true);
		outbox.setDeliveryStateDirty(true);
		boolean alreadyQueued = false;
		for (VoteTimeQueue candidate : getVoteCacheHandler().getTimeChangeQueue()) {
			if (candidate != null && java.util.Objects.equals(outbox.getVoteId(), candidate.getVoteId())) {
				alreadyQueued = true;
				break;
			}
		}
		if (!alreadyQueued) return getVoteCacheHandler().addTimeVoteToCache(outbox) ? outbox : null;
		return persistTimeVoteDelivery(outbox) ? outbox : null;
	}

	/** Resolves a restored discovery-pending outbox and persists its recipient split before sending. */
	private boolean resolveMultiProxyDiscoveryOutbox(VoteTimeQueue outbox) {
		if (multiProxyHandler == null || multiProxyHandler.isMultiProxyVoteCapabilityRecoveryBlocked()) return false;
		Set<String> recipients = multiProxyHandler.getMultiProxyVoteRecipients();
		Set<String> renewingRecipients = multiProxyHandler.getMultiProxyVoteRecipientsAwaitingCapabilityRenewal();
		Set<String> discoveringRecipients = multiProxyHandler.getMultiProxyVoteRecipientsAwaitingCapabilityDiscovery();
		if (!discoveringRecipients.isEmpty()) {
			multiProxyHandler.renewMultiProxyVoteCapabilityDiscoveryIfDue();
		} else if (!renewingRecipients.isEmpty()) {
			multiProxyHandler.renewMultiProxyVoteCapabilityIfDue();
		}
		if (multiProxyHandler.isMultiProxyVoteCapabilityRecoveryBlocked() || !discoveringRecipients.isEmpty()) return false;
		Set<String> configuredRecipients = multiProxyHandler.getConfiguredMultiProxyVoteRecipients();
		if (configuredRecipients.isEmpty() && !recipients.isEmpty()) configuredRecipients.addAll(recipients);
		Set<String> durableRecipients = new LinkedHashSet<>(recipients);
		durableRecipients.addAll(renewingRecipients);
		Set<String> legacyRecipients = new LinkedHashSet<>(configuredRecipients);
		legacyRecipients.removeAll(durableRecipients);
		outbox.requireMultiProxyAcknowledgements(getConfig().getProxyServerName(), durableRecipients);
		outbox.setMultiProxyLegacyPendingRecipients(legacyRecipients);
		outbox.setMultiProxyCapabilityDiscoveryPending(false);
		outbox.setDeliveryStateDirty(true);
		return persistTimeVoteDelivery(outbox);
	}

	private UUID findLiveVoteId(LiveVoteRetryState retryState) {
		for (Map.Entry<UUID, LiveVoteRetryState> entry : liveVoteRetries.entrySet()) {
			if (entry.getValue() == retryState) return entry.getKey();
		}
		return null;
	}

	/** Re-sends an unacknowledged outbox using the exact persisted stable ID. */
	private boolean retryDurableMultiProxyOutbox(VoteTimeQueue outbox) {
		if (outbox.isMultiProxyCapabilityDiscoveryPending() && !resolveMultiProxyDiscoveryOutbox(outbox)) return false;
		if (outbox.hasCompletedMultiProxyAcknowledgements()) {
			return finishMultiProxyRetirement(null, outbox);
		}
		if (!outbox.getMultiProxyLegacyPendingRecipients().isEmpty()) {
			Set<String> legacyPending = new LinkedHashSet<>(outbox.getMultiProxyLegacyPendingRecipients());
			outbox.setMultiProxyLegacyPendingRecipients(Collections.emptySet());
			outbox.setDeliveryStateDirty(true);
			if (!persistTimeVoteDelivery(outbox)) return false;
			if (!multiProxyHandler.sendMultiProxyEnvelopeAccepted(VotingPluginWire.vote(outbox.getName(),
					outbox.getUuid(), outbox.getService(), outbox.getTime(), false, outbox.isRealVote(),
					outbox.getTotals(), outbox.getVoteId(), false, false, 1, 1), legacyPending)) {
				outbox.setMultiProxyLegacyPendingRecipients(legacyPending);
				outbox.setDeliveryStateDirty(true);
				persistTimeVoteDelivery(outbox);
				return false;
			}
		}
		if (outbox.getMultiProxyRecipients().isEmpty()) {
			boolean handled = markMultiProxyForwardingHandled(null, outbox);
			if (handled) scheduleTimeVoteRetry();
			return handled;
		}
		sendDurableMultiProxyOutbox(outbox);
		return false;
	}

	private boolean sendDurableMultiProxyOutbox(VoteTimeQueue outbox) {
		if (multiProxyHandler == null || outbox.getVoteId() == null || outbox.getMultiProxyOrigin().isBlank()) return false;
		Set<String> pending = new LinkedHashSet<>(outbox.getMultiProxyRecipients());
		pending.removeAll(outbox.getMultiProxyAcknowledgedServers());
		if (pending.isEmpty()) return true;
		// A durable outbox recipient is known to have required acknowledgements when
		// the row was created. It must therefore have a *current* capability lease
		// before a retry publishes to it. In particular, a proxy restart/reload clears
		// in-memory capability knowledge while the outbox survives; treating that
		// recipient as legacy would let a rolled-back peer execute every retry without
		// ever acknowledging it.
		Set<String> leasedRecipients = new LinkedHashSet<>();
		for (String recipient : multiProxyHandler.getMultiProxyVoteRecipients()) {
			if (recipient != null) leasedRecipients.add(recipient.toLowerCase(Locale.ROOT));
		}
		Set<String> awaitingRenewal = new LinkedHashSet<>();
		for (String recipient : pending) {
			if (recipient != null && !leasedRecipients.contains(recipient.toLowerCase(Locale.ROOT))) {
				awaitingRenewal.add(recipient.toLowerCase(Locale.ROOT));
			}
		}
		if (!awaitingRenewal.isEmpty()) {
			// Queue retries may be the only activity after an ACK was lost. Renew the
			// handshake here so a recovered peer can become eligible without waiting
			// for an unrelated new vote, while the handler bounds advertisements.
			multiProxyHandler.renewMultiProxyVoteCapabilityIfDue();
		}
		pending.removeIf(recipient -> recipient != null
				&& awaitingRenewal.contains(recipient.toLowerCase(Locale.ROOT)));
		if (pending.isEmpty()) {
			// This method is also reached directly from the listener path, where no
			// enclosing queue loop schedules the next lease-renewal attempt. Keep the
			// durable row live until the peer answers the bounded handshake.
			scheduleTimeVoteRetry();
			return false;
		}
		return multiProxyHandler.sendMultiProxyEnvelopeAccepted(multiProxyVoteEnvelope(outbox), pending);
	}

	/** Keeps legacy durable rows field-compatible while new rows carry validation. */
	private JsonEnvelope multiProxyVoteEnvelope(VoteTimeQueue outbox) {
		if (outbox.isDelayValidationKnown()) {
			return VotingPluginWire.multiProxyVote(outbox.getName(), outbox.getUuid(), outbox.getService(),
					outbox.getTime(), false, outbox.isRealVote(), outbox.getTotals(), outbox.getVoteId(), false, false,
					1, 1, outbox.getMultiProxyOrigin(), outbox.isDelayValidated());
		}
		return VotingPluginWire.multiProxyVote(outbox.getName(), outbox.getUuid(), outbox.getService(),
				outbox.getTime(), false, outbox.isRealVote(), outbox.getTotals(), outbox.getVoteId(), false, false,
				1, 1, outbox.getMultiProxyOrigin());
	}

	/** Handles an ACK only after confirming it belongs to a configured recipient. */
	private synchronized void handleMultiProxyVoteAcknowledgement(UUID voteId, String recipient) {
		if (voteId == null || recipient == null || recipient.isBlank()) return;
		LiveVoteRetryState state = liveVoteRetries.get(voteId);
		VoteTimeQueue outbox = state == null ? null : state.queuedVote;
		if (outbox == null) {
			for (VoteTimeQueue candidate : getVoteCacheHandler().getTimeChangeQueue()) {
				if (voteId.equals(candidate.getVoteId()) && candidate.isMultiProxyForwardingRequired()) {
					outbox = candidate;
					break;
				}
			}
		}
		if (outbox == null || !outbox.acknowledgeMultiProxyRecipient(recipient)) return;
		outbox.setDeliveryStateDirty(true);
		if (!persistTimeVoteDelivery(outbox)) {
			scheduleTimeVoteRetry();
			return;
		}
		scheduleTimeVoteRetry();
	}

	private synchronized void handleMultiProxyVoteRetirementAcknowledgement(UUID voteId, String recipient) {
		if (voteId == null || recipient == null || recipient.isBlank()) return;
		LiveVoteRetryState state = liveVoteRetries.get(voteId);
		VoteTimeQueue outbox = state == null ? null : state.queuedVote;
		if (outbox == null) {
			for (VoteTimeQueue candidate : getVoteCacheHandler().getTimeChangeQueue()) {
				if (voteId.equals(candidate.getVoteId()) && candidate.isMultiProxyForwardingRequired()) {
					outbox = candidate;
					break;
				}
			}
		}
		if (outbox == null || !outbox.acknowledgeMultiProxyRetirement(recipient)) return;
		outbox.setDeliveryStateDirty(true);
		if (!persistTimeVoteDelivery(outbox)) {
			scheduleTimeVoteRetry();
			return;
		}
		scheduleTimeVoteRetry();
	}

	private boolean finishMultiProxyRetirement(LiveVoteRetryState retryState, VoteTimeQueue outbox) {
		if (!outbox.hasCompletedMultiProxyRetirements()) {
			if (multiProxyHandler != null) {
				for (String recipient : outbox.getPendingMultiProxyRetirements()) {
					multiProxyHandler.requestMultiProxyVoteRetirement(outbox.getVoteId(),
							outbox.getMultiProxyOrigin(), recipient);
				}
			}
			scheduleTimeVoteRetry();
			return false;
		}
		return markMultiProxyForwardingHandled(retryState, outbox);
	}

	/** Persists a queued vote's multi-proxy side-effect fence before later retryable work. */
	private boolean markMultiProxyForwardingHandled(LiveVoteRetryState retryState, VoteTimeQueue queuedVote) {
		if (retryState != null) retryState.multiProxyForwardingHandled = true;
		if (queuedVote == null) return true;
		queuedVote.setMultiProxyForwardingHandled(true);
		queuedVote.setMultiProxyCapabilityDiscoveryPending(false);
		queuedVote.setDeliveryStateDirty(true);
		return persistTimeVoteDelivery(queuedVote);
	}

	/**
	 * Creates the reward cache entry for a backend. Standalone proxy broadcast
	 * progress belongs to the single voter-keyed canonical state, not to every
	 * backend row. Marking the local row as already broadcast prevents it from
	 * emitting a second broadcast while its reward waits for the player.
	 */
	private boolean resolveCachedWasOnline(OfflineBungeeVote vote) {
		return vote.isWasOnlineKnown() ? vote.isWasOnline() : isPlayerOnlineForVoteRouting(currentPlayerName(vote));
	}

	protected OfflineBungeeVote createCachedRewardVote(UUID voteId, String player, String uuid, String service, long time,
			boolean realVote, String text, boolean standaloneProxyBroadcast, boolean wasOnline) {
		return createCachedRewardVote(voteId, player, uuid, service, time, realVote, text, standaloneProxyBroadcast,
				wasOnline, true);
	}

	private OfflineBungeeVote createCachedRewardVote(UUID voteId, String player, String uuid, String service, long time,
			boolean realVote, String text, boolean standaloneProxyBroadcast, boolean wasOnline,
			boolean wasOnlineKnown) {
		OfflineBungeeVote vote = new OfflineBungeeVote(voteId, player, uuid, service, time, realVote, text,
				standaloneProxyBroadcast, false, Collections.emptySet(), Collections.emptySet(), false,
				Collections.emptyMap(), Collections.emptyMap());
		if (wasOnlineKnown) vote.setWasOnline(wasOnline);
		return vote;
	}

	private void markPendingRewardJournalTargets(OfflineBungeeVote owner, Set<String> targets, Set<String> accepted) {
		Set<String> pending = new LinkedHashSet<>(targets);
		pending.removeAll(accepted);
		for (String server : accepted) owner.setHttpDeliveryId(REWARD_JOURNAL_TARGET_PREFIX + server, null);
		markRewardJournalTargets(owner, pending);
		if (method == BungeeMethod.PLUGINMESSAGING) {
			owner.setRewardDelivered(pending.isEmpty());
			owner.setDeliveryStateDirty(true);
		}
	}

    private boolean matchesCachedOutboxIdentity(ReliableVoteDeliveryOutbox.Entry entry, OfflineBungeeVote vote) {
        return vote.getVoteId() != null
                && vote.getVoteId().toString().equalsIgnoreCase(entry.envelope().getFields().get(VotingPluginWire.K_VOTE_ID))
                && java.util.Objects.equals(vote.getUuid(), entry.envelope().getFields().get(VotingPluginWire.K_UUID))
                && java.util.Objects.equals(vote.getService(), entry.envelope().getFields().get(VotingPluginWire.K_SERVICE))
                && Long.toString(vote.getTime()).equals(entry.envelope().getFields().get(VotingPluginWire.K_TIME));
    }

    /** Keep the backend receipt until every surviving cache owner records the transfer durably. */
    private boolean persistCachedReceiptOwners(ReliableVoteDeliveryOutbox.Entry entry) {
        String kind = entry.envelope().getSubChannel();
        if (!persistTimedReceiptOwner(entry)) return false;
        if (!VotingPluginWire.SUB_VOTE.equals(kind) && !VotingPluginWire.SUB_VOTE_ONLINE.equals(kind)) return true;
        VoteCacheHandler handler = getVoteCacheHandler();
        if (handler == null) return false;
        if (VotingPluginWire.SUB_VOTE.equals(kind)) {
            for (String server : handler.getCachedVotesServers()) {
                if (!server.equalsIgnoreCase(entry.server())) continue;
                for (OfflineBungeeVote vote : handler.getVotes(server)) {
                    if (vote.getVoteId() == null || !vote.getVoteId().toString().equalsIgnoreCase(
                            entry.envelope().getFields().get(VotingPluginWire.K_VOTE_ID))) continue;
                    if (!matchesCachedOutboxIdentity(entry, vote)) return false;
                    if (!vote.isRewardDelivered()) {
                        vote.setRewardDelivered(true);
                        vote.setDeliveryStateDirty(true);
                    }
                    if (!retainCachedRewardAcceptance(entry.server(), vote)) return false;
                    if (vote.isDeliveryStateDirty() && !persistServerVoteDelivery(server, vote)) return false;
                }
            }
        } else if (VotingPluginWire.SUB_VOTE_ONLINE.equals(kind)) {
            String uuid = entry.envelope().getFields().get(VotingPluginWire.K_UUID);
            if (uuid == null || uuid.isBlank()) return false;
            for (OfflineBungeeVote vote : handler.getOnlineVotes(uuid)) {
                if (vote.getVoteId() == null || !vote.getVoteId().toString().equalsIgnoreCase(
                        entry.envelope().getFields().get(VotingPluginWire.K_VOTE_ID))) continue;
                if (!matchesCachedOutboxIdentity(entry, vote)) return false;
                if (!vote.isRewardDelivered()) {
                    vote.setRewardDelivered(true);
                    vote.setDeliveryStateDirty(true);
                }
                if (!retainCachedRewardAcceptance(entry.server(), vote)) return false;
                if (vote.isDeliveryStateDirty() && !persistOnlineVoteDelivery(uuid, vote)) return false;
            }
        }
        return true;
    }

    /** Transfer an admitted reward to its surviving timed source before receipt retirement. */
    private boolean persistTimedReceiptOwner(ReliableVoteDeliveryOutbox.Entry entry) {
        String kind = entry.envelope().getSubChannel();
        boolean update = VotingPluginWire.SUB_VOTE_UPDATE.equals(kind);
        boolean rejection = VotingPluginWire.SUB_VOTE_DELAY_REJECTED.equals(kind);
        if (!update && !rejection && !VotingPluginWire.SUB_VOTE.equals(kind)
                && !VotingPluginWire.SUB_VOTE_ONLINE.equals(kind)) return true;
        UUID id = UUID.fromString(entry.envelope().getFields().get(VotingPluginWire.K_VOTE_ID));
        VoteTimeQueue source = findQueuedVote(id);
        if (source == null) return true;
        Map<String, String> fields = entry.envelope().getFields();
        if (rejection) {
            // Rejection envelopes carry no vote timestamp. Their stable occurrence ID,
            // UUID and service identify the notice; never release an uncommitted owner.
            if (!source.isDelayRejected() || !source.isProcessed()
                    || !java.util.Objects.equals(source.getService(), fields.get(VotingPluginWire.K_SERVICE))
                    || !java.util.Objects.equals(source.getUuid(), fields.get(VotingPluginWire.K_UUID))) return false;
            return !source.isDeliveryStateDirty() || persistTimeVoteDelivery(source);
        }
        if (!java.util.Objects.equals(source.getService(), fields.get(VotingPluginWire.K_SERVICE))
                || !Long.toString(source.getTime()).equals(fields.get(update ? VotingPluginWire.K_LAST_VOTE_TIME : VotingPluginWire.K_TIME))) return false;
        String uuid = fields.get(update ? VotingPluginWire.K_PLAYER_UUID : VotingPluginWire.K_UUID);
        if (source.getUuid() != null && !source.getUuid().isBlank()) {
            if (!UUID.fromString(source.getUuid()).equals(UUID.fromString(uuid))) return false;
        } else if (update || !java.util.Objects.equals(source.getName(), fields.get(VotingPluginWire.K_PLAYER))) return false;
        String key = (update ? ACCEPTED_UPDATE_PREFIX : ACCEPTED_REWARD_PREFIX) + entry.server();
        String previous = source.getHttpBroadcastDeliveryId(key);
        if (previous != null && !id.toString().equals(previous)) return false;
        if (id.toString().equals(previous) && !source.isDeliveryStateDirty()) return true;
        source.setHttpBroadcastDeliveryId(key, id.toString());
        return persistTimeVoteDelivery(source);
    }

	private boolean hasRecordedRewardAcceptance(String server, OfflineBungeeVote owner) {
		if (owner.getVoteId() == null) return false;
        ReliableVoteDeliveryOutbox.Entry entry = reliableVoteDeliveryOutbox == null ? null
                : reliableVoteDeliveryOutbox.find(server, owner.getVoteId(), VotingPluginWire.SUB_VOTE).orElse(null);
        if (entry != null && matchesCachedOutboxIdentity(entry, owner)) return true;
		LiveVoteRetryState retry = liveVoteRetries.get(owner.getVoteId());
		if (retry != null && retry.deliveredRewardServers.stream().anyMatch(target -> target.equalsIgnoreCase(server))) return true;
		VoteTimeQueue source = findQueuedVote(owner.getVoteId());
		return source != null && owner.getVoteId().toString().equals(source.getHttpBroadcastDeliveryId(ACCEPTED_REWARD_PREFIX + server));
	}

	private void markRewardJournalTargets(OfflineBungeeVote owner, Set<String> targets) {
		for (String server : targets) {
			String key = owner.getVoteId() + ":reward:" + server;
			owner.setHttpDeliveryId(REWARD_JOURNAL_TARGET_PREFIX + server,
					UUID.nameUUIDFromBytes(key.getBytes(StandardCharsets.UTF_8)).toString());
		}
	}

	private boolean isIncompleteRewardJournalOwner(OfflineBungeeVote vote) {
		if (vote == null || vote.isRewardDelivered()) return false;
		for (String key : vote.getHttpDeliveryIds().keySet()) {
			if (key.startsWith(REWARD_JOURNAL_TARGET_PREFIX)) return true;
		}
		return false;
	}

	private boolean reconcileOnlineRewardAcceptance(String uuid, OfflineBungeeVote owner) {
		if (owner.getVoteId() == null || owner.isRewardDelivered()) return true;
        if (reliableVoteDeliveryOutbox != null) {
            for (ReliableVoteDeliveryOutbox.Entry entry : reliableVoteDeliveryOutbox.snapshot()) {
                if (!VotingPluginWire.SUB_VOTE_ONLINE.equals(entry.envelope().getSubChannel())
                        || !owner.getVoteId().toString().equalsIgnoreCase(
                                entry.envelope().getFields().get(VotingPluginWire.K_VOTE_ID))) continue;
                if (!matchesCachedOutboxIdentity(entry, owner)) return false;
                owner.setRewardDelivered(true);
                owner.setDeliveryStateDirty(true);
                if (!retainCachedRewardAcceptance(entry.server(), owner)) return false;
                return persistOnlineVoteDelivery(uuid, owner);
            }
        }
		LiveVoteRetryState retry = liveVoteRetries.get(owner.getVoteId());
		VoteTimeQueue source = findQueuedVote(owner.getVoteId());
		Set<String> accepted = restoreAcceptedRewardServers(source, owner.getVoteId());
		boolean single = retry != null ? !retry.sendVotesToAllServers
				: !restoreRewardRoutingMode(source, owner.getVoteId(), accepted);
		if (single && (!accepted.isEmpty() || retry != null && !retry.deliveredRewardServers.isEmpty())) {
			owner.setRewardDelivered(true);
			owner.setDeliveryStateDirty(true);
			return persistOnlineVoteDelivery(uuid, owner);
		}
		return true;
	}

	private boolean retainCachedRewardAcceptance(String server, OfflineBungeeVote owner) {
		if (owner.getVoteId() == null) return true;
		if (!owner.isRewardDelivered() && hasRecordedRewardAcceptance(server, owner)) {
			owner.setRewardDelivered(true);
			owner.setDeliveryStateDirty(true);
		}
		if (!owner.isRewardDelivered()) return true;
		LiveVoteRetryState retry = liveVoteRetries.get(owner.getVoteId());
		if (retry != null) retry.deliveredRewardServers.add(server);
		VoteTimeQueue source = findQueuedVote(owner.getVoteId());
		if (source == null) return true;
		String key = ACCEPTED_REWARD_PREFIX + server;
		String id = owner.getVoteId().toString();
		String previous = source.getHttpBroadcastDeliveryId(key);
		if (previous != null && !id.equals(previous)) return false;
		if (id.equals(previous) && !source.isDeliveryStateDirty()) return true;
		source.setHttpBroadcastDeliveryId(key, id);
		return persistTimeVoteDelivery(source);
	}

    private boolean hasPluginMessageRoutingMetadata(VoteTimeQueue source) {
        return source != null && (source.getHttpBroadcastDeliveryId(
                VotingPluginWire.REWARD_ROUTING_MODE_KEY + ":all") != null
                || source.getHttpBroadcastDeliveryId(VotingPluginWire.REWARD_ROUTING_MODE_KEY + ":single") != null
                || source.getHttpBroadcastDeliveryIds().keySet().stream()
                        .anyMatch(key -> key.startsWith(ACCEPTED_UPDATE_PREFIX)));
    }

	private boolean retainStandaloneBroadcastProgress(OfflineBungeeVote owner) {
		if (owner.getVoteId() == null) return true;
		LiveVoteRetryState retry = liveVoteRetries.get(owner.getVoteId());
		VoteTimeQueue source = findQueuedVote(owner.getVoteId());
        if (method != BungeeMethod.PLUGINMESSAGING
                && (retry == null || !retry.pluginMessageRouting) && !hasPluginMessageRoutingMetadata(source)) return true;
		if (retry != null) retry.broadcastForwardedServers.addAll(owner.getBroadcastForwardedServers());
		if (source == null) return true;
		boolean changed = source.getBroadcastForwardedServers().addAll(owner.getBroadcastForwardedServers());
		return !changed && !source.isDeliveryStateDirty() || persistTimeVoteDelivery(source);
	}

	private OfflineBungeeVote findCachedBroadcastOwner(String uuid, UUID voteId) {
		for (OfflineBungeeVote cached : getVoteCacheHandler().getOnlineVotes(uuid))
			if (voteId.equals(cached.getVoteId())) return cached;
		return null;
	}

	private boolean persistQueuedRewardAcceptance(LiveVoteRetryState retry, UUID voteId) {
		if (!retry.pluginMessageRouting || retry.queuedVote == null) return true;
		return retainIncomingVoteForRestart(new PendingIncomingVote(voteId, retry.player, retry.service, retry.time));
	}

	private boolean restoreRewardRoutingMode(VoteTimeQueue queued, UUID voteId, Set<String> accepted) {
		String all = queued == null ? null : queued.getHttpBroadcastDeliveryId(VotingPluginWire.REWARD_ROUTING_MODE_KEY + ":all");
		String single = queued == null ? null : queued.getHttpBroadcastDeliveryId(VotingPluginWire.REWARD_ROUTING_MODE_KEY + ":single");
		if (all == null && single == null) return accepted.isEmpty() && getConfig().getSendVotesToAllServers();
		if (all != null && single != null || !voteId.toString().equals(all == null ? single : all))
			throw new IllegalStateException("Invalid persisted reward routing mode");
		return all != null;
	}

	private Set<String> restorePlannedRewardServers(VoteTimeQueue queued, UUID voteId) {
		Set<String> planned = new LinkedHashSet<>();
		for (Map.Entry<String, String> target : queued.getHttpBroadcastDeliveryIds().entrySet()) {
			if (!target.getKey().startsWith(VotingPluginWire.PLANNED_REWARD_TARGET_PREFIX)) continue;
			if (!voteId.toString().equals(target.getValue()))
				throw new IllegalStateException("Reward target plan does not match its vote occurrence");
			planned.add(resolveRewardServer(target.getKey().substring(VotingPluginWire.PLANNED_REWARD_TARGET_PREFIX.length())));
		}
		return planned;
	}

	private Set<String> restoreAcceptedRewardServers(VoteTimeQueue queued, UUID voteId) {
		Set<String> accepted = new LinkedHashSet<>();
		if (queued == null) return accepted;
        // Admission into the durable outbox already owns this occurrence on its original backend.
        // Recover that target before sampling a reconnect's current backend.
        if (reliableVoteDeliveryOutbox != null) {
            for (ReliableVoteDeliveryOutbox.Entry entry : reliableVoteDeliveryOutbox.snapshot()) {
                String kind = entry.envelope().getSubChannel();
                if ((!VotingPluginWire.SUB_VOTE.equals(kind) && !VotingPluginWire.SUB_VOTE_ONLINE.equals(kind))
                        || !voteId.toString().equalsIgnoreCase(entry.envelope().getFields().get(VotingPluginWire.K_VOTE_ID))) continue;
                if (!persistTimedReceiptOwner(entry)) throw new IllegalStateException("Unable to retain original reward target");
            }
        }
		for (Map.Entry<String, String> marker : queued.getHttpBroadcastDeliveryIds().entrySet()) {
			if (!marker.getKey().startsWith(ACCEPTED_REWARD_PREFIX)) continue;
			if (!voteId.toString().equals(marker.getValue()))
				throw new IllegalStateException("Accepted reward marker does not match its vote occurrence");
			accepted.add(resolveAcceptedRewardServer(marker.getKey()));
		}
		return accepted;
	}

	private String resolveAcceptedRewardServer(String key) {
		return resolveRewardServer(key.substring(ACCEPTED_REWARD_PREFIX.length()));
	}

	private String resolveRewardServer(String stored) {
		for (String configured : getAllConfiguredServers())
			if (configured.equalsIgnoreCase(stored)) return configured;
		return stored;
	}

	private String rewardJournalDeliveryId(OfflineBungeeVote owner, String server) {
		String encoded = owner.getHttpDeliveryId(REWARD_JOURNAL_TARGET_PREFIX + server);
		return encoded;
	}

	private boolean isRewardJournalOwner(OfflineBungeeVote vote) {
		if (vote == null) return false;
		for (String key : vote.getHttpDeliveryIds().keySet()) {
			if (key.startsWith(REWARD_JOURNAL_TARGET_PREFIX)) return true;
		}
		return false;
	}

	/** Retries cleanup for an owner whose target rows were already materialized. */
	private boolean retryCompletedRewardJournalOwner(String uuid, OfflineBungeeVote vote) {
		if (uuid == null || vote == null || !vote.isRewardDelivered() || !isRewardJournalOwner(vote)) return false;
		if (vote.isProxyBroadcastHandled() && !vote.isProxyBroadcastComplete()) return false;
		if (!getVoteCacheHandler().tryRemoveOnlineVote(uuid, vote)) {
			scheduleCachedVoteDeliveryRetry();
		}
		return true;
	}

	private boolean materializeRewardJournalOwner(String uuid, OfflineBungeeVote owner) {
		for (Map.Entry<String, String> entry : owner.getHttpDeliveryIds().entrySet()) {
			if (!entry.getKey().startsWith(REWARD_JOURNAL_TARGET_PREFIX)) continue;
			String normalizedServer = entry.getKey().substring(REWARD_JOURNAL_TARGET_PREFIX.length());
			if (normalizedServer.isEmpty()) continue;
			String server = normalizedServer;
			for (String configured : getAllConfiguredServers()) {
				if (configured.equalsIgnoreCase(normalizedServer)) {
					server = configured;
					break;
				}
			}
			if (hasRecordedRewardAcceptance(server, owner)) {
				owner.setHttpDeliveryId(entry.getKey(), null);
				continue;
			}
			String deliveryId = entry.getValue();
			OfflineBungeeVote reward = createCachedRewardVote(owner.getVoteId(), owner.getPlayerName(), owner.getUuid(),
					owner.getService(), owner.getTime(), owner.isRealVote(), owner.getText(),
					owner.isProxyBroadcastHandled(), owner.isWasOnline(), owner.isWasOnlineKnown());
			if (owner.isDelayValidationKnown()) reward.setDelayValidated(owner.isDelayValidated());
			else reward.clearDelayValidation();
			reward.setHttpDeliveryId(server, deliveryId);
			if (!getVoteCacheHandler().addServerVoteDurably(server, reward)) return false;
		}
		owner.setRewardDelivered(true);
		owner.setDeliveryStateDirty(true);
		if (!persistOnlineVoteDelivery(uuid, owner)) return false;
		if (!owner.isProxyBroadcastHandled() || owner.isProxyBroadcastComplete()) {
			if (!getVoteCacheHandler().tryRemoveOnlineVote(uuid, owner)) {
				scheduleCachedVoteDeliveryRetry();
			}
		}
		return true;
	}

	private OfflineBungeeVote createCachedRewardVote(OfflineBungeeVote deliveryState,
			boolean standaloneProxyBroadcast) {
		OfflineBungeeVote vote = new OfflineBungeeVote(deliveryState.getVoteId(), deliveryState.getPlayerName(),
				deliveryState.getUuid(), deliveryState.getService(), deliveryState.getTime(), deliveryState.isRealVote(),
				deliveryState.getText(), standaloneProxyBroadcast, false, Collections.emptySet(), Collections.emptySet(),
				false, OfflineBungeeVote.decodeHttpDeliveryIds(deliveryState.encodeHttpDeliveryIds()),
				Collections.emptyMap());
		if (deliveryState.isWasOnlineKnown()) vote.setWasOnline(deliveryState.isWasOnline());
		if (deliveryState.isDelayValidationKnown()) vote.setDelayValidated(deliveryState.isDelayValidated());
		else vote.clearDelayValidation();
		return vote;
	}

	protected boolean persistUncachedStandaloneBroadcast(String uuid, OfflineBungeeVote state,
			boolean alreadyPersisted) {
		if (alreadyPersisted || state == null || state.isProxyBroadcastComplete()) return true;
		// This canonical row retries only the standalone broadcast. Reward delivery
		// remains owned by the target-specific server/online cache entry.
		state.setRewardDelivered(true);
		state.setBroadcastForwarded(false);
		if (getVoteCacheHandler().addOnlineVoteDurably(uuid, state)) return true;
		boolean retained = getVoteCacheHandler().retainOnlineVoteForPersistenceRetry(uuid, state);
		if (retained) scheduleCachedVoteDeliveryRetry();
		return false;
	}

	protected boolean persistAndSendStandaloneBroadcast(String uuid, OfflineBungeeVote state,
			Set<String> remainingTargets, Set<String> forwardedServers) {
		if (!getVoteCacheHandler().addOnlineVoteDurably(uuid, state)) {
			boolean retained = getVoteCacheHandler().retainOnlineVoteForPersistenceRetry(uuid, state);
			if (retained) scheduleCachedVoteDeliveryRetry();
			return false;
		}
		if (state.isDeliveryStateDirty() && !persistOnlineVoteDelivery(uuid, state)) return false;
		if (!retainStandaloneBroadcastProgress(state)) return false;
		for (String target : remainingTargets) {
			Set<String> forwarded = sendProxyBroadcast(Collections.singleton(target), uuid, state.getPlayerName(),
					state.getService(), state.getTime(), state.getText(),
					state.isWasOnlineKnown() && state.isWasOnline(), state);
			forwardedServers.addAll(forwarded);
			if (state.getBroadcastForwardedServers().addAll(forwarded) || state.isDeliveryStateDirty()) {
				state.setBroadcastForwarded(state.isProxyBroadcastComplete());
				if (!retainStandaloneBroadcastProgress(state)) return false;
				if (!persistOnlineVoteDelivery(uuid, state)) return false;
			}
		}
		return true;
	}
	private static final class PendingPresenceHandoff {
		private UUID requestId;
		private final UUID playerUuid;
		private final String playerName;
		private final String uuid;
		private final String server;
		private final UUID connectionId;
		private final UUID backendIncarnationId;
		private final long backendStartedAt;
		private final long conflictSequence;
		private final long createdAt;

		private PendingPresenceHandoff(String playerName, String uuid, String server, UUID connectionId,
				UUID backendIncarnationId, long backendStartedAt, long conflictSequence, long createdAt) {
			this.playerUuid = parsePlayerUuid(uuid);
			this.playerName = playerName;
			this.uuid = uuid;
			this.server = server;
			this.connectionId = connectionId;
			this.backendIncarnationId = backendIncarnationId;
			this.backendStartedAt = backendStartedAt;
			this.conflictSequence = conflictSequence;
			this.createdAt = createdAt;
		}

		private static UUID parsePlayerUuid(String uuid) {
			try {
				return UUID.fromString(uuid.trim());
			} catch (Exception ignored) {
				return null;
			}
		}
	}

	private record ControlEnrollmentChallenge(UUID requestId, String endpoint, String challenge,
			long expiresAtNanos) { }

	public abstract void warn(String message);

	public abstract ScheduledExecutorService getScheduler();
}
