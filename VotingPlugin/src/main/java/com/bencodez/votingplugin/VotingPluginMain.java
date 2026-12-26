package com.bencodez.votingplugin;

import java.io.File;
import java.io.IOException;
import java.time.LocalDateTime;
import java.time.YearMonth;
import java.time.ZoneId;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map.Entry;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.zip.ZipEntry;
import java.util.zip.ZipInputStream;

import org.bukkit.Bukkit;
import org.bukkit.Material;
import org.bukkit.OfflinePlayer;
import org.bukkit.configuration.ConfigurationSection;
import org.bukkit.configuration.file.FileConfiguration;
import org.bukkit.entity.Player;
import org.bukkit.event.HandlerList;
import org.bukkit.permissions.Permission;
import org.bukkit.permissions.PermissionDefault;
import org.bukkit.plugin.PluginManager;

import com.bencodez.advancedcore.AdvancedCorePlugin;
import com.bencodez.advancedcore.api.command.CommandHandler;
import com.bencodez.advancedcore.api.inventory.editgui.EditGUIButton;
import com.bencodez.advancedcore.api.inventory.editgui.valuetypes.EditGUIValueNumber;
import com.bencodez.advancedcore.api.item.ItemBuilder;
import com.bencodez.advancedcore.api.javascript.JavascriptPlaceholderRequest;
import com.bencodez.advancedcore.api.messages.PlaceholderUtils;
import com.bencodez.advancedcore.api.player.UuidLookup;
import com.bencodez.advancedcore.api.rewards.DirectlyDefinedReward;
import com.bencodez.advancedcore.api.rewards.Reward;
import com.bencodez.advancedcore.api.rewards.RewardEditData;
import com.bencodez.advancedcore.api.rewards.RewardOptions;
import com.bencodez.advancedcore.api.rewards.RewardPlaceholderHandle;
import com.bencodez.advancedcore.api.rewards.injected.RewardInject;
import com.bencodez.advancedcore.api.rewards.injected.RewardInjectConfigurationSection;
import com.bencodez.advancedcore.api.rewards.injected.RewardInjectInt;
import com.bencodez.advancedcore.api.rewards.injected.RewardInjectValidator;
import com.bencodez.advancedcore.api.rewards.injectedrequirement.RequirementInjectConfigurationSection;
import com.bencodez.advancedcore.api.user.AdvancedCoreUser;
import com.bencodez.advancedcore.api.user.UserStartup;
import com.bencodez.simpleapi.file.YMLConfig;
import com.bencodez.simpleapi.servercomm.global.GlobalMessageHandler;
import com.bencodez.simpleapi.servercomm.pluginmessage.PluginMessageHandler;
import com.bencodez.simpleapi.skull.SkullCache;
import com.bencodez.simpleapi.sql.mysql.config.MysqlConfigSpigot;
import com.bencodez.simpleapi.time.ParsedDuration;
import com.bencodez.simpleapi.updater.Updater;
import com.bencodez.votingplugin.broadcast.BroadcastHandler;
import com.bencodez.votingplugin.backendproxy.BackendOrderedVoteOverflowQueue;
import com.bencodez.votingplugin.backendproxy.BackendProxyHandler;
import com.bencodez.votingplugin.backendproxy.cache.ProcessedVoteCache;
import com.bencodez.votingplugin.backgroundtask.VotingPluginBackgroundTask;
import com.bencodez.votingplugin.backendproxy.BackendProxyRewardRegistrar;
import com.bencodez.votingplugin.broadcast.BroadcastSettings;
import com.bencodez.votingplugin.proxy.BungeeMethod;
import com.bencodez.votingplugin.commands.CommandLoader;
import com.bencodez.votingplugin.commands.executers.CommandAdminVote;
import com.bencodez.votingplugin.commands.gui.AdminGUI;
import com.bencodez.votingplugin.commands.tabcompleter.AdminVoteTabCompleter;
import com.bencodez.votingplugin.commands.tabcompleter.AliasCommandFilterListener;
import com.bencodez.votingplugin.config.BungeeSettings;
import com.bencodez.votingplugin.config.Config;
import com.bencodez.votingplugin.config.ConfigVoteSites;
import com.bencodez.votingplugin.config.GUI;
import com.bencodez.votingplugin.config.ShopFile;
import com.bencodez.votingplugin.config.SpecialRewardsConfig;
import com.bencodez.votingplugin.config.VotingPluginConfigHealth;
import com.bencodez.votingplugin.cooldown.CoolDownCheck;
import com.bencodez.votingplugin.control.BackendControlAutoEnrollment;
import com.bencodez.votingplugin.control.BackendControlConnector;
import com.bencodez.votingplugin.data.ServerData;
import com.bencodez.votingplugin.maintenance.AutoCreateVoteSitesReminderService;
import com.bencodez.votingplugin.maintenance.AutoCreateVoteSitesReminderService.Settings;
import com.bencodez.votingplugin.core.maintenance.AutoCreateVoteSitesReminderState;
import com.bencodez.votingplugin.discord.DiscordHandler;
import com.bencodez.votingplugin.listeners.BlockBreak;
import com.bencodez.votingplugin.integration.votifier.VotifierIntegration;
import com.bencodez.votingplugin.listeners.PlayerInteract;
import com.bencodez.votingplugin.listeners.PlayerJoinEvent;
import com.bencodez.votingplugin.listeners.PlayerVoteListener;
import com.bencodez.votingplugin.listeners.SignChange;
import com.bencodez.votingplugin.listeners.VotiferEvent;
import com.bencodez.votingplugin.listeners.VotifierVoteOverflowQueue;
import com.bencodez.votingplugin.listeners.VotingPluginUpdateEvent;
import com.bencodez.votingplugin.placeholders.MVdWPlaceholders;
import com.bencodez.votingplugin.placeholders.PlaceHolders;
import com.bencodez.votingplugin.placeholders.PlaceholderPlayerPresence;
import com.bencodez.votingplugin.placeholders.VotingPluginExpansion;
import com.bencodez.votingplugin.presets.VoteSitePresetSetupHandler;
import com.bencodez.votingplugin.proxy.control.HostedControlManager;
import com.bencodez.votingplugin.util.BoundedScheduledExecutor;
import com.bencodez.votingplugin.util.BukkitCompletionScheduler;
import com.bencodez.votingplugin.util.ControlCredentialFile.PendingAutoEnrollment;
import com.bencodez.votingplugin.rewards.VotingPluginRewardRegistrar;
import com.bencodez.votingplugin.servicesites.ServiceSiteHandler;
import com.bencodez.votingplugin.signs.Signs;
import com.bencodez.votingplugin.specialrewards.NameMCLikeCheckerTask;
import com.bencodez.votingplugin.specialrewards.SpecialRewards;
import com.bencodez.votingplugin.specialrewards.SpecialRewardsRewardRegistrar;
import com.bencodez.votingplugin.specialrewards.votemilestones.VoteMilestoneRewardRegistrar;
import com.bencodez.votingplugin.specialrewards.votemilestones.VoteMilestonesManager;
import com.bencodez.votingplugin.specialrewards.voteparty.VoteParty;
import com.bencodez.votingplugin.specialrewards.voteparty.VotePartyRewardRegistrar;
import com.bencodez.votingplugin.specialrewards.votestreak.VoteStreakHandler;
import com.bencodez.votingplugin.specialrewards.votestreak.VoteStreakRewardRegistrar;
import com.bencodez.votingplugin.test.VoteTester;
import com.bencodez.votingplugin.timequeue.TimeQueueHandler;
import com.bencodez.votingplugin.topvoter.TopVoter;
import com.bencodez.votingplugin.topvoter.TopVoterHandler;
import com.bencodez.votingplugin.topvoter.TopVoterPlayer;
import com.bencodez.votingplugin.topvoter.TopVoterState;
import com.bencodez.votingplugin.topvoter.TopVoterRewardRegistrar;
import com.bencodez.votingplugin.updater.CheckUpdate;
import com.bencodez.votingplugin.user.UserManager;
import com.bencodez.votingplugin.user.VotingPluginUser;
import com.bencodez.votingplugin.version.VotingPluginVersionInfo;
import com.bencodez.votingplugin.votelog.VoteLogMysqlTable;
import com.bencodez.votingplugin.votelog.VoteLogManager;
import com.bencodez.votingplugin.votelog.listeners.PlayerPostVoteLoggerListener;
import com.bencodez.votingplugin.votelog.listeners.PlayerSpecialRewardLoggerListener;
import com.bencodez.votingplugin.votelog.listeners.VoteMilestoneVoteLogListener;
import com.bencodez.votingplugin.votelog.listeners.VoteShopPurchaseLoggerListener;
import com.bencodez.votingplugin.votereminding.VoteRemindersLegacyMigrator;
import com.bencodez.votingplugin.votereminding.VoteRemindersListener;
import com.bencodez.votingplugin.votereminding.VoteReminderRewardRegistrar;
import com.bencodez.votingplugin.votereminding.VoteRemindersManager;
import com.bencodez.votingplugin.votereminding.store.UserDataVoteReminderCooldownStore;
import com.bencodez.votingplugin.voteshop.VoteShopManager;
import com.bencodez.votingplugin.voteshop.VoteShopRewardRegistrar;
import com.bencodez.votingplugin.votesites.VoteSite;
import com.bencodez.votingplugin.votesites.VoteSiteManager;
import com.bencodez.votingplugin.votesites.VoteSiteRewardRegistrar;
import com.bencodez.votingplugin.webhook.VotingPluginWebhooks;
import com.bencodez.votingplugin.webhook.VotingPluginWebhookManager;
import com.bencodez.votingplugin.webhook.WebhookRewardEntry;
import com.bencodez.votingplugin.webhook.WebhookRewardParser;

import lombok.Getter;
import lombok.Setter;

public class VotingPluginMain extends AdvancedCorePlugin {

	@Getter
	public static VotingPluginMain plugin;

	/** Exact backend plugin file name Bukkit uses when consuming its update folder. */
	public File getLoadedPluginJarFile() {
		return getFile();
	}

	@Getter
	@Setter
	private ArrayList<CommandHandler> adminVoteCommand;

	@Getter
	private LinkedHashMap<java.util.UUID, ArrayList<String>> advancedTab = new LinkedHashMap<>();

	@Getter
	private BroadcastHandler broadcastHandler;

	@Getter
	private com.bencodez.votingplugin.streaks.VoteStreaksMenu voteStreaksMenu;

	@Getter
	private BackendProxyHandler backendProxyHandler;
	private ProcessedVoteCache backendProcessedVoteCache;
	private BackendOrderedVoteOverflowQueue backendOrderedVoteOverflowQueue;
	private final AtomicReference<GlobalMessageHandler> backendPluginMessageTarget = new AtomicReference<>();
	private PluginMessageHandler backendPluginMessageRelay;
	private com.bencodez.simpleapi.servercomm.pluginmessage.PluginMessage backendPluginMessageRelayOwner;
	private volatile BackendControlAutoEnrollment backendControlAutoEnrollment;
	private volatile BackendControlConnector backendControlConnector;
	private final ScheduledExecutorService backendControlConnectorLifecycle = Executors.newSingleThreadScheduledExecutor(runnable -> {
		Thread thread = new Thread(runnable, "votingplugin-control-backend-connector-lifecycle");
		thread.setDaemon(true);
		return thread;
	});
	private boolean backendControlConnectorReconcileRequested;
	private boolean backendControlConnectorReconcileQueued;
	private volatile boolean backendControlConnectorStopping;
	private volatile HostedControlManager backendHostedControlManager;
	private volatile HostedControlManager.HostConfiguration backendHostedControlConfiguration;
	private volatile HostedControlManager backendHostedControlActiveManager;
	private volatile HostedControlManager.HostConfiguration backendHostedControlActiveConfiguration;
	private final Set<HostedControlManager> backendHostedControlManagers = java.util.concurrent.ConcurrentHashMap.newKeySet();
	private final ExecutorService backendHostedControlLifecycle = Executors.newSingleThreadExecutor(runnable -> {
		Thread thread = new Thread(runnable, "votingplugin-control-backend-host-lifecycle");
		thread.setDaemon(true);
		return thread;
	});
	private volatile boolean backendHostedControlLifecycleFailed;
	private volatile boolean backendHostedControlStopping;

	@Getter
	private BungeeSettings bungeeSettings;

	@Getter
	private CheckUpdate checkUpdate;

	@Getter
	private CommandLoader commandLoader;

	/** Runtime command identity is captured at startup; configuration reload does not rename it. */
	public String getVoteCommandPrefix() {
		return "/" + (commandLoader == null ? "vote" : commandLoader.getVoteCommandName());
	}

	public boolean isVoteCommandEnabled() {
		return commandLoader == null || commandLoader.isVoteCommandEnabled();
	}

	/** Retarget the built-in invalid-command help hint, including existing Config.yml text. */
	public String formatVoteCommandMessage(String message) {
		return message.replace("%votecommand%", getVoteCommandPrefix())
				.replaceAll("(?i)/vote(?=\\s|$|[!.,])", getVoteCommandPrefix());
	}

	@Getter
	private NameMCLikeCheckerTask nameMCLikeCheckerTask;

	@Getter
	private Config configFile;

	@Getter
	private ConfigVoteSites configVoteSites;

	@Getter
	private CoolDownCheck coolDownCheck;

	@Getter
	private GUI gui;

	@Getter
	private ShopFile shopFile;

	@Getter
	private MVdWPlaceholders mvdwPlaceholders;

	@Getter
	private PlaceHolders placeholders;

	@Getter
	private final PlaceholderPlayerPresence placeholderPlayerPresence = new PlaceholderPlayerPresence();

	@Getter
	private final com.bencodez.votingplugin.user.OfflineVoteOwnerHandoffs offlineVoteOwnerHandoffs =
			new com.bencodez.votingplugin.user.OfflineVoteOwnerHandoffs();

	@Getter
	private VoteTester voteTester;



	@Getter
	private ServerData serverData;

	@Getter
	@Setter
	private Signs signs;

	@Getter
	private SpecialRewards specialRewards;

	@Getter
	private SpecialRewardsConfig specialRewardsConfig;


	@Getter
	private TopVoterHandler topVoterHandler;

	@Getter
	private TopVoterState topVoterState;
	private volatile com.bencodez.votingplugin.topvoter.TopVoterDisplayFilter topVoterDisplayFilter;


	@Getter
	@Setter
	private Updater updater;


	@Getter
	@Setter
	private VoteShopManager voteShopManager;

	@Getter
	@Setter
	private ArrayList<CommandHandler> voteCommand;

	@Getter
	private VoteParty voteParty;

	@Getter
	private VoteRemindersManager voteRemindersManager;

	@Getter
	private VoteSiteManager voteSiteManager;



	@Getter
	private ScheduledExecutorService voteTimer;
	private volatile AutoCreateVoteSitesReminderService autoCreateVoteSitesSetupReminder;
	private ScheduledExecutorService autoCreateVoteSitesReminderWorker;

	@Getter
	private UserManager votingPluginUserManager;

	@Getter
	private TimeQueueHandler timeQueueHandler;

	@Getter
	private ServiceSiteHandler serviceSiteHandler;



	@Getter
	@Setter
	private VoteSitePresetSetupHandler presetHandler;

	@Getter
	private DiscordHandler discordHandler;

	private volatile VotingPluginBackgroundTask backgroundTask;
	private volatile AtomicBoolean basicBungeeUpdateRunning;
	private final AtomicBoolean unloadInProgress = new AtomicBoolean();
	private Set<String> completedUnloadSteps;
	private java.util.concurrent.CompletionStage<Void> signShutdownPublication;

	private synchronized AtomicBoolean basicBungeeUpdateAdmission() {
		if (basicBungeeUpdateRunning == null) basicBungeeUpdateRunning = new AtomicBoolean();
		return basicBungeeUpdateRunning;
	}
	private VotingPluginVersionInfo versionInfo;
	private VotingPluginConfigHealth configHealth;
	private VotifierIntegration votifierIntegration;
	@Getter
	private volatile VotifierVoteOverflowQueue votifierVoteOverflowQueue;
    private VotiferEvent localVotifierListener;
    private boolean acceptedVoteIngressRegistered;
    private boolean timeQueueIngressRegistered;
    private volatile boolean localVotifierIngressReady;
    private volatile boolean localVotifierIngressClosed;
    private volatile long dateVoteIngressGeneration;
	private VoteLogManager voteLogManager;
	private VotingPluginWebhookManager webhookManager;

	public boolean isUpdate() {
		return backgroundTask != null && backgroundTask.isRequested();
	}

	public void setUpdate(boolean update) {
		backgroundTask().setRequested(update);
	}

	private synchronized VotingPluginBackgroundTask backgroundTask() {
		if (backgroundTask == null) backgroundTask = new VotingPluginBackgroundTask(this);
		return backgroundTask;
	}

	public boolean isUpdateStarted() {
		return backgroundTask != null && backgroundTask.isRunning();
	}

	public long getLastBackgroundTaskTimeTaken() {
		return backgroundTask == null ? -1 : backgroundTask.getLastRunTimeSeconds();
	}

	public void addDirectlyDefinedRewards(DirectlyDefinedReward directlyDefinedReward) {
		getRewardHandler().addDirectlyDefined(directlyDefinedReward);
	}


	/**
	 * Capture live player state without crossing Folia ownership boundaries.
	 * Completion runs after every player owner callback has finished.
	 */
	public void captureOnlineTopVoterIgnore(java.util.function.Consumer<java.util.Map<UUID, Boolean>> completion) {
		captureOnlineTopVoterIgnore(completion, () -> completion.accept(java.util.Map.of()));
	}

	public void captureOnlineTopVoterIgnore(java.util.function.Consumer<java.util.Map<UUID, Boolean>> completion,
			Runnable failureCompletion) {
		java.util.Objects.requireNonNull(completion, "completion");
		java.util.Objects.requireNonNull(failureCompletion, "failureCompletion");
		try {
			getBukkitScheduler().runTask(this, () -> {
				java.util.List<Player> players = new java.util.ArrayList<>(Bukkit.getOnlinePlayers());
				if (players.isEmpty()) {
					completion.accept(java.util.Map.of());
					return;
				}
				java.util.concurrent.ConcurrentHashMap<UUID, Boolean> captured = new java.util.concurrent.ConcurrentHashMap<>();
				java.util.concurrent.atomic.AtomicInteger remaining = new java.util.concurrent.atomic.AtomicInteger(players.size());
				Runnable maybeComplete = () -> {
					if (remaining.decrementAndGet() == 0) completion.accept(java.util.Map.copyOf(captured));
				};
				for (Player player : players) {
					BukkitCompletionScheduler.run(this, player, () -> {
							try {
								if (!player.isOnline()) return;
								UUID storageUuid = getPlaceholderPlayerPresence().storageUuid(player);
								if (storageUuid == null) storageUuid = placeholderStorageUuid(player, getOptions().isOnlineMode());
								if (storageUuid != null) captured.put(storageUuid,
										player.hasPermission("VotingPlugin.TopVoter.Ignore"));
							} finally { maybeComplete.run(); }
						}, maybeComplete, maybeComplete);
				}
			});
		} catch (RuntimeException failure) {
			debug(failure);
			failureCompletion.run();
		}
	}

	public void basicBungeeUpdate() {
		AtomicBoolean admission = basicBungeeUpdateAdmission();
		if (!admission.compareAndSet(false, true)) return;
		captureOnlineTopVoterIgnore(online -> {
			try {
				getUserManager().getDataManager().getTimer().execute(() -> {
					ArrayList<CompletableFuture<Void>> replays = new ArrayList<>();
					for (java.util.Map.Entry<UUID, Boolean> entry : online.entrySet()) {
						try {
							VotingPluginUser user = getVotingPluginUserManager().getVotingPluginUser(entry.getKey(), false);
							if (user == null) continue;
							user.cache();
							replays.add(user.offVoteWithCapturedTopVoterIgnoreAsync(entry.getValue().booleanValue())
									.thenRun(user::checkOfflineRewards).toCompletableFuture());
						} catch (RuntimeException failure) {
							debug(failure);
							replays.add(CompletableFuture.failedFuture(failure));
						}
					}
					CompletableFuture.allOf(replays.toArray(new CompletableFuture<?>[0]))
							.whenComplete((ignored, failure) -> {
								if (failure != null) debug(failure);
								admission.set(false);
							});
				});
			} catch (RuntimeException failure) {
				admission.set(false);
				debug(failure);
			}
		}, () -> admission.set(false));
	}


	/**
	 * Check votifier.
	 */
	private void checkVotifier() {
		if (votifierIntegration == null) {
			votifierIntegration = new VotifierIntegration(this);
		}
		votifierIntegration.detect();
	}


	private void checkYMLError() {
		if (configHealth == null) {
			configHealth = new VotingPluginConfigHealth(this);
		}
		configHealth.check();
	}


	public String getProfile() {
		return versionInfo == null ? "" : versionInfo.getProfile();
	}

	public String getBuildNumber() {
		return versionInfo == null ? "NOTSET" : versionInfo.getBuildNumber();
	}

	public String getTime() {
		return versionInfo == null ? "" : versionInfo.getTime();
	}

	public boolean isYmlError() {
		return configHealth != null && configHealth.hasYmlError();
	}

	public boolean isVotifierLoaded() {
		return votifierIntegration == null || votifierIntegration.isLoaded();
	}

	public VoteLogMysqlTable getVoteLogMysqlTable() {
		return voteLogManager == null ? null : voteLogManager.getVoteLogMysqlTable();
	}

	public VotingPluginWebhooks getWebhooks() {
		return webhookManager == null ? null : webhookManager.getWebhooks();
	}

	public void loadVoteShopManager() {
		voteShopManager = new VoteShopManager(this);
	}



	@Override
	public FileConfiguration getConfig() {
		return configFile.getData();
	}

	public LinkedHashMap<TopVoter, LinkedHashMap<TopVoterPlayer, Integer>> getTopVoter() {
		return topVoterState.getTopVoters();
	}

	public void setTopVoter(LinkedHashMap<TopVoter, LinkedHashMap<TopVoterPlayer, Integer>> topVoter) {
		topVoterState.setTopVoters(topVoter);
	}

	public LinkedHashMap<TopVoterPlayer, Integer> getTopVoter(TopVoter top) {
		return topVoterState.getTopVoters(top);
	}

	public LinkedHashMap<TopVoterPlayer, Integer> getLastMonthTopVoter() {
		return topVoterState.getLastMonthTopVoters();
	}

	/** Display-only snapshots; raw getters remain the award/accounting contract. */
	public LinkedHashMap<TopVoterPlayer, Integer> getTopVoterDisplay(TopVoter top) {
		return projectTopVoterDisplay(getTopVoter(top));
	}

	public java.util.concurrent.CompletionStage<LinkedHashMap<TopVoterPlayer, Integer>> getTopVoterDisplayAsync(TopVoter top) {
		var filter = topVoterDisplayFilter;
		var raw = new LinkedHashMap<>(getTopVoter(top));
		return filter == null || !isEnabled() ? java.util.concurrent.CompletableFuture.completedFuture(raw)
				: filter.projectAsync(raw, configFile != null && configFile.isHideTopVoterIfNotPlayedBefore());
	}

	private final java.util.concurrent.atomic.AtomicLong topVoterDisplayGeneration = new java.util.concurrent.atomic.AtomicLong();

	public long getTopVoterDisplayGeneration() { return topVoterDisplayGeneration.get(); }

	public LinkedHashMap<TopVoterPlayer, Integer> getLastMonthTopVoterDisplay() {
		return projectTopVoterDisplay(getLastMonthTopVoter());
	}

	public LinkedHashMap<TopVoterPlayer, Integer> getPreviousMonthTopVoterDisplay(YearMonth month) {
		return projectTopVoterDisplay(getPreviousMonthsTopVoters().getOrDefault(month, new LinkedHashMap<>()));
	}

	private LinkedHashMap<TopVoterPlayer, Integer> projectTopVoterDisplay(LinkedHashMap<TopVoterPlayer, Integer> raw) {
		var filter = topVoterDisplayFilter;
		return filter == null || !isEnabled() ? new LinkedHashMap<>(raw)
				: filter.project(raw, configFile != null && configFile.isHideTopVoterIfNotPlayedBefore());
	}

	public void initializeTopVoterDisplayFilter() {
		retireTopVoterDisplayFilter();
		boolean onlineMode = getOptions().isOnlineMode();
		var filter = new com.bencodez.votingplugin.topvoter.TopVoterDisplayFilter(row ->
				com.bencodez.votingplugin.topvoter.TopVoterPresenceIdentity
						.identities(row, onlineMode, UuidLookup.getInstance()::getCachedUUID),
				(row, aliases) -> checkTopVoterPresence(aliases, onlineMode), System::nanoTime,
				this::topVoterDisplayRankingRows);
		registerEvents(filter);
		topVoterDisplayFilter = filter;
	}

	/** Cache capacity follows already loaded rankings, including disjoint historical identities. */
	private long topVoterDisplayRankingRows() {
		var state = topVoterState;
		if (state == null) return 0L;
		long rows = state.getLastMonthTopVoters().size();
		for (var board : state.getTopVoters().values()) if (board != null) rows += board.size();
		for (var board : state.getPreviousMonthsTopVoters().values()) if (board != null) rows += board.size();
		return rows;
	}

	private java.util.concurrent.CompletionStage<com.bencodez.advancedcore.api.user.presence.PlayerPresence>
			checkTopVoterPresence(java.util.List<java.util.UUID> aliases, boolean onlineMode) {
		boolean completeOnlineHistory = onlineMode || aliases.stream().anyMatch(alias ->
				alias != null && alias.version() == 4 && alias.variant() == 2);
		if (!completeOnlineHistory) return checkPlayerPresenceIdentitiesAsync(aliases);
		try {
			return checkPlayerPresenceIdentitiesAsync(aliases, true);
		} catch (NoSuchMethodError | AbstractMethodError unsupported) {
			// Older SDKs can retain a positive but cannot certify the wider absence scope.
			return checkPlayerPresenceIdentitiesAsync(aliases).thenApply(evidence ->
					evidence == com.bencodez.advancedcore.api.user.presence.PlayerPresence.NEVER_JOINED
							? com.bencodez.advancedcore.api.user.presence.PlayerPresence.UNKNOWN : evidence);
		}
	}

	private void retireTopVoterDisplayFilter() {
		topVoterDisplayGeneration.incrementAndGet();
		if (discordHandler != null) discordHandler.retireLeaderboardPublications();
		var filter = topVoterDisplayFilter;
		topVoterDisplayFilter = null;
		if (filter != null) {
			filter.close();
			org.bukkit.event.HandlerList.unregisterAll(filter);
		}
	}

	public LinkedHashMap<YearMonth, LinkedHashMap<TopVoterPlayer, Integer>> getPreviousMonthsTopVoters() {
		return topVoterState.getPreviousMonthsTopVoters();
	}

	public void setPreviousMonthsTopVoters(
			LinkedHashMap<YearMonth, LinkedHashMap<TopVoterPlayer, Integer>> previousMonthsTopVoters) {
		topVoterState.setPreviousMonthsTopVoters(previousMonthsTopVoters);
	}

	public LinkedHashMap<TopVoterPlayer, HashMap<VoteSite, LocalDateTime>> getVoteToday() {
		return topVoterState.getVoteToday();
	}

	public void setVoteToday(LinkedHashMap<TopVoterPlayer, HashMap<VoteSite, LocalDateTime>> voteToday) {
		topVoterState.setVoteToday(voteToday);
	}

	/**
	 * Gets the user.
	 *
	 * @param uuid the uuid
	 * @return the user
	 */
	@Deprecated
	public VotingPluginUser getUser(UUID uuid) {
		return getVotingPluginUserManager().getVotingPluginUser(uuid);
	}



	@Deprecated
	public VoteSite getVoteSite(String site, boolean checkEnabled) {
		return voteSiteManager.getVoteSite(site, checkEnabled);
	}

	@Deprecated
	public String getVoteSiteName(boolean checkEnabled, String... urls) {
		return voteSiteManager.getVoteSiteName(checkEnabled, urls);
	}

	@Deprecated
	public ArrayList<VoteSite> getVoteSitesEnabled() {
		return voteSiteManager.getVoteSitesEnabled();
	}

	@Deprecated
	public String getVoteSiteServiceSite(String name) {
		return voteSiteManager.getVoteSiteServiceSite(name);
	}

	@Deprecated
	public boolean hasVoteSite(String site) {
		return voteSiteManager.hasVoteSite(site);
	}

	@Deprecated
	public boolean isVoteSite(String voteSite) {
		return voteSiteManager.isVoteSite(voteSite);
	}

	private synchronized BackendOrderedVoteOverflowQueue getOrCreateBackendOrderedVoteOverflowQueue() {
		if (backendOrderedVoteOverflowQueue == null && getDataFolder() != null) {
			backendOrderedVoteOverflowQueue = new BackendOrderedVoteOverflowQueue(this);
		}
		return backendOrderedVoteOverflowQueue;
	}

	private synchronized ProcessedVoteCache getOrCreateBackendProcessedVoteCache() {
		if (backendProcessedVoteCache == null) {
			backendProcessedVoteCache = new ProcessedVoteCache(
					new File(getDataFolder(), "BackendProcessedVotes.dat").toPath());
		}
		return backendProcessedVoteCache;
	}

	/**
	 * Returns the same active handler as {@link #getBackendProxyHandler()}, or null when inactive.
	 *
	 * @deprecated Use {@link #getBackendProxyHandler()} instead.
	 */
	@Deprecated(since = "7.2")
	public BungeeHandler getBungeeHandler() {
		return (BungeeHandler) backendProxyHandler;
	}

	// Both startup and staged replacement must publish the compatibility subtype.
	@SuppressWarnings("deprecation")
	private BackendProxyHandler createBackendProxyHandler() {
		return new BungeeHandler(this, getOrCreateBackendProcessedVoteCache(),
				getOrCreateBackendOrderedVoteOverflowQueue());
	}

	private void loadBungeeHandler() {
		BackendProxyHandler candidate = null;
		try {
			candidate = createBackendProxyHandler();
			candidate.load();
			backendProxyHandler = candidate;
		} catch (RuntimeException failure) {
			if (candidate != null) {
				try {
					candidate.close();
				} catch (RuntimeException closeFailure) {
					failure.addSuppressed(closeFailure);
				}
			}
			backendProxyHandler = null;
			getLogger().warning("Backend proxy transport was not started; it will be retried on reload: "
					+ failure.getMessage());
		}

		if (getOptions().getServer().equalsIgnoreCase("PleaseSet")) {
			getLogger().warning("Bungeecoord is true and server name is not set, bungeecoord features may not work");
		}
	}

	@Getter
	private VoteStreakHandler voteStreakHandler;

    @Getter
    private final com.bencodez.votingplugin.specialrewards.datemilestones.DateVoteMilestones dateVoteMilestones =
            new com.bencodez.votingplugin.specialrewards.datemilestones.DateVoteMilestones(this);


	/**
	 * Registers a directly editable rewards path from SpecialRewards.yml.
	 *
	 * @param rewardPath full configuration path to the rewards section
	 */
	public void loadDirectlyDefined() {
		getRewardHandler().getDirectlyDefinedRewards().clear();

		VoteReminderRewardRegistrar.register(this);
		SpecialRewardsRewardRegistrar.register(this);
		VoteSiteRewardRegistrar.register(this);
		VotePartyRewardRegistrar.register(this);
		VoteMilestoneRewardRegistrar.register(this);
        dateVoteMilestones.reload();
		VoteStreakRewardRegistrar.register(this);
		TopVoterRewardRegistrar.register(this);
		VoteShopRewardRegistrar.register(this);
		BackendProxyRewardRegistrar.register(this);

		getRewardHandler().checkDirectlyDefined();
	}

	private void loadTimer() {
		plugin.getBukkitScheduler().runTaskLaterAsynchronously(plugin, new Runnable() {

			@Override
			public void run() {
				getTimer().scheduleWithFixedDelay(new Runnable() {

					@Override
					public void run() {
						if (plugin != null) {
							update();
						}
					}
				}, 1000 * 60 * 4,
						ParsedDuration.parse(configFile.getDelayBetweenUpdates(), TimeUnit.MINUTES).getMillis(),
						TimeUnit.MILLISECONDS);

				if (configFile.isExtraBackgroundUpdate()) {
					getTimer().scheduleWithFixedDelay(new Runnable() {

						@Override
						public void run() {
							if (plugin != null && configFile.isExtraBackgroundUpdate()) {
								basicBungeeUpdate();
							}
						}
					}, 1000, 1000 * 30, TimeUnit.MILLISECONDS);
				}
			}
		}, 2);

	}

	private void loadVersionFile() {
		versionInfo = new VotingPluginVersionInfo(this);
		versionInfo.load();
	}


	public void loadVoteSites() {
		configVoteSites.setup();
		voteSiteManager = new VoteSiteManager(this);
		voteSiteManager.loadVoteSites();

		plugin.debug("Loaded VoteSites");
	}

	private void loadVoteTimer() {
		voteTimer = new BoundedScheduledExecutor(1, 256);
	}

	@Deprecated
	public List<VoteSite> getVoteSites() {
		return voteSiteManager.getVoteSites();
	}

	/**
	 * Metrics.
	 */
	private void metrics() {
		new VotingPluginMetrics().load(plugin);
	}

    /** Publish accepted and transport ingress only after the complete vote pipeline is initialized. */
    void initializeDateVoteIngress(Runnable openProxy) {
        if (localVotifierIngressClosed) throw new IllegalStateException("Vote ingress is shutting down");
        if (localVotifierIngressReady) return;
        if (voteMilestonesManager == null || voteStreakHandler == null || voteParty == null || specialRewards == null
                || topVoterHandler == null || voteShopManager == null || placeholders == null) {
            throw new IllegalStateException("Accepted-vote handlers must initialize before transport ingress");
        }
        getDateVoteMilestones().reload();
        if (!acceptedVoteIngressRegistered) {
            getServer().getPluginManager().registerEvents(new PlayerVoteListener(this), this);
            acceptedVoteIngressRegistered = true;
        }
        // Construction itself schedules persisted replay. Open it only after its consumer.
        if (!timeQueueIngressRegistered && (!getBungeeSettings().isUseBungeecoord() || !getBungeeSettings().isGloblalDataEnabled())) {
            timeQueueHandler = new TimeQueueHandler(this);
            getServer().getPluginManager().registerEvents(timeQueueHandler, this);
            timeQueueIngressRegistered = true;
        }
        if (getBungeeSettings().isUseBungeecoord()) openProxy.run();
        localVotifierIngressReady = true;
        VotifierVoteOverflowQueue overflow = votifierVoteOverflowQueue;
        if (overflow != null) overflow.start();
    }

	@Override
	public void onPostLoad() {
		if (waitingForUserStorage && getMysql() == null) {
			throw new IllegalStateException("Cannot start vote listeners without SQL user storage");
		}
		waitingForUserStorage = false;
        loadVoteTimer();
        checkVotifier();
        registerEarlyVotifierIngress();
		serverData.refreshVotePartyDisplay();
		ensureCommunicationSecret();
		// auto conversion for Shop.yml
		if (plugin.getShopFile().isJustCreated()) {
			if (!plugin.getGui().isJustCreated() && !getServerData().isVoteShopConverted()) {
				plugin.getLogger().warning("Converting VoteShop configuration to Shop.yml from GUI.yml");
				plugin.getShopFile().convertFromGUIFile();
			}
			getServerData().setShopConverted(true);
		} else if (!getServerData().isVoteShopConverted()) {
			getServerData().setShopConverted(true);
		}

		// vote reminder migration
		VoteRemindersLegacyMigrator.migrateIfNeeded(this, new File(getDataFolder(), "Config.yml"),
				getConfigFile().getData());

		voteRemindersManager = new VoteRemindersManager(this, new UserDataVoteReminderCooldownStore(this));
		voteRemindersManager.reload();

		loadVersionFile();
		getOptions().setServer(bungeeSettings.getServer());

		// only purges if enabled in config
		getVotingPluginUserManager().purgeOldPlayersNoData();

		voteTester = new VoteTester(plugin);

		BoundedScheduledExecutor setupReminderWorker = new BoundedScheduledExecutor(1, 4);
		setupReminderWorker.setThreadFactory(runnable -> {
			Thread worker = new Thread(runnable, "VotingPlugin-SiteSetupReminder");
			worker.setDaemon(true);
			return worker;
		});
		autoCreateVoteSitesReminderWorker = setupReminderWorker;
		autoCreateVoteSitesSetupReminder = new AutoCreateVoteSitesReminderService(getDataFolder().toPath(),
				setupReminderWorker, getLogger(), autoCreateVoteSitesReminderSettings());
		autoCreateVoteSitesSetupReminder.start();
		getVotingPluginUserManager().startSharedPointTransferRecovery();

		// Proxy ingress opens below, after every accepted-vote handler is initialized.


		if (Bukkit.getPluginManager().getPlugin("PlaceholderAPI") != null) {
			if (getConfigFile().isLoadInteralExpansion()) {
				new VotingPluginExpansion(this).register();
				getLogger().info("Loading PlaceholderAPI expansion");
			}
		}
		
		voteMilestonesManager = new VoteMilestonesManager(this);
		
		registerCommands();
		registerEvents();
		refreshPlaceholderPlayerPresence();

		loadVoteBroadcast();

		loadVoteShopManager();

		loadDirectlyDefined();
		checkUpdate = new CheckUpdate(this);
		checkUpdate.startUp();
		specialRewards = new SpecialRewards(this);
		signs = new Signs(this);

		coolDownCheck.checkEnabled();
		coolDownCheck.load();

		plugin.getBukkitScheduler().runTask(plugin, new Runnable() {

			@Override
			public void run() {
				signs.loadSigns();
			}
		});

		topVoterState = new TopVoterState();
		initializeTopVoterDisplayFilter();
		topVoterHandler = new TopVoterHandler(this);

		new AdminGUI(this).loadHook();

		// vote party
		voteParty = new VoteParty(this);
		voteParty.register();

		topVoterHandler.register();

		

		plugin.getBukkitScheduler().runTaskAsynchronously(plugin, new Runnable() {

			@Override
			public void run() {
				metrics();
			}
		});

		// javascript api
		getJavascriptEngineRequests().add(new JavascriptPlaceholderRequest("User") {

			@Override
			public Object getObject(OfflinePlayer player) {
				return getVotingPluginUserManager().getVotingPluginUser(player);
			}
		});
		getJavascriptEngine().put("VotingPluginHooks", VotingPluginHooks.getInstance());
		getJavascriptEngine().put("VotingPlugin", this);

		loadTimer();

		// placeholderapi loading
		placeholders = new PlaceHolders(this);
		getServerData().updatePlaceholders();
		placeholders.load();

		if (Bukkit.getPluginManager().isPluginEnabled("MVdWPlaceholderAPI")) {
			mvdwPlaceholders = new MVdWPlaceholders(this);
			mvdwPlaceholders.loadMVdWPlaceholders();
		}

		if (Bukkit.getPluginManager().isPluginEnabled("DiscordSRV") && configFile.isDiscordSRVEnabled()) {
			discordHandler = new DiscordHandler(this);
			discordHandler.load();
			debug("DiscordSRV enabled, loading DiscordSRV handler");
		}

		// load vote logging if enabled
		loadVoteLoggingMySQL();

		webhookManager = new VotingPluginWebhookManager(this);
		webhookManager.load();

		if (getSpecialRewardsConfig().isNameMCLikeRewardEnabled()) {
			nameMCLikeCheckerTask = new NameMCLikeCheckerTask(this);

			long interval = Math.max(1, getSpecialRewardsConfig().getNameMCLikeRewardCheckIntervalMinutes()) * 60L
					* 20L;
			nameMCLikeCheckerTask.runTaskTimerAsynchronously(this, 20L, interval);
		}

		VotingPluginRewardRegistrar.register(this);
        initializeDateVoteIngress(this::loadBungeeHandler);

		plugin.getLogger().info("Enabled VotingPlugin " + plugin.getDescription().getVersion());
		if (plugin.getDescription().getVersion().contains("SNAPSHOT")) {
			plugin.getLogger().info(
					"Using dev build, this is not a stable build, use at your own risk. Build number: " + getBuildNumber());
		}

		boolean hasRewards = getRewardHandler().hasRewards(getConfigVoteSites().getData(),
				getConfigVoteSites().getEverySiteRewardPath());

		boolean issues = true;
		ArrayList<String> services = serverData.getServiceSites();
		for (VoteSite site : getVoteSites()) {
			if (!site.hasRewards() && !hasRewards) {
				issues = false;
				plugin.getLogger().warning("No rewards detected for the site: " + site.getKey()
						+ ". See https://github.com/BenCodez/VotingPlugin/wiki/Rewards");
			}

			boolean contains = false;
			for (String service : services) {
				if (service.equalsIgnoreCase(site.getServiceSite())) {
					contains = true;
				}
			}
			if (!contains && !getConfigFile().isDisableNoServiceSiteMessage()) {
				issues = false;
				plugin.getLogger().warning("No vote has been received from " + site.getServiceSite()
						+ ", may be an invalid service site. Please read: https://github.com/BenCodez/VotingPlugin/wiki/Votifier-Troubleshooting");
			}
		}

		if (!issues) {
			plugin.getBukkitScheduler().runTaskLaterAsynchronously(plugin, new Runnable() {

				@Override
				public void run() {
					plugin.getLogger().warning(
							"Detected an issue with voting sites, check the server startup log for more details: https://github.com/BenCodez/VotingPlugin/wiki/Votifier-Troubleshooting");
				}
			}, 5);

			plugin.getBukkitScheduler().runTaskLaterAsynchronously(plugin, new Runnable() {

				@Override
				public void run() {
					serviceSiteHandler = new ServiceSiteHandler(plugin);
				}
			}, 10);
		}

		startBackendHostedControl();
		startBackendControlConnector();

	}

	private void ensureCommunicationSecret() {
		try {
			boolean created = com.bencodez.votingplugin.proxy.security.SharedSecretKeyFile
					.ensure(getDataFolder().toPath().resolve("secretkey.key"));
			if (created) getLogger().info("Created secretkey.key for VotingPlugin communication security");
			if (bungeeSettings.isUseBungeecoord() && !bungeeSettings.isCommunicationEncryption()) getLogger().warning(
					"CommunicationEncryption is disabled. Copy the proxy secretkey.key to every VotingPlugin node, enable CommunicationEncryption everywhere, and restart (recommended).");
		} catch (java.io.IOException failure) {
			boolean required = bungeeSettings.isCommunicationEncryption()
					|| com.bencodez.votingplugin.proxy.security.SharedTransportEnvelopeAuthenticator.Mode
							.parse(bungeeSettings.getSharedTransportAuthentication())
							== com.bencodez.votingplugin.proxy.security.SharedTransportEnvelopeAuthenticator.Mode.REQUIRED;
			if (required) throw new IllegalStateException(
					"Unable to prepare required VotingPlugin communication secretkey.key", failure);
			getLogger().warning("Unable to create optional secretkey.key; continuing with legacy plaintext/unsigned communication. Fix data-folder permissions before enabling communication security.");
		}
	}

	private void startBackendHostedControl() {
		HostedControlManager.HostConfiguration configuration = readBackendHostedControlConfiguration();
		try {
			HostedControlManager.HostConfiguration recovered = BackendControlConnector
					.recoveredHostedConfiguration(getDataFolder().toPath());
			if (recovered != null) {
				configuration = recovered;
				getLogger().info("[Control Host] Keeping the previous hosted settings until pending results are acknowledged");
			}
		} catch (IOException e) {
			getLogger().warning("[Control Host] Pending hosted settings could not be recovered: " + e.getMessage());
		}
		backendHostedControlConfiguration = configuration;
		backendHostedControlActiveConfiguration = configuration;
		if (!configuration.enabled()) return;
		try {
			backendHostedControlManager = createBackendHostedControlManager(configuration);
			backendHostedControlActiveManager = backendHostedControlManager;
			if (backendHostedControlActiveManager != null) backendHostedControlManagers.add(backendHostedControlActiveManager);
			if (backendHostedControlActiveManager != null) backendHostedControlActiveManager.start();
		} catch (IOException | IllegalArgumentException e) {
			backendHostedControlManager = null;
			backendHostedControlActiveManager = null;
			getLogger().warning("[Control Host] Bukkit hosting configuration is invalid; VotingPlugin remains active: "
					+ e.getMessage());
		}
	}

	private HostedControlManager createBackendHostedControlManager(
			HostedControlManager.HostConfiguration configuration) throws IOException {
		PendingAutoEnrollment enrollment = null;
		try {
			enrollment = BackendControlAutoEnrollment.prepareLocal(this, configuration);
		} catch (IOException | IllegalArgumentException enrollmentFailure) {
			getLogger().warning(
					"[Control] Automatic local credential enrollment was skipped because its connector settings are invalid");
		}
		return HostedControlManager.create(getDataFolder().toPath(), configuration, enrollment,
				message -> getLogger().info("[Control Host] " + message));
	}

	private HostedControlManager.HostConfiguration readBackendHostedControlConfiguration() {
		ConfigurationSection hosted = getConfigFile().getData().getConfigurationSection("Control.Hosted");
		if (hosted == null) {
			return new HostedControlManager.HostConfiguration(false, true, true, "", "",
					"control/votingplugin-control.jar", "control/data", "127.0.0.1", 8080, 30, 60);
		}
		return new HostedControlManager.HostConfiguration(hosted.getBoolean("Enabled", false),
				hosted.getBoolean("AutoDownload", true), hosted.getBoolean("AutoUpdate", true),
				hosted.getString("DownloadUrl", ""), hosted.getString("Sha256", ""),
				hosted.getString("JarFile", "control/votingplugin-control.jar"),
				hosted.getString("DataDirectory", "control/data"), hosted.getString("Host", "127.0.0.1"),
				hosted.getInt("Port", 8080), hosted.getInt("StartupTimeoutSeconds", 30),
				hosted.getInt("DownloadTimeoutSeconds", 60));
	}

	/** Immutable active hosted settings captured in the durable Control result journal. */
	public HostedControlManager.HostConfiguration getActiveBackendHostedControlConfigurationSnapshot() {
		HostedControlManager.HostConfiguration active = backendHostedControlActiveConfiguration;
		return active == null ? readBackendHostedControlConfiguration() : active;
	}

	private synchronized void restartBackendHostedControlIfChanged() {
		HostedControlManager.HostConfiguration replacementConfiguration = readBackendHostedControlConfiguration();
		if (replacementConfiguration.equals(backendHostedControlConfiguration)) return;
		if (backendHostedControlStopping || backendHostedControlLifecycleFailed) {
			getLogger().warning("[Control Host] Bukkit hosting settings require a server restart after lifecycle shutdown");
			return;
		}
		HostedControlManager replacement;
		try {
			replacement = createBackendHostedControlManager(replacementConfiguration);
		} catch (IOException | IllegalArgumentException e) {
			getLogger().warning("[Control Host] Applied Bukkit hosting settings are invalid; the current host is unchanged: "
					+ e.getMessage());
			return;
		}
		if (replacement != null) backendHostedControlManagers.add(replacement);
		backendHostedControlConfiguration = replacementConfiguration;
		backendHostedControlManager = replacement;
		try {
			backendHostedControlLifecycle.execute(
					() -> replaceBackendHostedControl(replacement, replacementConfiguration));
		} catch (RejectedExecutionException e) {
			backendHostedControlConfiguration = backendHostedControlActiveConfiguration;
			backendHostedControlManager = backendHostedControlActiveManager;
			closeBackendHostedControlManager(replacement, false);
			getLogger().warning("[Control Host] Bukkit hosting settings require a server restart after lifecycle shutdown");
		}
	}

	private void replaceBackendHostedControl(HostedControlManager replacement,
			HostedControlManager.HostConfiguration replacementConfiguration) {
		if (replacement != null) {
			try {
				replacement.prepareForReplacement();
			} catch (Exception e) {
				synchronized (this) {
					if (backendHostedControlManager == replacement
							&& replacementConfiguration.equals(backendHostedControlConfiguration)) {
						backendHostedControlManager = backendHostedControlActiveManager;
						backendHostedControlConfiguration = backendHostedControlActiveConfiguration;
						getLogger().warning("[Control Host] Replacement provisioning failed; the current host is unchanged: "
								+ e.getMessage());
					}
				}
				closeBackendHostedControlManager(replacement, false);
				return;
			}
		}
		HostedControlManager previous;
		HostedControlManager.HostConfiguration previousConfiguration;
		synchronized (this) {
			if (backendHostedControlStopping || backendHostedControlLifecycleFailed
					|| backendHostedControlManager != replacement
					|| !replacementConfiguration.equals(backendHostedControlConfiguration)) {
				closeBackendHostedControlManager(replacement, false);
				return;
			}
			previous = backendHostedControlActiveManager;
			previousConfiguration = backendHostedControlActiveConfiguration;
		}
		try {
			closeBackendHostedControlManager(previous, true);
		} catch (RuntimeException e) {
			backendHostedControlLifecycleFailed = true;
			closeBackendHostedControlManager(replacement, false);
			synchronized (this) {
				if (backendHostedControlManager == replacement) {
					backendHostedControlManager = previous;
					backendHostedControlConfiguration = backendHostedControlActiveConfiguration;
				}
			}
			if (!backendHostedControlStopping) {
				getLogger().warning("[Control Host] The previous Bukkit-hosted process did not stop; replacement is blocked");
				debug(e);
			}
			return;
		}
		if (backendHostedControlStopping) {
			closeBackendHostedControlManager(replacement, false);
			return;
		}
		boolean started;
		try {
			started = replacement == null || replacement.startAndWaitForInitialResult();
		} catch (InterruptedException e) {
			Thread.currentThread().interrupt();
			closeBackendHostedControlManager(replacement, false);
			return;
		}
		if (!started) {
			try {
				closeBackendHostedControlManager(replacement, true);
			} catch (RuntimeException e) {
				backendHostedControlLifecycleFailed = true;
				getLogger().warning("[Control Host] Failed replacement could not be stopped; restoration is blocked");
				debug(e);
				return;
			}
			if (!backendHostedControlStopping) {
				restoreBackendHostedControl(previousConfiguration, replacement, replacementConfiguration);
			}
			return;
		}
		try {
			synchronized (this) {
				if (backendHostedControlStopping || backendHostedControlLifecycleFailed) {
					closeBackendHostedControlManager(replacement, false);
					return;
				}
				Runnable publication = () -> {
					backendHostedControlActiveManager = replacement;
					backendHostedControlActiveConfiguration = replacementConfiguration;
					restartBackendControlConnector();
				};
				BackendControlConnector connector = backendControlConnector;
				if (connector == null) publication.run();
				else connector.publishHostedConfiguration(replacementConfiguration, publication);
			}
		} catch (IOException e) {
			try {
				closeBackendHostedControlManager(replacement, true);
			} catch (RuntimeException closeFailure) {
				e.addSuppressed(closeFailure);
			}
			if (!backendHostedControlStopping) {
				getLogger().warning("[Control Host] Replacement publication failed; restoring the previous host");
				debug(e);
				restoreBackendHostedControl(previousConfiguration, replacement, replacementConfiguration);
			}
		}
	}

	private void restoreBackendHostedControl(HostedControlManager.HostConfiguration previousConfiguration,
			HostedControlManager failedReplacement,
			HostedControlManager.HostConfiguration failedConfiguration) {
		if (previousConfiguration == null) {
			backendHostedControlLifecycleFailed = true;
			getLogger().warning("[Control Host] Replacement failed and no previous hosted settings were available");
			return;
		}
		HostedControlManager restored = null;
		try {
			restored = createBackendHostedControlManager(previousConfiguration);
			if (restored != null) backendHostedControlManagers.add(restored);
			if (restored != null && !restored.startAndWaitForInitialResult()) {
				closeBackendHostedControlManager(restored, true);
				throw new IllegalStateException("the previous hosted settings did not become healthy");
			}
		} catch (Exception e) {
			if (e instanceof InterruptedException) Thread.currentThread().interrupt();
			if (restored != null) {
				try {
					closeBackendHostedControlManager(restored, false);
				} catch (RuntimeException closeFailure) {
					e.addSuppressed(closeFailure);
				}
			}
			if (backendHostedControlStopping) return;
			backendHostedControlLifecycleFailed = true;
			getLogger().warning("[Control Host] Replacement failed and the previous host could not be restored: "
					+ e.getMessage());
			return;
		}
		synchronized (this) {
			if (backendHostedControlStopping) {
				closeBackendHostedControlManager(restored, false);
				return;
			}
			backendHostedControlActiveManager = restored;
			backendHostedControlActiveConfiguration = previousConfiguration;
			if (backendHostedControlManager == failedReplacement
					&& failedConfiguration.equals(backendHostedControlConfiguration)) {
				backendHostedControlManager = restored;
				backendHostedControlConfiguration = previousConfiguration;
			}
		}
		getLogger().warning("[Control Host] Replacement did not become healthy; the previous host was restored");
	}

	private void closeBackendHostedControlManager(HostedControlManager manager, boolean waitForProcess) {
		if (manager == null) return;
		if (waitForProcess) manager.closeAndWait();
		else manager.close();
		backendHostedControlManagers.remove(manager);
	}

	private void stopBackendHostedControlLifecycle() {
		backendHostedControlStopping = true;
		backendHostedControlLifecycle.shutdownNow();
		Set<HostedControlManager> managers = new java.util.HashSet<>(backendHostedControlManagers);
		if (backendHostedControlActiveManager != null) managers.add(backendHostedControlActiveManager);
		if (backendHostedControlManager != null) managers.add(backendHostedControlManager);
		for (HostedControlManager manager : managers) {
			try {
				closeBackendHostedControlManager(manager, true);
			} catch (RuntimeException e) {
				getLogger().warning("[Control Host] A hosted process did not stop cleanly during unload");
				debug(e);
			}
		}
		backendHostedControlManager = null;
		backendHostedControlActiveManager = null;
		try {
			if (!backendHostedControlLifecycle.awaitTermination(10, TimeUnit.SECONDS)) {
				getLogger().warning("[Control Host] The hosted lifecycle worker did not stop during unload");
			}
		} catch (InterruptedException e) {
			Thread.currentThread().interrupt();
		}
	}

	private void startBackendControlConnector() {
		try {
			refreshBackendControlAutoEnrollment();
			if (backendControlAutoEnrollment != null && backendControlAutoEnrollment.isAwaitingCredential()) return;
			backendControlConnector = BackendControlConnector.create(this);
			if (backendControlConnector != null) backendControlConnector.start();
		} catch (Exception e) {
			backendControlConnector = null;
			getLogger().warning("[Control] Bukkit configuration connector was not started: " + e.getMessage());
		}
	}

	private synchronized void refreshBackendControlAutoEnrollment() throws IOException {
		BackendControlAutoEnrollment previous = backendControlAutoEnrollment;
		backendControlAutoEnrollment = null;
		if (previous != null) previous.close();
		BackendControlAutoEnrollment replacement = BackendControlAutoEnrollment.create(this,
				getActiveBackendHostedControlConfigurationSnapshot());
		backendControlAutoEnrollment = replacement;
		if (replacement != null) replacement.start();
	}

	private synchronized void clearBackendControlAutoEnrollment() {
		BackendControlAutoEnrollment previous = backendControlAutoEnrollment;
		backendControlAutoEnrollment = null;
		if (previous != null) previous.close();
	}

	/** True while a newly configured local host must be published before its connector is created. */
	private boolean backendControlAwaitsHostedPublication() {
		HostedControlManager.HostConfiguration configured = readBackendHostedControlConfiguration();
		if (configured.equals(backendHostedControlActiveConfiguration)) return false;
		ConfigurationSection control = getConfigFile().getData().getConfigurationSection("Control.Backend");
		return control != null && control.getBoolean("Enabled", false)
				&& HostedControlManager.isDirectLocalEndpoint(control.getString("Endpoint", ""), configured);
	}

	/** Refreshes the optional Control services after their Config.yml settings were applied. */
	public synchronized void restartBackendControlConnector() {
		backendControlConnectorReconcileRequested = true;
		if (backendControlConnectorStopping || backendControlConnectorReconcileQueued) return;
		backendControlConnectorReconcileQueued = true;
		try {
			backendControlConnectorLifecycle.execute(this::reconcileBackendControlConnector);
		} catch (RejectedExecutionException e) {
			backendControlConnectorReconcileQueued = false;
			getLogger().warning("[Control] Bukkit connector settings require a server restart after lifecycle shutdown");
		}
	}

	/** Starts the connector for an admitted enrollment without replacing its route challenge. */
	public void startBackendControlConnectorForEnrollment(BackendControlAutoEnrollment enrollment) {
		try {
			backendControlConnectorLifecycle.execute(() -> {
				BackendControlConnector replacement;
				synchronized (this) {
					if (backendControlConnectorStopping || backendControlAutoEnrollment != enrollment
							|| backendControlConnector != null && !backendControlConnector.isClosed()) return;
				}
				try {
					replacement = BackendControlConnector.create(this);
				} catch (Exception e) {
					getLogger().warning("[Control] Bukkit connector could not start after automatic enrollment: "
							+ e.getMessage());
					return;
				}
				if (replacement == null) return;
				synchronized (this) {
					if (backendControlConnectorStopping || backendControlAutoEnrollment != enrollment
							|| backendControlConnector != null && !backendControlConnector.isClosed()) {
						replacement.close();
						return;
					}
					backendControlConnector = replacement;
					replacement.start();
				}
			});
		} catch (RejectedExecutionException e) {
			getLogger().warning("[Control] Bukkit connector could not start after lifecycle shutdown");
		}
	}

	private void reconcileBackendControlConnector() {
		while (true) {
			BackendControlConnector previous;
			synchronized (this) {
				if (backendControlConnectorStopping) {
					backendControlConnectorReconcileQueued = false;
					return;
				}
				previous = backendControlConnector;
				if (previous != null && !previous.isClosed() && previous.hasPendingResults()) {
					backendControlConnectorReconcileQueued = false;
					getLogger().warning("[Control] Deferring connector and hosted settings until pending results drain");
					return;
				}
				backendControlConnectorReconcileRequested = false;
			}
			try {
				if (previous != null) previous.close();
			} catch (RuntimeException e) {
				synchronized (this) {
					backendControlConnectorReconcileRequested = true;
				}
				getLogger().warning("[Control] Previous Bukkit connector is still draining; reconciliation will retry");
				debug(e);
				if (backendControlConnectorStopping) {
					synchronized (this) { backendControlConnectorReconcileQueued = false; }
					return;
				}
				try {
					backendControlConnectorLifecycle.schedule(this::reconcileBackendControlConnector, 5, TimeUnit.SECONDS);
				} catch (RejectedExecutionException rejected) {
					synchronized (this) { backendControlConnectorReconcileQueued = false; }
				}
				return;
			}
			BackendControlConnector replacement;
			boolean creationFailed = false;
			try {
				if (backendControlAwaitsHostedPublication()) {
					clearBackendControlAutoEnrollment();
					replacement = null;
				} else {
					refreshBackendControlAutoEnrollment();
					BackendControlAutoEnrollment enrollment = backendControlAutoEnrollment;
					replacement = enrollment != null && enrollment.isAwaitingCredential()
							? null : BackendControlConnector.create(this);
				}
			} catch (Exception e) {
				replacement = null;
				creationFailed = true;
				getLogger().warning("[Control] Bukkit configuration connector was not restarted: " + e.getMessage());
			}
			synchronized (this) {
				if (backendControlConnectorStopping) {
					if (replacement != null) replacement.close();
					backendControlConnectorReconcileQueued = false;
					return;
				}
				if (backendControlConnector == previous) backendControlConnector = replacement;
				if (replacement != null) replacement.start();
				if (creationFailed) {
					backendControlConnectorReconcileQueued = false;
					getLogger().warning("[Control] Hosted settings remain unchanged until the connector can restart");
					return;
				}
			}
			boolean pending = replacement != null && replacement.hasPendingResults();
			if (pending) {
				synchronized (this) { backendControlConnectorReconcileRequested = true; }
			} else {
				restartBackendHostedControlIfChanged();
			}
			synchronized (this) {
				if (!backendControlConnectorReconcileRequested) {
					backendControlConnectorReconcileQueued = false;
					return;
				}
			}
		}
	}

	/** True while a reload is waiting for the durable result queue to drain. */
	public synchronized boolean hasDeferredBackendControlReconciliation() {
		return backendControlConnectorReconcileRequested;
	}

	private void stopBackendControlConnectorLifecycle() {
		backendControlConnectorStopping = true;
		backendControlConnectorLifecycle.shutdownNow();
		BackendControlAutoEnrollment enrollment = backendControlAutoEnrollment;
		backendControlAutoEnrollment = null;
		if (enrollment != null) enrollment.close();
		BackendControlConnector connector = backendControlConnector;
		backendControlConnector = null;
		if (connector != null) {
			try {
				connector.close();
			} catch (RuntimeException e) {
				getLogger().warning("[Control] Bukkit connector did not stop cleanly; normal plugin cleanup will continue");
				debug(e);
			}
		}
		try {
			if (!backendControlConnectorLifecycle.awaitTermination(10, TimeUnit.SECONDS)) {
				getLogger().warning("[Control] Bukkit connector lifecycle worker did not stop during unload");
			}
		} catch (InterruptedException e) {
			Thread.currentThread().interrupt();
		}
	}

	/** Redacted lifecycle status for the optional Control process hosted by Bukkit. */
	public String getBackendHostedControlStatus() {
		if (backendHostedControlLifecycleFailed) return "FAILED";
		HostedControlManager manager = backendHostedControlActiveManager;
		return manager == null ? "DISABLED" : manager.status().name();
	}

	/** Recreates proxy transports after Control applies BungeeSettings.yml. */
	public void restartBackendProxyHandler() {
		restartBackendProxyHandler(System.nanoTime() + TimeUnit.SECONDS.toNanos(25));
	}

	/** Recreates proxy transports while preserving the caller's end-to-end validation deadline. */
	public void restartBackendProxyHandler(long validationDeadlineNanos) {
		BackendProxyRestart restart = prepareBackendProxyHandlerRestart();
		try {
			validateBackendProxyHandlerRestart(restart, validationDeadlineNanos);
			completeBackendProxyHandlerRestart(restart);
		} catch (RuntimeException failure) {
			abortBackendProxyHandlerRestart(restart);
			throw failure;
		}
	}

	/** Constructed on the Bukkit thread, prepared and validated off-thread, then atomically published on Bukkit. */
	public static final class BackendProxyRestart {
		private final BackendProxyHandler previous;
		private final BackendProxyHandler replacement;
		private BungeeMethod replacementMethod;
		private final boolean disabled;
		private final boolean previousRequiresPreparation;
		private volatile boolean previousPrepared;
		private boolean orderedVoteHandoffPrepared;
		private boolean presenceStoppedForDisablePreparation;
		// Redis listener retirement can wait for callbacks and listener shutdown. It is
		// completed by the Control worker during validation, before the final Bukkit
		// publication callback, and must be restored if that publication is abandoned.
		private volatile boolean redisHandoffCompleted;
		private boolean redisHandoffInProgress;
		private boolean finished;
		private boolean abandonmentRequested;
		// Same-method socket and MQTT replacements must not start a second runtime
		// endpoint before worker-side preparation retires the predecessor.
		private boolean replacementLoadDeferred;
		private volatile boolean published;

		private BackendProxyRestart(BackendProxyHandler previous, BackendProxyHandler replacement, boolean disabled,
				boolean previousRequiresPreparation) {
			this.previous = previous;
			this.replacement = replacement;
			this.disabled = disabled;
			this.previousRequiresPreparation = previousRequiresPreparation;
		}

		/** Only exclusive same-method transports may be restored by the Control worker. */
		public boolean requiresWorkerRollback() {
			return previousPrepared && previous != null && replacement != null
					&& ((previous.getMethod() == BungeeMethod.SOCKETS && effectiveReplacementMethod() == BungeeMethod.SOCKETS)
							|| (previous.getMethod() == BungeeMethod.MQTT
									&& effectiveReplacementMethod() == BungeeMethod.MQTT));
		}

		private BungeeMethod effectiveReplacementMethod() {
			BungeeMethod loadedMethod = replacement.getMethod();
			return loadedMethod != null ? loadedMethod : replacementMethod;
		}
	}

	public static final class BackendProxyRestartPreparationException extends RuntimeException {
		private static final long serialVersionUID = 1L;
		private final BackendProxyRestart restart;

		private BackendProxyRestartPreparationException(BackendProxyRestart restart, RuntimeException cause) {
			super(cause);
			this.restart = restart;
		}

		public BackendProxyRestart restart() { return restart; }
	}

	public synchronized BackendProxyRestart prepareBackendProxyHandlerRestart() {
		BackendProxyHandler previous = backendProxyHandler;
		if (!bungeeSettings.isUseBungeecoord()) {
			boolean previousRequiresPreparation = previous != null
					&& (previous.requiresPreparationForReplacement() || previous.requiresRedisRetirement());
			return new BackendProxyRestart(previous, null, true, previousRequiresPreparation);
		}
		BungeeMethod replacementMethod = BungeeMethod.getByName(bungeeSettings.getBungeeMethod());
		boolean sameSocketReplacement = previous != null && previous.getMethod() == BungeeMethod.SOCKETS
				&& replacementMethod == BungeeMethod.SOCKETS;
		boolean sameMqttReplacement = previous != null && previous.getMethod() == BungeeMethod.MQTT
				&& replacementMethod == BungeeMethod.MQTT;
		boolean deferredReplacementLoad = sameSocketReplacement || sameMqttReplacement;
		// Every transition away from an active HTTP transport must first drain its
		// durable outgoing queue. Restricting preparation to HTTP-to-HTTP swaps can
		// strand accepted deliveries when another transport is published.
		boolean previousRequiresPreparation = previous != null
				&& (deferredReplacementLoad || previous.requiresPreparationForReplacement()
						|| previous.requiresRedisRetirement());
		BackendProxyHandler replacement = createBackendProxyHandler();
		if (!deferredReplacementLoad) {
			try {
				replacement.loadForReplacement();
			} catch (RuntimeException failure) {
				replacement.close();
				throw failure;
			}
		}
		BackendProxyRestart restart = new BackendProxyRestart(previous, replacement, false, previousRequiresPreparation);
		restart.replacementMethod = replacementMethod;
		restart.replacementLoadDeferred = deferredReplacementLoad;
		return restart;
	}

	public void validateBackendProxyHandlerRestart(BackendProxyRestart restart, long validationDeadlineNanos) {
		if (restart == null) throw new IllegalArgumentException("Backend proxy restart is required");
		// Disabling always stops a live predecessor's presence transport. That stop
		// can perform network/backend work for MQTT, MySQL, and socket transports
		// even when they have no HTTP/plugin-message handoff to prepare. Keep it on
		// the Control worker rather than falling through to Bukkit publication.
		if (restart.disabled && restart.previous != null && !restart.presenceStoppedForDisablePreparation) {
			restart.presenceStoppedForDisablePreparation = true;
			restart.previous.preparePresenceForDisable(validationDeadlineNanos);
		}
		if (!restart.disabled && restart.previous != null && restart.replacement != null
				&& !restart.orderedVoteHandoffPrepared) {
			restart.orderedVoteHandoffPrepared = true;
			restart.previous.pauseOrderedVoteDispatchForReplacement(validationDeadlineNanos);
		}
		if (restart.previousRequiresPreparation && !restart.previousPrepared) {
			// Preparation can close a retrying enrollment transport before a bounded
			// worker join fails. Mark the restart first so abort/await still owns the
			// restoration path after a partially completed preparation.
			restart.previousPrepared = true;
			BungeeMethod replacementMethod = restart.replacement == null ? null : restart.effectiveReplacementMethod();
			if (restart.replacement != null) restart.replacement.beginPreparedHttpHandoff();
			if (!restart.previous.prepareForReplacement(replacementMethod, validationDeadlineNanos))
				throw new IllegalStateException("Previous proxy transport could not be prepared for replacement");
			if (replacementMethod == BungeeMethod.HTTP)
				restart.previous.reservePreparedHttpHandoff(restart.replacement);
		}
		if (restart.replacement != null && restart.replacementLoadDeferred) {
			restart.replacement.loadForReplacement();
			restart.replacementLoadDeferred = false;
		}
		if (restart.replacement != null) restart.replacement.validateTransport(validationDeadlineNanos);
		// Same-Redis handoff fences callbacks and joins the retiring listener. Those
		// waits are bounded, but they must never run on the Bukkit publication task.
		// The staged replacement still keeps all inbound callbacks behind its
		// publication gate, so doing this on the Control worker cannot expose it early.
		if (restart.previous != null && restart.replacement != null
				&& restart.previous.requiresRedisHandoff(restart.replacement)) {
			synchronized (restart) {
				if (restart.redisHandoffCompleted) return;
				if (restart.redisHandoffInProgress)
					throw new IllegalStateException("Redis handoff validation is already in progress");
				restart.redisHandoffInProgress = true;
			}
			boolean abandonAfterHandoff;
			try {
				restart.previous.completeRedisHandoff(restart.replacement);
			} catch (RuntimeException handoffFailure) {
				synchronized (restart) {
					restart.redisHandoffInProgress = false;
					restart.notifyAll();
				}
				throw handoffFailure;
			}
			synchronized (restart) {
				restart.redisHandoffInProgress = false;
				restart.redisHandoffCompleted = true;
				abandonAfterHandoff = restart.abandonmentRequested;
				restart.notifyAll();
			}
			if (abandonAfterHandoff) abortBackendProxyHandlerRestart(restart);
		}
	}

	public void completeBackendProxyHandlerRestart(BackendProxyRestart restart) {
		synchronized (this) {
			if (restart == null || restart.finished) throw new IllegalStateException("Backend proxy restart is no longer active");
			boolean requiresRedisHandoff = restart.previous != null && restart.replacement != null
					&& restart.previous.requiresRedisHandoff(restart.replacement);
			boolean abandonmentRequested;
			synchronized (restart) {
				if (requiresRedisHandoff && (!restart.redisHandoffCompleted || restart.redisHandoffInProgress)) {
					throw new IllegalStateException("Redis handoff must complete during validation before publication");
				}
				abandonmentRequested = restart.abandonmentRequested;
			}
			if (abandonmentRequested) {
				abortBackendProxyHandlerRestart(restart);
				return;
			}
			if (backendProxyHandler != restart.previous) throw new IllegalStateException("Backend proxy handler changed during restart");
			if (restart.disabled) {
				if (restart.previous != null && !restart.presenceStoppedForDisablePreparation)
					throw new IllegalStateException("Backend proxy disable must be prepared before Bukkit publication");
				if (restart.previous != null && !restart.previous.commitPreparedDisable())
					throw new IllegalStateException("Backend proxy transport accepted a delivery while disabling");
				backendProxyHandler = null;
				BackendControlAutoEnrollment enrollment = backendControlAutoEnrollment;
				backendControlAutoEnrollment = null;
				restart.finished = true;
				restart.published = true;
				closePublishedPreviousBackendProxyHandler(restart.previous, "after disabling");
				if (enrollment != null) {
					try {
						enrollment.close();
					} catch (RuntimeException cleanupFailure) {
						getLogger().warning("Backend Control enrollment did not stop cleanly after disabling");
						debug(cleanupFailure);
					}
				}
				return;
			}
			publishBackendProxyHandler(restart.previous, restart.replacement);
			// Keep the prepared queue owned by the previous handler until every fallible
			// publication step succeeds. Admission performs no network I/O.
			try {
				if (restart.previous != null) restart.previous.completeHttpHandoff(restart.replacement);
				if (restart.previous != null && restart.orderedVoteHandoffPrepared) {
					restart.previous.completeVotePartyHandoff(restart.replacement);
					restart.previous.completeOrderedVoteHandoff(restart.replacement);
				}
				if (restart.previous != null) restart.previous.completeGlobalDataHandoff(restart.replacement);
			} catch (RuntimeException handoffFailure) {
				backendProxyHandler = restart.previous;
				restart.replacement.abortStagedInboundTo(restart.previous);
				if (restart.requiresWorkerRollback()) {
					// The Control worker owns exclusive socket/MQTT teardown and
					// predecessor reconnection. Publication has only restored the
					// Bukkit-visible handler and fenced staged inbound callbacks.
					throw handoffFailure;
				}
				// A validated Redis promotion may already own accepted, deduplicated
				// replay envelopes even though inbound publication has not opened. Move
				// those envelopes back before closing the staged replacement, whose
				// normal close path deliberately clears its replay queue.
				if (restart.redisHandoffCompleted && restart.previous != null) {
					try {
						restart.previous.restoreAfterFailedReplacement(restart.replacement);
						restart.previous.refreshPresenceAfterFailedReplacement();
					} catch (RuntimeException restorationFailure) {
						handoffFailure.addSuppressed(restorationFailure);
						// Retain the staged replacement and its replay queue for the caller's
						// subsequent rollback retry rather than clearing accepted envelopes.
						throw handoffFailure;
					}
				}
				if (requiresAsyncStagedReplacementClose(restart))
					closeStagedRedisReplacementAsync(restart.replacement);
				else try {
					restart.replacement.close();
				} catch (RuntimeException closeFailure) {
					handoffFailure.addSuppressed(closeFailure);
				}
				if (!restart.redisHandoffCompleted) {
					try {
						restart.previous.restoreAfterFailedReplacement();
						restart.previous.refreshPresenceAfterFailedReplacement();
					} catch (RuntimeException restorationFailure) {
						handoffFailure.addSuppressed(restorationFailure);
					}
				}
				if (restart.previous != null && restart.orderedVoteHandoffPrepared) {
					restart.previous.resumeOrderedVoteDispatchAfterFailedReplacement();
				}
				restart.finished = true;
				throw handoffFailure;
			}
			restart.replacement.activateInboundMessages();
			restart.replacement.replayRedisAfterHandoffPublication();
			restart.finished = true;
			restart.published = true;
			closePublishedPreviousBackendProxyHandler(restart.previous, "after publication");
		}
		try {
			refreshBackendControlAutoEnrollment();
		} catch (IOException e) {
			getLogger().warning("[Control] Automatic backend enrollment was not refreshed: " + e.getMessage());
		}
	}

	/** Retires network-backed predecessors without blocking the Bukkit publication callback. */
	void closePublishedPreviousBackendProxyHandler(BackendProxyHandler previous, String phase) {
		if (previous == null) return;
		Thread cleanup = new Thread(() -> closePublishedPreviousBackendProxyHandlerNow(previous, phase),
				"VotingPlugin-Retired-Backend");
		cleanup.setDaemon(true);
		cleanup.start();
	}

	private void closePublishedPreviousBackendProxyHandlerNow(BackendProxyHandler previous, String phase) {
		try {
			previous.close();
		} catch (RuntimeException cleanupFailure) {
			// Publication is committed. Cleanup failure must not roll back the only live handler.
			getLogger().warning("Previous backend proxy handler did not stop cleanly " + phase);
			debug(cleanupFailure);
		}
	}

	/** Publishes the handler before opening any transport callback or presence gate. */
	void publishBackendProxyHandler(BackendProxyHandler previous, BackendProxyHandler replacement) {
		backendProxyHandler = replacement;
		try {
			replacement.activatePresenceReporting();
		} catch (RuntimeException activationFailure) {
			backendProxyHandler = previous;
			replacement.abortStagedInboundTo(previous);
			throw activationFailure;
		}
	}

	/** Returns false once publication committed and can no longer be rolled back as a failed apply. */
	public synchronized boolean requestBackendProxyHandlerRestartAbandonment(BackendProxyRestart restart) {
		if (restart == null) return true;
		synchronized (restart) {
			if (restart.published) return false;
			restart.abandonmentRequested = true;
			restart.notifyAll();
		}
		return true;
	}

	public synchronized void abortBackendProxyHandlerRestart(BackendProxyRestart restart) {
		if (restart == null || restart.finished) return;
		synchronized (restart) {
			// Validation owns the retiring Redis listener until its handoff either
			// succeeds or fails. Deferring rollback closes the race where abort could
			// observe a false completion flag and leave that listener fenced.
			if (restart.redisHandoffInProgress) {
				restart.abandonmentRequested = true;
				return;
			}
		}
		RuntimeException cleanupFailure = null;
		if (restart.redisHandoffCompleted && restart.previous != null && restart.replacement != null) {
			// Preserve the promoted replacement's pre-publication replay queue before
			// its close fences and clears it, then retire that staged listener.
			try {
				restart.previous.restoreAfterFailedReplacement(restart.replacement);
			} catch (RuntimeException failure) {
				cleanupFailure = failure;
			}
		}
		if (restart.replacement != null) {
			try {
				restart.replacement.abortStagedInboundTo(restart.previous);
				if (requiresAsyncStagedReplacementClose(restart)) closeStagedRedisReplacementAsync(restart.replacement);
				else restart.replacement.close();
			} catch (RuntimeException failure) {
				if (cleanupFailure == null) cleanupFailure = failure;
				else cleanupFailure.addSuppressed(failure);
			}
		}
		if (backendProxyHandler == restart.previous && restart.previous != null
				&& (restart.previousPrepared || restart.redisHandoffCompleted
						|| restart.previous.getMethod() == BungeeMethod.PLUGINMESSAGING)) {
			if (!restart.redisHandoffCompleted) try {
				restart.previous.restoreAfterFailedReplacement();
			} catch (RuntimeException failure) {
				if (cleanupFailure == null) cleanupFailure = failure;
				else cleanupFailure.addSuppressed(failure);
			}
		}
		if (backendProxyHandler == restart.previous && restart.previous != null
				&& restart.presenceStoppedForDisablePreparation) {
			try {
				restart.previous.restorePresenceAfterFailedDisablePreparation();
			} catch (RuntimeException failure) {
				if (cleanupFailure == null) cleanupFailure = failure;
				else cleanupFailure.addSuppressed(failure);
			}
		}
		if (restart.previous != null && restart.orderedVoteHandoffPrepared && backendProxyHandler == restart.previous) {
			try {
				restart.previous.resumeOrderedVoteDispatchAfterFailedReplacement();
			} catch (RuntimeException failure) {
				if (cleanupFailure == null) cleanupFailure = failure;
				else cleanupFailure.addSuppressed(failure);
			}
		}
		restart.finished = true;
		if (cleanupFailure != null) throw cleanupFailure;
	}

	private boolean requiresAsyncStagedReplacementClose(BackendProxyRestart restart) {
		return restart.redisHandoffCompleted || restart.replacement.getMethod() == BungeeMethod.REDIS;
	}

	/** A staged Redis listener can spend its bounded join timeout in close(); abort runs on Bukkit. */
	private void closeStagedRedisReplacementAsync(BackendProxyHandler replacement) {
		Thread cleanup = new Thread(() -> {
			try {
				replacement.close();
			} catch (RuntimeException cleanupFailure) {
				getLogger().warning("Staged Redis backend proxy handler did not stop cleanly after rollback");
				debug(cleanupFailure);
			}
		}, "VotingPlugin-Staged-Redis-Rollback");
		cleanup.setDaemon(true);
		cleanup.start();
	}

	public void awaitBackendProxyHandlerRollback(BackendProxyRestart restart, long deadlineNanos) {
		if (restart != null && restart.previousPrepared) {
			restart.previous.awaitRestoreAfterFailedReplacement(deadlineNanos);
		}
	}

	/** Applies only proxy communication settings without reloading unrelated Bukkit configuration. */
	public synchronized void reloadBackendProxyMethodFromControl() {
		reloadBackendProxyMethodSettingsFromControl();
		restartBackendProxyHandler();
	}

	/** Bukkit-side narrow preparation for a proxy-method Control APPLY. */
	public synchronized BackendProxyRestart prepareBackendProxyMethodRestartFromControl() {
		reloadBackendProxyMethodSettingsFromControl();
		return prepareBackendProxyHandlerRestart();
	}

	private void reloadBackendProxyMethodSettingsFromControl() {
		bungeeSettings.reloadData();
		getOptions().setServer(bungeeSettings.getServer());
		updateAdvancedCoreHook();
	}

	/** Keeps one plugin-message listener for the plugin lifetime and atomically swaps its active backend handler. */
	public synchronized void activateBackendPluginMessageHandler(GlobalMessageHandler target) {
		if (backendPluginMessageRelay == null) {
			backendPluginMessageRelay = new PluginMessageHandler() {
				@Override
				public void onReceive(com.bencodez.simpleapi.servercomm.codec.JsonEnvelope envelope) {
					GlobalMessageHandler current = backendPluginMessageTarget.get();
					if (current != null) current.onMessage(envelope);
				}
			};
		}
		com.bencodez.simpleapi.servercomm.pluginmessage.PluginMessage current = getPluginMessaging();
		if (backendPluginMessageRelayOwner != current) {
			if (backendPluginMessageRelayOwner != null) {
				backendPluginMessageRelayOwner.getPluginMessages().remove(backendPluginMessageRelay);
			}
			current.add(backendPluginMessageRelay);
			backendPluginMessageRelayOwner = current;
		}
		backendPluginMessageTarget.set(target);
	}

	public void deactivateBackendPluginMessageHandler(GlobalMessageHandler target) {
		backendPluginMessageTarget.compareAndSet(target, null);
	}

	/** Handles the non-secret acknowledgement for a pending proxy-mediated enrollment. */
	public void handleBackendControlEnrollmentResult(com.bencodez.simpleapi.servercomm.codec.JsonEnvelope envelope) {
		BackendControlAutoEnrollment enrollment = backendControlAutoEnrollment;
		if (enrollment != null) enrollment.handle(envelope);
	}

	/** Confirms that the generated credential authenticated to the configured Control endpoint. */
	public void backendControlAuthenticated(String nodeId, String credentialFile, String endpoint, String verifier) {
		BackendControlAutoEnrollment enrollment = backendControlAutoEnrollment;
		if (enrollment != null) enrollment.connectorAuthenticated(nodeId, credentialFile, endpoint, verifier);
	}

	private void migrateVoteBroadcast(Config configFile) {
		ConfigurationSection cfg = configFile.getData();
		// If new section exists, do nothing
		if (cfg.isConfigurationSection("VoteBroadcast")) {
			return;
		}

		// Create VoteBroadcast section
		org.bukkit.configuration.ConfigurationSection vb = cfg.createSection("VoteBroadcast");

		// Detect old AlternateBroadcast
		boolean altEnabled = cfg.getBoolean("Format.AlternateBroadcast.Enabled", false);
		int altDelay = cfg.getInt("Format.AlternateBroadcast.Delay", 30);
		String altMsg = cfg.getString("Format.AlternateBroadcast.Broadcast",
				"&6[Vote] &a%numberofplayers% voted recently! /vote");

		// Old single vote message
		String oldBroadcastMsg = cfg.getString("Format.BroadcastMsg",
				"&6[Vote] &aThanks &e%player% &afor voting on &e%SiteName%");

		// Map old -> new
		if (altEnabled) {
			vb.set("Type", "INTERVAL_SUMMARY_GLOBAL");
			vb.set("Duration", altDelay + "m");
			vb.set("MaxSitesListed", 0);

			org.bukkit.configuration.ConfigurationSection fmt = vb.createSection("Format");

			// Header uses the old interval broadcast line (make it clearer + include new
			// placeholders)
			fmt.set("Header", altMsg.replace("%numberofplayers%", "%numberofplayers%").replace("%players%", "%players%")
					.replace("%numberofsites%", "%numberofsites%").replace("%sites%", "%sites%"));

			// Default: list entries like "Player (N)" (the handler feeds that as item text)
			fmt.set("ListLine", "&7 - &6%site%");
			fmt.set("BroadcastMsg", "&6[Vote] &aThanks &e%player% &afor voting on &e%site%&a!");

		} else {
			vb.set("Type", "EVERY_VOTE");
			vb.set("Duration", "2m");
			vb.set("MaxSitesListed", 0);

			org.bukkit.configuration.ConfigurationSection fmt = vb.createSection("Format");
			fmt.set("BroadcastMsg", oldBroadcastMsg.replace("%SiteName%", "%site%")); // convert placeholder name
			fmt.set("Header", "&6[Vote] &aThanks &e%player% &afor voting on &e%sites_count% &asites:");
			fmt.set("ListLine", "&7 - &e%site%");
		}
		plugin.getLogger().info("Migrated vote broadcast settings to new format.");
		configFile.saveData();
	}

	@Getter
	private volatile com.bencodez.votingplugin.util.ServerDataPublicationFence serverDataPublicationFence;

	private volatile com.bencodez.votingplugin.data.GenerationFencedServerDataFile fencedServerDataFile;

	private java.util.concurrent.CompletableFuture<Void> serverDataFinalPublication;
	private boolean serverDataFinalPublicationReserved;
	private boolean serverDataFinalStageAttached;
	private volatile boolean serverDataEnableCleanupStarted;
	private volatile boolean serverDataEnableAdmissionRejected;

	@Override
	public com.bencodez.advancedcore.data.ServerData getServerDataFile() {
		var file = super.getServerDataFile();
		var current = fencedServerDataFile;
		if (current != null && current.wraps(file)) {
			// The SDK replaces its file after pre-load. A failed new generation has
			// no file to finalize; never expose the predecessor as its current owner.
			return current.belongsTo(serverDataPublicationFence) ? current : null;
		}
		synchronized (this) {
			file = super.getServerDataFile();
			var owner = serverDataPublicationFence;
			if (file == null || owner == null) return file;
			current = fencedServerDataFile;
			if (current != null && current.wraps(file) && !current.belongsTo(owner)) return null;
			if (current == null || !current.wraps(file)) {
				current = new com.bencodez.votingplugin.data.GenerationFencedServerDataFile(this, file, owner);
				fencedServerDataFile = current;
			}
			return current;
		}
	}

	/** Capture the existing AdvancedCore executors which can still publish server-data state. */
	public ScheduledExecutorService[] getServerDataWriterExecutors() {
		var checker = getTimeChecker();
		return new ScheduledExecutorService[] { getTimer(), getLoginTimer(), getInventoryTimer(),
				checker == null ? null : checker.getTimer() };
	}

	@Override
	public void onEnable() {
		synchronized (this) {
			// Bind a retained SDK file before changing owner. AdvancedCore replaces its
			// private file only later in loadHook(), after onPreLoad().
			if (serverDataPublicationFence != null) getServerDataFile();
			serverDataPublicationFence = com.bencodez.votingplugin.util.ServerDataPublicationFence.beginGeneration(
					getDataFolder().toPath().resolve("ServerData.yml"));
            try { serverDataPublicationFence.retainForProcessExit(); }
            catch (RuntimeException | Error registrationFailure) {
                serverDataEnableAdmissionRejected = true;
                try { serverDataPublicationFence.retire(); }
                catch (RuntimeException | Error cleanupFailure) {
                    if (cleanupFailure != registrationFailure) registrationFailure.addSuppressed(cleanupFailure);
                }
                throw registrationFailure;
            }
			serverDataFinalPublication = new java.util.concurrent.CompletableFuture<>();
			serverDataFinalPublicationReserved = false;
			serverDataFinalStageAttached = false;
			serverDataEnableCleanupStarted = false;
			serverDataEnableAdmissionRejected = false;
		}
		// Failed startup can already own SDK writers; disable must retire them before replacement.
		try { super.onEnable(); }
		catch (RuntimeException | Error failure) {
			// SDK admission can fail before its startup-cleanup try/catch. Such an
			// attempt admitted no new writers and must not strand an empty plugin owner.
			// An admitted startup failure already entered our onDisable; preserve its drain.
			if (!serverDataEnableCleanupStarted) {
				serverDataEnableAdmissionRejected = true;
				try {
					serverDataPublicationFence.retire();
					serverDataFinalPublication.complete(null);
				} catch (RuntimeException | Error cleanupFailure) {
					if (cleanupFailure != failure) failure.addSuppressed(cleanupFailure);
				}
			}
			throw failure;
		}
	}

    /** Start a fresh ingress generation only after the prior consumers retired. */
    private void resetDateVoteIngressForEnable() {
        if ((localVotifierListener != null || acceptedVoteIngressRegistered || timeQueueIngressRegistered)
                && (completedUnloadSteps == null || !completedUnloadSteps.contains("event handlers")
                    || localVotifierListener != null && !completedUnloadSteps.contains("local Votifier ingress"))) {
            throw new IllegalStateException("Previous vote ingress did not retire");
        }
        dateVoteIngressGeneration++;
        localVotifierIngressReady = false;
        localVotifierIngressClosed = false;
        acceptedVoteIngressRegistered = false;
        timeQueueIngressRegistered = false;
        localVotifierListener = null;
        timeQueueHandler = null;
    }

	// Bukkit routes declared commands here until the normal executors are registered.
	private volatile boolean waitingForUserStorage;

	@Override
	public boolean onCommand(org.bukkit.command.CommandSender sender, org.bukkit.command.Command command,
			String label, String[] args) {
		if (!waitingForUserStorage) return super.onCommand(sender, command, label, args);
		sender.sendMessage("VotingPlugin is waiting for its user database. Please try again later.");
		return true;
	}

	@Override
	public void onPreLoad() {
        resetDateVoteIngressForEnable();
		plugin = this;
		unloadInProgress.set(false);
		completedUnloadSteps = new java.util.HashSet<>();
		signShutdownPublication = null;

		setupFiles();
		waitingForUserStorage = configFile.isSqlStartupRecoveryEnabled();
		if ("SQLITE".equalsIgnoreCase(configFile.getData().getString("DataStorage", "SQLITE"))) {
			try {
				// Use the platform driver (or optional MySQLDriver plugin), as in 7.1.1.
				Class.forName("org.sqlite.JDBC", false, VotingPluginMain.class.getClassLoader());
			} catch (ClassNotFoundException | LinkageError failure) {
				throw new IllegalStateException("SQLite JDBC is unavailable. Use a server-provided driver "
						+ "or install a compatible MySQLDriver plugin and restart; no storage type was changed.", failure);
			}
		}

		loadVoteSites();

		votingPluginUserManager = new UserManager(this);
		votingPluginUserManager.addCachingKeys();
		// Configured streaks register user keys. AdvancedCore builds the SQL schema before onPostLoad.
		voteStreakHandler = new VoteStreakHandler(this);
		voteStreakHandler.reload();

		updateAdvancedCoreHook();

		addUserStartup(new UserStartup() {

			@Override
			public void onStartUp(AdvancedCoreUser user) {

			}

			@Override
			public void onStart() {

			}

			@Override
			public void onFinish() {
				topVoterHandler.loadLastMonth();

				topVoterHandler.loadPreviousMonthTopVoters();

				setUpdate(true);
				update();
			}
		});

	}

	@Override
	public void onDisable() {
		// The rejected enable owns no SDK shutdown stage to complete a new reservation.
		if (serverDataEnableAdmissionRejected) return;
		runShutdownStep("server-data process drain", this::beginServerDataProcessDrain);
		serverDataEnableCleanupStarted = true;
		runShutdownStep("Discord leaderboards", () -> {
			if (discordHandler != null) discordHandler.close();
		});
		runShutdownStep("setup reminder", this::stopAutoCreateVoteSitesSetupReminder);
		runShutdownStep("server-data writer retirement", () -> {
			if (serverDataPublicationFence != null) {
				retainServerDataFinalPublication();
				var coreWriters = getServerDataWriterExecutors();
				var writers = java.util.Arrays.copyOf(coreWriters, coreWriters.length + 1);
				writers[coreWriters.length] = voteTimer;
				serverDataPublicationFence.retainUntilTermination(writers);
			}
		});
		try {
			runShutdownStep("offline vote handoffs", () -> {
				if (offlineVoteOwnerHandoffs != null) offlineVoteOwnerHandoffs.close();
			});
		} finally {
			try { shutdownVoteReminders(); }
			finally {
				try { super.onDisable(); }
				finally { runShutdownStep("server-data publication owner", () -> {
					if (serverDataPublicationFence != null) serverDataPublicationFence.retire();
				}); }
			}
		}
	}

	/** Reserve before SDK shutdown can enqueue a final file publication. No YAML lock or wait. */
	private void retainServerDataFinalPublication() {
		synchronized (this) {
			if (serverDataFinalPublicationReserved) return;
			if (serverDataFinalPublication == null)
				serverDataFinalPublication = new java.util.concurrent.CompletableFuture<>();
			serverDataPublicationFence.retainUntilSuccessfulPublication(serverDataFinalPublication);
			serverDataFinalPublicationReserved = true;
		}
	}

	@Override
	public void onShutdownComplete(java.util.concurrent.CompletionStage<Void> finalFilesStage) {
		java.util.concurrent.CompletableFuture<Void> publication;
		synchronized (this) {
			publication = serverDataFinalStageAttached ? null : serverDataFinalPublication;
			serverDataFinalStageAttached = true;
		}
		try {
			if (publication != null) {
				try {
					java.util.Objects.requireNonNull(finalFilesStage).whenComplete((ignored, failure) -> {
						if (failure == null) publication.complete(null);
						else publication.completeExceptionally(failure);
					});
				} catch (Throwable failure) { publication.completeExceptionally(failure); }
			}
		} finally { super.onShutdownComplete(finalFilesStage); }
	}

	private Settings autoCreateVoteSitesReminderSettings() {
		return new Settings(true, configFile.isAutoCreateVoteSites(),
				AutoCreateVoteSitesReminderState.DEFAULT_THRESHOLD_MILLIS,
				AutoCreateVoteSitesReminderState.DEFAULT_REPEAT_MILLIS);
	}

	private void stopAutoCreateVoteSitesSetupReminder() {
		AutoCreateVoteSitesReminderService current = autoCreateVoteSitesSetupReminder;
		autoCreateVoteSitesSetupReminder = null;
		ScheduledExecutorService worker = autoCreateVoteSitesReminderWorker;
		autoCreateVoteSitesReminderWorker = null;
		try {
			if (current != null) current.closeAsync();
		} finally {
			if (worker != null) worker.shutdown();
		}
	}

	private void shutdownVoteReminders() {
		if (voteRemindersManager != null) {
			voteRemindersManager.shutdown();
			voteRemindersManager = null;
		}
	}

	@Override
	public void onUnLoad() {
		runShutdownStep("server-data process drain", this::beginServerDataProcessDrain);
		if (!unloadInProgress.compareAndSet(false, true)) {
			runShutdownStep("time queue retry", () -> {
				if (timeQueueHandler != null) timeQueueHandler.saveForShutdown();
			});
			return;
		}
		try {
			if (completedUnloadSteps == null) completedUnloadSteps = new java.util.HashSet<>();
			runUnloadStep("Discord leaderboards", () -> {
				if (discordHandler != null) discordHandler.close();
			});
			runUnloadStep("top voter display", this::retireTopVoterDisplayFilter);
			runUnloadStep("streak menu", () -> {
				if (voteStreaksMenu != null) voteStreaksMenu.close();
			});
			runUnloadStep("setup reminder", this::stopAutoCreateVoteSitesSetupReminder);
			runUnloadStep("player presence", placeholderPlayerPresence::clear);
			runUnloadStep("backend hosted Control", this::stopBackendHostedControlLifecycle);
			runUnloadStep("backend Control connector", this::stopBackendControlConnectorLifecycle);
			runUnloadStep("backend proxy", () -> {
				if (getBackendProxyHandler() != null) getBackendProxyHandler().closeForShutdown();
			});
			runUnloadStep("backend ordered vote queue", () -> {
				if (backendOrderedVoteOverflowQueue != null) {
					backendOrderedVoteOverflowQueue.close();
					backendOrderedVoteOverflowQueue = null;
				}
			});
			runUnloadStep("webhook manager", () -> {
				if (webhookManager != null) webhookManager.shutdown();
			});
			runUnloadStep("local Votifier ingress", () -> {
				localVotifierIngressClosed = true;
				localVotifierIngressReady = false;
				if (localVotifierListener != null) localVotifierListener.stop();
			});
			runUnloadStep("vote timer", this::shutdownVoteTimer);
			runUnloadStep("Votifier vote queue", () -> {
				if (votifierVoteOverflowQueue != null) {
					votifierVoteOverflowQueue.close();
					votifierVoteOverflowQueue = null;
				}
			});
			runShutdownStep("time queue", () -> {
				if (timeQueueHandler != null) timeQueueHandler.saveForShutdown();
			});
			runUnloadStep("vote reminders", this::shutdownVoteReminders);
			runUnloadStep("cooldown checker", () -> {
				if (coolDownCheck != null) {
					coolDownCheck.shutdown();
					coolDownCheck = null;
				}
			});
			runShutdownStep("signs", this::shutdownSigns);
			runUnloadStep("event handlers", () -> HandlerList.unregisterAll(this));
			// Late producers must see rejection until their overflow and handler cleanup finishes.
			if (completedUnloadSteps.contains("vote timer")) voteTimer = null;
			if (plugin == this) plugin = null;
		} finally { unloadInProgress.set(false); }
	}

    private void beginServerDataProcessDrain() {
        var owner = serverDataPublicationFence;
        if (owner != null) owner.beginShutdown(System.nanoTime());
    }

    private void shutdownSigns() {
        if (signs == null) return;
        var previous = signShutdownPublication;
        if (previous != null && !previous.toCompletableFuture().isCompletedExceptionally()) return;
        signShutdownPublication = java.util.Objects.requireNonNull(signs.storeSignsForShutdown());
    }

	private void runUnloadStep(String name, Runnable step) {
		if (!completedUnloadSteps.contains(name) && runShutdownStep(name, step)) completedUnloadSteps.add(name);
	}

	private boolean runShutdownStep(String name, Runnable step) {
		try {
			step.run();
			return true;
		} catch (RuntimeException | Error failure) {
			try {
				getLogger().log(java.util.logging.Level.WARNING, "Failed to shut down " + name, failure);
			} catch (RuntimeException | Error ignored) {
				// Logging must not prevent the next independent cleanup step.
			}
			return false;
		}
	}

	private void shutdownVoteTimer() {
		if (voteTimer == null) return;
		try {
			voteTimer.shutdown();
			if (!voteTimer.awaitTermination(1, TimeUnit.SECONDS)) voteTimer.shutdownNow();
		} catch (InterruptedException interrupted) {
			Thread.currentThread().interrupt();
			voteTimer.shutdownNow();
		} catch (RuntimeException failure) {
			try {
				getLogger().log(java.util.logging.Level.WARNING, "Failed to shut down vote timer", failure);
			} catch (RuntimeException | Error ignored) { }
			voteTimer.shutdownNow();
		}
	}

	/**
	 * Register commands.
	 */
	private void registerCommands() {
		commandLoader = new CommandLoader(this);
		commandLoader.loadCommands();
		commandLoader.loadAliases();

		// /adminvote, /av
		getCommand("adminvote").setExecutor(new CommandAdminVote(this));
		getCommand("adminvote").setTabCompleter(new AdminVoteTabCompleter());
		getCommand("adminvote").setPermission("VotingPlugin.Commands.AdminVote");
		getCommand("av").setExecutor(new CommandAdminVote(this));
		getCommand("av").setTabCompleter(new AdminVoteTabCompleter());
		getCommand("av").setPermission("VotingPlugin.Commands.AdminVote");

		Permission perm = Bukkit.getPluginManager().getPermission("VotingPlugin.Player");
		if (perm != null) {
			if (configFile.isGiveDefaultPermission()) {
				perm.setDefault(PermissionDefault.TRUE);
				getLogger().info("Giving VotingPlugin.Player permission by default, can be disabled in the config");
			} else {
				perm.setDefault(PermissionDefault.OP);
			}
		}

		plugin.debug("Loaded Commands");

	}

    /** Capture external events early; only the existing bounded workers may buffer/process them. */
    void registerEarlyVotifierIngress() {
        if (localVotifierIngressClosed || !isVotifierLoaded() || localVotifierListener != null) return;
        long generation = dateVoteIngressGeneration;
        java.util.function.BooleanSupplier ready = () -> dateVoteIngressGeneration == generation
                && localVotifierIngressReady && !localVotifierIngressClosed;
        VotiferEvent listener = new VotiferEvent(this, ready);
        // Publish the memory owner before capture. Its independent worker loads
        // disk state; vote-executor cancellation cannot discard queue setup.
        votifierVoteOverflowQueue = VotifierVoteOverflowQueue.initializeConfirmedAsync(this,
                listener::processVoteConfirmed, ready);
        localVotifierListener = listener;
        if (localVotifierIngressReady) votifierVoteOverflowQueue.start();
        getServer().getPluginManager().registerEvents(listener, this);
    }

	private void registerEvents() {
		voteStreaksMenu = new com.bencodez.votingplugin.streaks.VoteStreaksMenu(this);
		getServer().getPluginManager().registerEvents(voteStreaksMenu, this);
		PluginManager pm = getServer().getPluginManager();

		pm.registerEvents(new PlayerJoinEvent(this), this);
        pm.registerEvents(new com.bencodez.votingplugin.listeners.DateVoteMenuOpenGuard(), this);
		pm.registerEvents(new PlayerPostVoteLoggerListener(this), this);
		pm.registerEvents(new PlayerSpecialRewardLoggerListener(this), this);
		pm.registerEvents(new VoteShopPurchaseLoggerListener(this), this);
		pm.registerEvents(new VoteMilestoneVoteLogListener(this), this);
		pm.registerEvents(new SignChange(this), this);
		pm.registerEvents(new BlockBreak(this), this);

		pm.registerEvents(new VoteRemindersListener(this), this);

		if (!plugin.getConfigFile().isDisableInteractEvent()) {
			pm.registerEvents(new PlayerInteract(this), this);
		}


		pm.registerEvents(new VotingPluginUpdateEvent(this), this);
		/*
		 * if (!NMSManager.getInstance().isVersion("1.12")) { pm.registerEvents(new
		 * PlayerCommandSendListener(this), this); }
		 */
		coolDownCheck = new CoolDownCheck(this);
		pm.registerEvents(coolDownCheck, this);

		pm.registerEvents(new AliasCommandFilterListener(this), this);

		plugin.debug("Loaded Events");

	}

	/**
	 * Reload.
	 */
	@Override
	public void reload() {
		reloadPlugin(false, true, true);
	}

	public void reloadAll() {
		reloadPlugin(true, true, true);
	}

	/** Captures Bukkit presence while the lifecycle caller owns platform access. */
	public void refreshPlaceholderPlayerPresence() {
		boolean onlineMode = getOptions().isOnlineMode();
		placeholderPlayerPresence.refresh(Bukkit::getOnlinePlayers, (player, capture) ->
				com.bencodez.votingplugin.util.BukkitCompletionScheduler.run(this, player, () -> {
					if (!player.isOnline()) return;
					UUID storageUuid = placeholderPlayerPresence.storageUuid(player);
					capture.accept(storageUuid == null ? placeholderStorageUuid(player, onlineMode) : storageUuid);
				}, () -> { }, () -> { }));
	}

	static UUID placeholderStorageUuid(Player player, boolean onlineMode) {
		if (onlineMode) return player.getUniqueId();
		String resolvedUuid = UuidLookup.getInstance().getUUIDWithoutStorage(player.getName());
		try {
			return UUID.fromString(resolvedUuid);
		} catch (IllegalArgumentException | NullPointerException ignored) {
			return player.getUniqueId();
		}
	}

	/** Reloads configuration applied by Control before its result is acknowledged. */
	public void reloadFromControl() {
		// Control publishes a separately prepared handler only after validation and
		// handoff. Keep the predecessor and its transport policy stable until then.
		reloadPlugin(false, false, false);
	}

	private void reloadPlugin(boolean userStorage, boolean reconcileHostedControl,
			boolean updateActiveBackendRuntime) {
		if (offlineVoteOwnerHandoffs != null) offlineVoteOwnerHandoffs.pause();
		retireTopVoterDisplayFilter();
		try {
		if (voteStreaksMenu != null) voteStreaksMenu.suspend();
		configFile.reloadData();
		configFile.loadValues();
		AutoCreateVoteSitesReminderService setupReminder = autoCreateVoteSitesSetupReminder;
		if (setupReminder != null) setupReminder.reload(autoCreateVoteSitesReminderSettings());

		configVoteSites.reloadData();

		specialRewardsConfig.reloadData();

		voteMilestonesManager.reload();

		gui.reloadData();
		shopFile.reloadData();

		bungeeSettings.reloadData();
		updateAdvancedCoreHook();

		reloadAdvancedCore(userStorage);
		initializeTopVoterDisplayFilter();
		// PerServerPoints can switch shared point storage on during a live reload.
		// Re-evaluate after storage has reloaded; UserManager keeps this lifecycle task unique.
		getVotingPluginUserManager().startSharedPointTransferRecovery();

        getOptions().setServer(bungeeSettings.getServer());
        getDateVoteMilestones().reload();
		reloadBackendProxyRuntime(updateActiveBackendRuntime, userStorage);
		checkYMLError();

		plugin.loadVoteSites();

		getOptions().setServer(bungeeSettings.getServer());
		if (userStorage) {
			placeholders.load();
			placeholders.reload();
		}

		if (voteRemindersManager != null) {
			voteRemindersManager.reload();
		}

		if (webhookManager != null) { webhookManager.reload(); }

		coolDownCheck.checkEnabled();

		getVoteStreakHandler().reload();

		loadVoteBroadcast();

		voteShopManager.reload();

		loadDirectlyDefined();

		if (reconcileHostedControl) restartBackendControlConnector();

		setUpdate(true);
		} finally {
			if (voteStreaksMenu != null) voteStreaksMenu.resume();
			if (offlineVoteOwnerHandoffs != null) offlineVoteOwnerHandoffs.resume();
		}
	}

	void reloadBackendProxyRuntime(boolean updateActiveRuntime, boolean userStorage) {
		if (!updateActiveRuntime) return;
		if (bungeeSettings.isUseBungeecoord()) {
			BackendProxyHandler handler = getBackendProxyHandler();
			if (handler == null) {
				loadBungeeHandler();
				handler = getBackendProxyHandler();
			} else {
				reloadActiveBackendTransportSecurity(handler);
				handler.reloadPresenceReporting();
			}
			if (userStorage && handler != null) {
				handler.loadGlobalMysql();
			}
		} else if (getBackendProxyHandler() != null) {
			getBackendProxyHandler().disablePresenceReporting();
		}
	}

	void reloadActiveBackendTransportSecurity(BackendProxyHandler handler) {
		try {
			handler.reloadSharedTransportSecurity();
		} catch (RuntimeException failure) {
			getLogger().warning("Backend transport security settings were not applied; the previous policy remains active");
			debug(failure);
		}
	}

	private void loadVoteBroadcast() {
		ConfigurationSection sec = getConfigFile().getData().getConfigurationSection("VoteBroadcast");
		BroadcastSettings settings = BroadcastSettings.load(sec);

		if (broadcastHandler == null) {
			// Backend servers only: create once
			broadcastHandler = new BroadcastHandler(this, settings, ZoneId.systemDefault());
		} else {
			// Reload-safe: just update settings + reschedule interval if needed
			broadcastHandler.setSettings(settings);
		}
	}

	private void setupFiles() {
		configFile = new Config(this);
		configFile.setup();
		configFile.setIgnoreCase(plugin.getConfigFile().isCaseInsensitiveYMLFiles());
		configFile.reloadData();

		migrateVoteBroadcast(configFile);

		configVoteSites = new ConfigVoteSites(this);
		configVoteSites.setup();

		specialRewardsConfig = new SpecialRewardsConfig(this);
		specialRewardsConfig.setup();

		bungeeSettings = new BungeeSettings(this);
		bungeeSettings.setup();

		serverData = new ServerData(this);

		gui = new GUI(this);
		gui.setup();

		shopFile = new ShopFile(this);
		shopFile.setup();

		checkYMLError();

		plugin.debug("Loaded Files");
	}

	public void update() {
		backgroundTask().run();
	}



	@Getter
	private VoteMilestonesManager voteMilestonesManager;


	public void loadVoteLoggingMySQL() {
		if (voteLogManager == null) {
			voteLogManager = new VoteLogManager(this);
		}
		voteLogManager.load();
	}


	public void updateAdvancedCoreHook() {
		getJavascriptEngine().put("VotingPlugin", this);
		allowDownloadingFromSpigot(15358);
		setConfigData(new YMLConfig(this, null) {
			@Override
			public ConfigurationSection getData() {
				return configFile.getData();
			}

			@Override
			public void createSection(String key) {
				configFile.createSection(key);
			}

			@Override
			public void saveData() {
				configFile.saveData();
			}

			@Override
			public void setValue(String path, Object value) {
				configFile.setValue(path, value);
			}
		});
		if (bungeeSettings.isUseBungeecoord()) {
			getOptions().setPerServerRewards(getBungeeSettings().isPerServerRewards());
		}
	}

}
