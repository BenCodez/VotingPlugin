
package com.bencodez.votingplugin.specialrewards.voteparty;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;

import org.bukkit.Bukkit;
import org.bukkit.command.CommandSender;
import org.bukkit.entity.Player;
import org.bukkit.event.EventHandler;
import org.bukkit.event.Listener;

import com.bencodez.advancedcore.api.messages.PlaceholderUtils;
import com.bencodez.advancedcore.api.misc.MiscUtils;
import com.bencodez.advancedcore.api.time.TimeType;
import com.bencodez.advancedcore.api.time.events.DayChangeEvent;
import com.bencodez.advancedcore.api.time.events.MonthChangeEvent;
import com.bencodez.advancedcore.api.time.events.WeekChangeEvent;
import com.bencodez.simpleapi.array.ArrayUtils;
import com.bencodez.simpleapi.messages.MessageAPI;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.events.VotePartyEvent;
import com.bencodez.votingplugin.user.VotingPluginUser;

/** Coordinates VoteParty voting, reminders, commands, and reset events. */
public class VoteParty implements Listener {

	private VotingPluginMain plugin;
	private final VotePartyState state;
	private final VotePartyRewardHandler rewardHandler;

	private final ThreadLocal<Boolean> onStorageWorker = ThreadLocal.withInitial(() -> false);
	private long generation;
	private final java.util.List<String> contributions = new ArrayList<>();
	private java.util.List<String> historicalVoters;
	private Preparation preparation;
	private final java.util.ArrayDeque<ForcedRequest> forcedRequests = new java.util.ArrayDeque<>();
	// Coalesce automatic checks while busy; ResetCount=false must not create a self-triggering loop.
	private boolean automaticPending, automaticForce;
	private final List<Reminder> automaticReminders = new ArrayList<>();
	private java.util.concurrent.ScheduledFuture<?> retry;
	private boolean recoveryQueued;

	/**
	 * Constructs a new VoteParty.
	 *
	 * @param plugin the main plugin instance
	 */
	public VoteParty(VotingPluginMain plugin) {
		this.plugin = plugin;
		this.state = new VotePartyState(plugin);
		this.rewardHandler = new VotePartyRewardHandler(plugin, state, this);
	}

	/**
	 * Adds a vote total for the user.
	 *
	 * @param user the voting plugin user
	 */
	public void addTotal(VotingPluginUser user) {
		if (queueShared(() -> addTotal(user))) return;
		String id = user.getUUID();
		synchronized (this) {
			setTotalVotes(getTotalVotes() + 1);
			if (historicalVoters != null || preparation != null || !contributions.isEmpty()) contributions.add(id);
		}
		user.setVotePartyVotes(user.getVotePartyVotes() + 1);
		plugin.getPlaceholders().onVotePartyUpdate();
	}

	/**
	 * Adds the vote player.
	 *
	 * @param user the user
	 */
	public void addVotePlayer(VotingPluginUser user) {
		if (queueShared(() -> addVotePlayer(user))) return;
		String uuid = user.getUUID();
		List<String> voted = getVotedUsers();
		if (!voted.contains(uuid)) {
			voted.add(uuid);
			setVotedUsers(voted);
			if (preparation == null && contributions.isEmpty()) historicalVoters = new ArrayList<>(voted);
		}
	}

	/**
	 * Checks if vote party requirements are met and triggers if appropriate.
	 *
	 * @param user        the voting plugin user
	 * @param forceBungee whether to force Bungee processing
	 */
	public void check(VotingPluginUser user, boolean forceBungee) {
		if (queueShared(() -> check(user, forceBungee))) return;
		if (sharedManager() != null) { beginPreparation(true, forceBungee); return; }
		if (getTotalVotes() < getVotesRequired()) {
			plugin.extraDebug("Not enough votes for vote party: " + getTotalVotes() + " / " + getVotesRequired());
			return;
		}

		if (plugin.getSpecialRewardsConfig().isVotePartyOnlyOncePerDay()
				&& plugin.getServerData().isLastVotePartySameDay()) {
			plugin.extraDebug("Already had vote party today");
			return;
		}
		if (plugin.getSpecialRewardsConfig().isVotePartyOnlyOncePerWeek()
				&& plugin.getServerData().isLastVotePartySameWeek()) {
			plugin.extraDebug("Already had vote party this week");
			return;
		}
		if (plugin.getSpecialRewardsConfig().isVotePartyResetCount()) {
			setTotalVotes(getTotalVotes() - getVotesRequired());
		}

		VotePartyEvent event = new VotePartyEvent();
		Bukkit.getPluginManager().callEvent(event);
		if (event.isCancelled()) {
			return;
		}

		giveRewards(user, forceBungee);

		if (plugin.getSpecialRewardsConfig().getVotePartyIncreaseVotesRequired() > 0) {
			plugin.getServerData().setVotePartyExtraRequired(plugin.getServerData().getVotePartyExtraRequired()
					+ plugin.getSpecialRewardsConfig().getVotePartyIncreaseVotesRequired());
		}

		plugin.getServerData().updateLastVoteParty();

		if (plugin.getSpecialRewardsConfig().isVotePartyOnlyOncePerWeek()) {
			plugin.getServerData().updateLastVotePartyWeek();
		}
	}

	/**
	 * Checks and sends vote reminders if requirements are met.
	 *
	 * @param user the voting plugin user
	 */
	public void checkVoteReminder(VotingPluginUser user) {
		if (!user.isVanished()) {
			int neededVotes = getNeededVotes();

			for (Integer num1 : plugin.getSpecialRewardsConfig().getVotePartyVoteReminderAtVotes()) {
				int num = num1.intValue();
				if (neededVotes == num) {
					String broadcastMessage = plugin.getSpecialRewardsConfig().getVotePartyVoteReminderBroadcast();
					HashMap<String, String> placeholders = new HashMap<>();
					placeholders.put("player", user.getPlayerName());
					placeholders.put("votesrequired", "" + neededVotes);
					MiscUtils.getInstance()
							.broadcast(PlaceholderUtils.replacePlaceHolder(broadcastMessage, placeholders));

					MiscUtils.getInstance().executeConsoleCommands(
							plugin.getSpecialRewardsConfig().getVotePartyVoteReminderCommands(), placeholders, false);
				}
			}
		}
	}

	/**
	 * Command vote party.
	 *
	 * @param sender the sender
	 */
	public void commandVoteParty(CommandSender sender) {
		if (plugin.getSpecialRewardsConfig().isVotePartyEnabled()) {
			ArrayList<String> msg = plugin.getConfigFile().getFormatCommandsVoteParty();
			var display = plugin.getServerData().getVotePartyDisplay();
			int votesRequired = display.required(plugin.getSpecialRewardsConfig().getVotePartyVotesRequired());
			int votes = display.total();
			int neededVotes = votesRequired - votes;
			HashMap<String, String> placeholders = new HashMap<>();
			placeholders.put("votesrequired", "" + votesRequired);
			placeholders.put("neededvotes", "" + neededVotes);
			placeholders.put("votes", "" + votes);
			msg = ArrayUtils.colorize(PlaceholderUtils.replacePlaceHolder(msg, placeholders));
			if (sender instanceof Player) {
				Player p = (Player) sender;
				sender.sendMessage(ArrayUtils.convert(PlaceholderUtils.replacePlaceHolders(msg, p)));
			} else {
				sender.sendMessage(ArrayUtils.convert(msg));
			}
		} else {
			sender.sendMessage(MessageAPI.colorize("&cVoteParty not enabled"));
		}
	}

	/**
	 * Gets the needed votes.
	 *
	 * @return the needed votes
	 */
	public int getNeededVotes() {
		return getVotesRequired() - getTotalVotes();
	}

	/**
	 * Gets a random player name from voted users.
	 *
	 * @return random player name or "No Player" if none available
	 */
	public String getRandomPlayerName() {
		return rewardHandler.randomOnlinePlayerName();
	}

	/**
	 * Gets the total votes.
	 *
	 * @return the total votes
	 */
	public int getTotalVotes() {
		return state.getTotalVotes();
	}

	/**
	 * Gets the voted users.
	 *
	 * @return the voted users
	 */
	public List<String> getVotedUsers() {
		return state.getVotedUsers();
	}

	/**
	 * Gets the number of votes required for the vote party.
	 *
	 * @return votes required including extra requirements
	 */
	public int getVotesRequired() {
		return state.getVotesRequired();
	}

	/**
	 * Gives vote party reward to a user.
	 *
	 * @param user      the voting plugin user
	 * @param useBungee whether to use Bungee processing
	 */
	public void giveReward(VotingPluginUser user, boolean useBungee) {
		if (plugin.getSpecialRewardsConfig().getVotePartyUserVotesRequired() > 0
				&& user.getVotePartyVotes() < plugin.getSpecialRewardsConfig().getVotePartyUserVotesRequired()) {
			return;
		}
		giveReward(user, user.isOnline(), useBungee);
	}

	/**
	 * Gives vote party reward to a user with online status.
	 *
	 * @param user      the voting plugin user
	 * @param online    whether the user is online
	 * @param useBungee whether to use Bungee processing
	 */
	public void giveReward(VotingPluginUser user, boolean online, boolean useBungee) {
		rewardHandler.giveReward(user, online, useBungee);
	}

	/**
	 * Gives rewards to all eligible players for the vote party.
	 *
	 * @param orgUser     the original voting user who triggered the party
	 * @param forceBungee whether to force Bungee processing
	 */
	public void giveRewards(VotingPluginUser orgUser, boolean forceBungee) {
		if (queueShared(() -> giveRewards(orgUser, forceBungee))) return;
		if (sharedManager() != null) { beginPreparation(false, forceBungee); return; }
		rewardHandler.giveRewards(orgUser, forceBungee);
		// Clear this party's recipient list immediately, as before. Delaying it
		// would risk wiping voters recorded for the next party.
		setVotedUsers(new ArrayList<>());
		// Shared-MySQL recipients capture eligibility on AdvancedCore's ordered
		// storage worker. Only the persisted per-user counter wipe must run
		// behind those reads; it must not overtake deferred eligibility checks.
		com.bencodez.advancedcore.api.user.usercache.UserDataManager manager =
				plugin.getUserManager().getDataManager();
		if (manager != null && manager.deferSharedStorageWork(this::resetVotePartyCount)) return;
		resetVotePartyCount();
	}

	/**
	 * Handles day change events to reset vote party if configured.
	 *
	 * @param event the day change event
	 */
	@EventHandler
	public void onDayChange(DayChangeEvent event) {
		if (event.getTransition() != null
				&& !plugin.getConfigFile().isAutomaticTimeChangeEnabled(TimeType.DAY)) {
			return;
		}
		if (plugin.getSpecialRewardsConfig().isVotePartyResetEachDay()) {
			reset(true);
		}
	}

	/**
	 * Handles month change events to reset vote party if configured.
	 *
	 * @param event the month change event
	 */
	@EventHandler
	public void onMonthChange(MonthChangeEvent event) {
		if (event.getTransition() != null
				&& !plugin.getConfigFile().isAutomaticTimeChangeEnabled(TimeType.MONTH)) {
			return;
		}
		if (plugin.getSpecialRewardsConfig().isVotePartyResetMonthly()) {
			reset(true);
		}

		if (plugin.getSpecialRewardsConfig().isVotePartyResetExtraVotesMonthly()) {
			plugin.getServerData().setVotePartyExtraRequired(0);
		}
	}

	/**
	 * Handles week change events to reset vote party if configured.
	 *
	 * @param event the week change event
	 */
	@EventHandler
	public void onWeekChange(WeekChangeEvent event) {
		if (event.getTransition() != null
				&& !plugin.getConfigFile().isAutomaticTimeChangeEnabled(TimeType.WEEK)) {
			return;
		}
		if (plugin.getSpecialRewardsConfig().isVotePartyResetWeekly()) {
			reset(true);
		}

		if (plugin.getSpecialRewardsConfig().isVotePartyResetExtraVotesWeekly()) {
			plugin.getServerData().setVotePartyExtraRequired(0);
		}
	}

	/**
	 * Registers this class as an event listener.
	 */
	public void register() {
		invalidatePreparation();
		plugin.getServer().getPluginManager().registerEvents(this, plugin);
	}

	/**
	 * Resets the vote party state.
	 *
	 * Shared MySQL resets are queued with votes; returning indicates admission.
	 *
	 * @param override whether to override total votes to zero
	 */
	public void reset(boolean override) {
		if (queueShared(() -> reset(override))) return;
		synchronized (this) {
			invalidatePreparation();
			if (override) state.setTotalVotes(0);
			state.setVotedUsers(new ArrayList<>());
		}
		resetVotePartyCount();
	}

	/**
	 * Resets the vote party count for all users.
	 */
	public void resetVotePartyCount() {
		if (queueShared(this::resetVotePartyCount)) return;
		state.resetUserCounts();
	}

	/**
	 * Sets the total votes.
	 *
	 * @param value the new total votes
	 */
	public synchronized void setTotalVotes(int value) {
		if (!onStorageWorker.get()) invalidatePreparation();
		state.setTotalVotes(value);
	}

	/**
	 * Sets the voted users.
	 *
	 * @param value the new voted users
	 */
	public synchronized void setVotedUsers(List<String> value) {
		if (!onStorageWorker.get()) invalidatePreparation();
		state.setVotedUsers(value);
	}

	/**
	 * Processes a vote for the vote party system.
	 *
	 * @param user        the voting plugin user
	 * @param realVote    whether this is a real vote
	 * @param forceBungee whether to force Bungee processing
	 */
	public void vote(VotingPluginUser user, boolean realVote, boolean forceBungee) {
		vote(user, realVote, forceBungee, user.isOnline());
	}

	/**
	 * Processes a vote for the vote party system using the player's online state
	 * when the vote occurred. Proxy deliveries can be replayed after the player
	 * joins, so current online state must not decide whether an originally offline
	 * vote counts.
	 *
	 * @param user             the voting plugin user
	 * @param realVote         whether this is a real vote
	 * @param forceBungee      whether to force Bungee processing
	 * @param onlineAtVoteTime whether the player was online when the vote occurred
	 */
	public void vote(VotingPluginUser user, boolean realVote, boolean forceBungee,
			boolean onlineAtVoteTime) {
		if (queueShared(() -> vote(user, realVote, forceBungee, onlineAtVoteTime))) return;
		if (sharedManager() != null) applyVote(user, realVote, forceBungee, onlineAtVoteTime);
		else synchronized (this) { applyVote(user, realVote, forceBungee, onlineAtVoteTime); }
	}

	private void applyVote(VotingPluginUser user, boolean realVote, boolean forceBungee, boolean onlineAtVoteTime) {
		if (plugin.getSpecialRewardsConfig().isVotePartyEnabled()) {
			if (plugin.getSpecialRewardsConfig().isVotePartyCountFakeVotes() || realVote) {
				if (plugin.getSpecialRewardsConfig().isVotePartyCountOfflineVotes() || onlineAtVoteTime) {
					addTotal(user);
					addVotePlayer(user);
					Reminder reminder = sharedManager() == null ? null : captureReminder(user);
					check(user, forceBungee);
					if (reminder == null) checkVoteReminder(user);
					else synchronized (this) {
						if (preparation != null && preparation.automatic && !preparation.committed) preparation.reminders.add(reminder);
						else if (automaticPending) automaticReminders.add(reminder);
						else sendReminder(reminder);
					}
				}
			}
		}
	}
	private record Reminder(VotingPluginUser user, java.util.UUID uuid, String name, int needed,
			List<Integer> at, String broadcast, List<String> commands) {
		Reminder shift(int votes) { return new Reminder(user, uuid, name, needed + votes, at, broadcast, commands); }
	}

	private Reminder captureReminder(VotingPluginUser user) {
		var config = plugin.getSpecialRewardsConfig();
		return new Reminder(user, user.getJavaUUID(), user.getPlayerName(), getNeededVotes(),
				List.copyOf(config.getVotePartyVoteReminderAtVotes()), config.getVotePartyVoteReminderBroadcast(),
				List.copyOf(config.getVotePartyVoteReminderCommands()));
	}

	private void sendReminder(Reminder reminder) {
		if (!reminder.at().contains(reminder.needed())) return;
		Runnable emit = () -> {
			var placeholders = new HashMap<String, String>();
			placeholders.put("player", reminder.name()); placeholders.put("votesrequired", "" + reminder.needed());
			for (int at : reminder.at()) if (at == reminder.needed()) {
				MiscUtils.getInstance().broadcast(PlaceholderUtils.replacePlaceHolder(reminder.broadcast(), placeholders));
				MiscUtils.getInstance().executeConsoleCommands(new ArrayList<>(reminder.commands()), placeholders, false);
			}
		};
		Runnable rejected = () -> plugin.getLogger().warning("VoteParty reminder scheduler unavailable");
		com.bencodez.votingplugin.util.BukkitCompletionScheduler.run(plugin, null, () -> {
			Player player = Bukkit.getPlayer(reminder.uuid());
			if (player == null) emit.run();
			else com.bencodez.votingplugin.util.BukkitCompletionScheduler.run(plugin, player,
					() -> { if (!reminder.user().isVanished()) emit.run(); }, emit, rejected);
		}, rejected);
	}

	private com.bencodez.advancedcore.api.user.usercache.UserDataManager sharedManager() {
		var manager = plugin.getUserManager().getDataManager();
		var owner = manager == null ? null : manager.sharedNativeUserStorageOwner();
		return manager != null && manager.hasSharedSqlBackend() && owner != null && owner.mysql() != null ? manager : null;
	}

	/** Only shared VoteParty work is serialized; legacy setters keep their synchronous contract. */
	private boolean queueShared(Runnable work) {
		var manager = sharedManager();
		if (manager == null || onStorageWorker.get()) return false;
		runOnStorageWorker(manager, work);
		return true;
	}

	private void runOnStorageWorker(com.bencodez.advancedcore.api.user.usercache.UserDataManager manager, Runnable work) {
		manager.getTimer().execute(() -> {
			onStorageWorker.set(true);
			try { work.run(); } finally { onStorageWorker.remove(); }
		});
	}

	private synchronized void invalidatePreparation() {
		generation++; automaticPending = false; automaticReminders.clear();
		forcedRequests.removeIf(request -> request.generation != generation);
		if (preparation != null && !preparation.committed) finishPreparation(preparation);
		stopRecoveryIfIdle();
		contributions.clear(); historicalVoters = null;
	}

	/** Retry/cancellation and the reserved cohort belong to the request, including between attempts. */
	private static final class ForcedRequest {
		final boolean force;
		final long generation;
		boolean retryPending;
		int cut;
		List<String> voters;
		ForcedRequest(boolean force, long generation) { this.force = force; this.generation = generation; }
	}

	private static final class Preparation {
		boolean committed, started, debited;
		long submission;
		int requiredDelta;
		com.bencodez.simpleapi.folialib.wrapper.task.WrappedTask task;
		Runnable callback, workerContinuation;
		final List<Reminder> reminders = new ArrayList<>();
		final org.bukkit.configuration.file.FileConfiguration configuration;
		final long generation;
		final ForcedRequest request;
		final int required, minimum, increase, cut;
		final boolean automatic, reset, all, onlineOnly, force, firstToday;
		final java.util.List<String> voters;
		final com.bencodez.advancedcore.AdvancedCorePlugin.UserStorageOwner owner;
		Preparation(VoteParty party, boolean automatic, boolean force) {
			var config = party.plugin.getSpecialRewardsConfig();
			configuration = config.getData();
			generation = party.generation; required = party.getVotesRequired();
			request = automatic ? null : party.forcedRequests.peekFirst();
			minimum = config.getVotePartyUserVotesRequired(); increase = config.getVotePartyIncreaseVotesRequired();
			this.automatic = automatic; reset = config.isVotePartyResetCount();
			all = config.isVotePartyGiveAllPlayers(); onlineOnly = config.isVotePartyGiveOnlinePlayersOnly();
			this.force = force; firstToday = !party.plugin.getServerData().isLastVotePartySameDay();
			if (request != null && request.voters != null) {
				cut = request.cut; voters = request.voters;
			} else {
				cut = automatic && reset ? Math.min(party.contributions.size(), Math.max(0,
						required - Math.max(0, party.getTotalVotes() - party.contributions.size()))) : party.contributions.size();
				if (party.historicalVoters == null) party.historicalVoters = new ArrayList<>(party.getVotedUsers());
				var cohort = new java.util.LinkedHashSet<>(party.historicalVoters);
				cohort.addAll(party.contributions.subList(0, cut)); voters = java.util.List.copyOf(cohort);
				if (request != null) { request.cut = cut; request.voters = voters; }
			}
			owner = party.sharedManager().sharedNativeUserStorageOwner();
		}
	}

	private boolean policyLoaded(Preparation next) {
		var config = plugin.getSpecialRewardsConfig();
		var source = next.configuration;
		return source.getInt("VoteParty.VotesRequired", config.getVotePartyVotesRequired()) == config.getVotePartyVotesRequired()
				&& source.getInt("VoteParty.UserVotesRequired", next.minimum) == next.minimum
				&& source.getInt("VoteParty.IncreaseVotesRequired", next.increase) == next.increase
				&& source.getBoolean("VoteParty.ResetCount", next.reset) == next.reset
				&& source.getBoolean("VoteParty.GiveAllPlayers", next.all) == next.all
				&& source.getBoolean("VoteParty.GiveOnlinePlayersOnly", next.onlineOnly) == next.onlineOnly
				&& source.getBoolean("VoteParty.Enabled", config.isVotePartyEnabled()) == config.isVotePartyEnabled()
				&& source.getBoolean("VoteParty.OnlyOncePerDay", config.isVotePartyOnlyOncePerDay()) == config.isVotePartyOnlyOncePerDay()
				&& source.getBoolean("VoteParty.OnlyOncePerWeek", config.isVotePartyOnlyOncePerWeek()) == config.isVotePartyOnlyOncePerWeek();
	}

	private boolean automaticEligible(int required) {
		var config = plugin.getSpecialRewardsConfig();
		return config.isVotePartyEnabled() && getTotalVotes() >= required
				&& (!config.isVotePartyOnlyOncePerDay() || !plugin.getServerData().isLastVotePartySameDay())
				&& (!config.isVotePartyOnlyOncePerWeek() || !plugin.getServerData().isLastVotePartySameWeek());
	}

	private boolean allowed(Preparation next) {
		var config = plugin.getSpecialRewardsConfig();
		return preparation == next && generation == next.generation
				&& (next.request == null || forcedRequests.peekFirst() == next.request && next.request.generation == generation)
				&& config.getData() == next.configuration && policyLoaded(next) && sharedManager() != null
				&& sharedManager().sharedNativeUserStorageOwner() == next.owner && getVotesRequired() == next.required
				&& config.getVotePartyUserVotesRequired() == next.minimum && config.isVotePartyGiveAllPlayers() == next.all
				&& config.isVotePartyGiveOnlinePlayersOnly() == next.onlineOnly
				&& config.isVotePartyResetCount() == next.reset && config.getVotePartyIncreaseVotesRequired() == next.increase
				&& (!next.automatic || automaticEligible(next.required));
	}

	private synchronized void beginPreparation(boolean automatic, boolean force) {
		if (automatic && preparation == null && forcedRequests.isEmpty() && !automaticPending
				&& !automaticEligible(getVotesRequired())) return;
		if (automatic) { automaticPending = true; automaticForce = force; }
		else forcedRequests.addLast(new ForcedRequest(force, generation));
		ensureRecoveryPulse();
		drainPendingRequests();
	}

	private void startPreparation(boolean automatic, boolean force) {
		var manager = sharedManager();
		Preparation next;
		synchronized (this) {
			if (manager == null || automatic && !automaticEligible(getVotesRequired())) return;
			next = new Preparation(this, automatic, force); preparation = next;
			if (!allowed(next)) { preparation = null; return; }
		}
		next.callback = () -> {
			try {
				synchronized (this) { if (!plugin.isEnabled() || !allowed(next)) { finishPreparation(next); return; } }

				var online = Bukkit.getOnlinePlayers().stream().map(p -> p.getUniqueId().toString()).toList();
				continueOnStorageWorker(next, manager, () -> prepareRecipients(next, online, manager));
			} catch (RuntimeException failure) { finishPreparation(next); }
		};

		submitPreparation(next);
	}

	/** One clock owns both the current attempt and queued requests, including declined admission. */
	private void ensureRecoveryPulse() {
		if (retry != null && !retry.isCancelled() && !retry.isDone()) return;
		try { retry = plugin.getTimer().scheduleWithFixedDelay(this::queueRecovery, 1, 1,
				java.util.concurrent.TimeUnit.SECONDS); }
		catch (RuntimeException rejected) { plugin.getLogger().warning("VoteParty recovery scheduler unavailable"); }
	}

	private void queueRecovery() {
		var manager = sharedManager();
		synchronized (this) {
			if (!plugin.isEnabled() || manager == null || recoveryQueued) return;
			recoveryQueued = true;
		}
		try { runOnStorageWorker(manager, () -> {
			try {
				Preparation next;
				synchronized (this) { next = preparation; }
				if (next != null) resumeStorageContinuation(next);
				synchronized (this) {
					drainPendingRequests(next == null); next = preparation;
					if (next != null && !next.started && (next.task == null || next.task.isCancelled())) submitPreparation(next);
					stopRecoveryIfIdle();
				}
			} finally { synchronized (this) { recoveryQueued = false; } }
		}); } catch (RuntimeException rejected) { synchronized (this) { recoveryQueued = false; } }
	}

	private void stopRecoveryIfIdle() {
		if (preparation == null && forcedRequests.isEmpty() && !automaticPending && retry != null) {
			retry.cancel(false); retry = null;
		}
	}

	private void continueOnStorageWorker(Preparation next,
			com.bencodez.advancedcore.api.user.usercache.UserDataManager manager, Runnable continuation) {
		synchronized (this) { if (preparation != next) return; next.workerContinuation = continuation; }
		try { runOnStorageWorker(manager, () -> resumeStorageContinuation(next)); }
		catch (RuntimeException rejected) { /* The same attempt and continuation remain owned by its pulse. */ }
	}

	private void resumeStorageContinuation(Preparation next) {
		Runnable continuation;
		synchronized (this) {
			if (preparation != next) return;
			continuation = next.workerContinuation; next.workerContinuation = null;
		}
		if (continuation != null) continuation.run();
	}

	private void requestSuffixCheck(boolean force) {
		if (!automaticPending) { automaticPending = true; automaticForce = force; }
	}

	private synchronized void submitPreparation(Preparation next) {
		if (preparation != next || next.started) return;
		long submission = ++next.submission;
		try {
			next.task = plugin.getBukkitScheduler().getFoliaLib().getImpl().runLater(() -> {
				synchronized (this) {
					if (preparation != next || next.started || next.submission != submission) return;
					next.started = true;
				}
				next.callback.run();
			}, 1L);
		} catch (RuntimeException rejected) { next.task = null; }
	}

	private synchronized void finishPreparation(Preparation next) {
		if (preparation != next) return;
		preparation = null;
		if (next.request != null && !next.committed) next.request.retryPending = true;
		int shift = (next.debited ? next.required : 0) + next.requiredDelta;
		for (Reminder reminder : next.reminders) {
			Reminder decided = reminder.shift(shift);
			if (shift > 0 && automaticPending && decided.needed() <= 0) automaticReminders.add(decided);
			else sendReminder(decided);
		}
		stopRecoveryIfIdle();
		var manager = sharedManager();
		if (manager != null && (!forcedRequests.isEmpty() || automaticPending) && (next.automatic || next.committed)) {
			try { runOnStorageWorker(manager, this::drainPendingRequests); }
			catch (RuntimeException rejected) { /* The existing pulse still owns the pending requests. */ }
		}
	}

	private synchronized void drainPendingRequests() { drainPendingRequests(false); }

	private synchronized void drainPendingRequests(boolean recovery) {
		if (preparation != null) return;
		if (!forcedRequests.isEmpty()) {
			ForcedRequest request = forcedRequests.peekFirst();
			if (!request.retryPending || recovery) startPreparation(false, request.force);
		} else if (automaticPending) {
			if (automaticEligible(getVotesRequired())) startPreparation(true, automaticForce);
			if (preparation != null || !automaticEligible(getVotesRequired())) {
				automaticPending = false;
				var reminders = List.copyOf(automaticReminders); automaticReminders.clear();
				if (preparation != null) preparation.reminders.addAll(reminders);
				else reminders.forEach(this::sendReminder);
			}
		}
		stopRecoveryIfIdle();
	}

	private void prepareRecipients(Preparation next, java.util.List<String> online,
			com.bencodez.advancedcore.api.user.usercache.UserDataManager manager) {
		try {
			synchronized (this) { if (!allowed(next)) { finishPreparation(next); return; } }
			if (next.automatic) {
				// VotePartyEvent is asynchronous, including on ordinary Bukkit servers.
				VotePartyEvent event = new VotePartyEvent(); Bukkit.getPluginManager().callEvent(event);
				if (event.isCancelled()) {
					synchronized (this) {
						if (allowed(next) && next.reset) {
							state.setTotalVotes(getTotalVotes() - next.required); next.debited = true;
							historicalVoters.addAll(contributions.subList(0, next.cut));
							contributions.subList(0, next.cut).clear();
							if (next.required > 0 && getTotalVotes() >= getVotesRequired()) requestSuffixCheck(next.force);
						}
						finishPreparation(next);
					}
					return;
				}
			}
			var ids = new java.util.LinkedHashSet<String>(next.all ? online : next.voters);
			if (next.onlineOnly) ids.retainAll(online);
			else if (next.all) ids.addAll(state.storedRecipients(next.owner));
			var recipients = new ArrayList<VotingPluginUser>();
			var future = new HashMap<String, Integer>();
			synchronized (this) {
				if (!allowed(next)) throw new IllegalStateException("VoteParty preparation invalidated");
				for (int i = next.cut; i < contributions.size(); i++) future.merge(contributions.get(i), 1, Math::addExact);
			}
			// Neither native/cache reads nor the query run under the party monitor.
			manager.withSharedNativeUserStorage(owner -> {
				if (owner != next.owner) throw new IllegalStateException("VoteParty preparation owner changed");
				for (String id : ids) {
					var uuid = java.util.UUID.fromString(id);
					if (manager.getPublishedCache(uuid) == null) manager.cacheUser(uuid, null);
					if (manager.getPublishedCache(uuid) == null) throw new IllegalStateException("VoteParty recipient data unavailable");
					VotingPluginUser user = plugin.getVotingPluginUserManager().getVotingPluginUser(uuid, true);
					user.userDataFetechMode(com.bencodez.advancedcore.api.user.UserDataFetchMode.DEFAULT);
					if (next.minimum <= 0 || user.getVotePartyVotes() - future.getOrDefault(id, 0) >= next.minimum)
						recipients.add(user);
				}
				return null;
			});
			var effects = rewardHandler.captureEffects(next.configuration);
			manager.runStorageMaintenance(() -> {
				// Maintenance retired the earlier snapshots; finish ALL detached loads before consuming the party.
				var prepared = new java.util.LinkedHashMap<String, VotingPluginUser>();
				for (VotingPluginUser user : recipients) prepared.put(user.getUUID(), user);
				for (String id : future.keySet()) prepared.computeIfAbsent(id, value ->
						plugin.getVotingPluginUserManager().getVotingPluginUser(java.util.UUID.fromString(value), true));
				for (VotingPluginUser user : prepared.values()) {
					var uuid = user.getJavaUUID();
					if (manager.getPublishedCache(uuid) == null) manager.cacheUser(uuid, null);
					if (manager.getPublishedCache(uuid) == null) throw new IllegalStateException("VoteParty recipient data unavailable");
					user.userDataFetechMode(com.bencodez.advancedcore.api.user.UserDataFetchMode.DEFAULT);
				}
				synchronized (this) {
					if (!allowed(next)) throw new IllegalStateException("VoteParty preparation invalidated");
					int extra = next.automatic && next.increase > 0
							? Math.addExact(plugin.getServerData().getVotePartyExtraRequired(), next.increase) : 0;
					if (next.automatic && next.reset) {
						state.setTotalVotes(getTotalVotes() - next.required); next.debited = true;
					}
					contributions.subList(0, next.cut).clear(); historicalVoters = new ArrayList<>();
					state.setVotedUsers(new ArrayList<>(new java.util.LinkedHashSet<>(contributions)));
					if (next.automatic) {
						if (next.increase > 0) {
							plugin.getServerData().setVotePartyExtraRequired(extra);
							next.requiredDelta = getVotesRequired() - next.required;
						}
						plugin.getServerData().updateLastVoteParty();
						if (plugin.getSpecialRewardsConfig().isVotePartyOnlyOncePerWeek()) plugin.getServerData().updateLastVotePartyWeek();
					}
					next.committed = true;
					if (!next.automatic) forcedRequests.removeFirst();
				}
				state.resetUserCounts();
				for (var entry : prepared.entrySet()) entry.getValue().setVotePartyVotes(future.getOrDefault(entry.getKey(), 0));
			});

			synchronized (this) {
				next.callback = () -> {
					try { rewardHandler.givePreparedRewards(recipients, next.force, next.firstToday, next.onlineOnly, effects); }
					finally {
						synchronized (this) {
							if (next.automatic && next.reset && next.required > 0) {
								requestSuffixCheck(next.force);
							}
							finishPreparation(next);
						}
					}
				};
				next.started = false; next.task = null;
				submitPreparation(next);
			}
		} catch (RuntimeException failure) {
			finishPreparation(next);
			plugin.getLogger().warning("VoteParty recipient preparation failed: " + failure.getClass().getSimpleName());
		}
	}

}
