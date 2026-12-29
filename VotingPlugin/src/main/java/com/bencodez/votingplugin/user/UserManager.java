package com.bencodez.votingplugin.user;

import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.UUID;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

import com.bencodez.votingplugin.placeholders.PlaceholderPlayerPresence.LiveIdentity;

import org.bukkit.OfflinePlayer;
import org.bukkit.entity.Player;

import com.bencodez.advancedcore.api.user.AdvancedCoreUser;
import com.bencodez.advancedcore.api.user.UserDataFetchMode;
import com.bencodez.advancedcore.api.user.UserStartup;
import com.bencodez.advancedcore.api.user.usercache.UserDataManager;
import com.bencodez.advancedcore.api.user.usercache.keys.UserDataKeyBoolean;
import com.bencodez.advancedcore.api.user.usercache.keys.UserDataKeyInt;
import com.bencodez.advancedcore.api.user.usercache.keys.UserDataKeyString;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.specialrewards.votemilestones.VoteMilestonesManager;
import com.bencodez.votingplugin.topvoter.TopVoter;

/**
 * Manages VotingPlugin user operations and data.
 */
public class UserManager {
	private VotingPluginMain plugin;
	private final Set<UUID> warnedOfflineUuidPlayers = ConcurrentHashMap.newKeySet();
	private boolean sharedPointTransferRecoveryScheduled;

	/**
	 * Constructs a new user manager.
	 * @param plugin the plugin instance
	 */
	public UserManager(VotingPluginMain plugin) {
		this.plugin = plugin;
	}

	/** Starts the durable shared-point transfer recovery exactly once per plugin lifecycle. */
	public synchronized void startSharedPointTransferRecovery() {
		if (sharedPointTransferRecoveryScheduled
				|| !SharedMysqlPointMutator.canRecoverSharedMysqlPointJournals(plugin)) return;
		try {
			SharedMysqlPointMutator.scheduleTransferRecovery(plugin);
			sharedPointTransferRecoveryScheduled = true;
		} catch (RuntimeException rejected) {
			// Shutdown can reject either the immediate recovery or its periodic task.
			// Leave the lifecycle guard open so a later reload can retry scheduling.
			plugin.debug(rejected);
		}
	}
	/**
	 * Adds caching keys to the user data manager.
	 */
	public void addCachingKeys() {
		UserDataManager manager = plugin.getUserManager().getDataManager();
		manager.addKey(new UserDataKeyBoolean("TopVoterIgnore"));
		manager.addKey(new UserDataKeyInt("VotePartyVotes"));
		manager.addKey(new UserDataKeyString("LastVotes"));
		manager.addKey(new UserDataKeyBoolean(getCoolDownCheckPath()));
		manager.addKey(new UserDataKeyString("OfflineVotes").setColumnType("MEDIUMTEXT"));
		// Register both recovery markers before SQL schema and cache publication.
		manager.addKey(new UserDataKeyString("OfflineVotesRewardPending").setColumnType("MEDIUMTEXT"));
		manager.addKey(new UserDataKeyString(OfflineVoteJournal.KEY).setColumnType("MEDIUMTEXT"));
		manager.addKey(new UserDataKeyBoolean("NameMCLikeRewardPending"));
		// Existing NameMC claim state must also be readable/writable in shared SQL.
		manager.addKey(new UserDataKeyBoolean("NameMCLikeRewardClaimed"));
		//manager.addKey(new UserDataKeyInt("MilestoneCount"));
		manager.addKey(new UserDataKeyInt("MonthTotal"));

		if (plugin.getConfigFile().isUseMonthDateTotalsAsPrimaryTotal()) {
			manager.addKey(new UserDataKeyInt(getMonthTotalsWithDatePath(LocalDateTime.now().minusMonths(1))));
			manager.addKey(new UserDataKeyInt(getMonthTotalsWithDatePath(LocalDateTime.now())));
			manager.addKey(new UserDataKeyInt(getMonthTotalsWithDatePath(LocalDateTime.now().plusMonths(1))));
			manager.addKey(new UserDataKeyInt(getMonthTotalsWithDatePath(LocalDateTime.now().plusMonths(2))));
		}

		manager.addKey(new UserDataKeyInt("AllTimeTotal"));
		manager.addKey(new UserDataKeyInt("DailyTotal"));
		manager.addKey(new UserDataKeyInt("WeeklyTotal"));
		manager.addKey(new UserDataKeyInt("Points"));
		manager.addKey(new UserDataKeyInt("DayVoteStreak"));
		manager.addKey(new UserDataKeyInt("BestDayVoteStreak"));
		manager.addKey(new UserDataKeyString("DayVoteStreakLastUpdate").setColumnType("MEDIUMTEXT"));
		manager.addKey(new UserDataKeyString(VoteMilestonesManager.getLIMITS_STORAGE_KEY()).setColumnType("LONGTEXT"));
		manager.addKey(new UserDataKeyBoolean("Reminded"));
		manager.addKey(new UserDataKeyBoolean("DisableBroadcast"));
		manager.addKey(new UserDataKeyInt("WeekVoteStreak"));
		manager.addKey(new UserDataKeyInt("BestWeekVoteStreak"));
		manager.addKey(new UserDataKeyInt("MonthVoteStreak"));
		manager.addKey(new UserDataKeyInt("HighestDailyTotal"));
		manager.addKey(new UserDataKeyInt("HighestMonthlyTotal"));
		manager.addKey(new UserDataKeyInt("HighestWeeklyTotal"));
		manager.addKey(new UserDataKeyInt("LastMonthTotal"));
		manager.addKey(new UserDataKeyInt("LastWeeklyTotal"));
		manager.addKey(new UserDataKeyInt("LastDailyTotal"));
		manager.addKey(new UserDataKeyInt("BestMonthVoteStreak"));
		manager.addKey(new UserDataKeyString(getCoolDownCheckSitePath()).setColumnType("LONGTEXT"));
		if (plugin.getOptions().isPerServerRewards()) {
			manager.addKey(new UserDataKeyString("OfflineRewards" + plugin.getOptions().getServer())
					.setColumnType("MEDIUMTEXT"));
		}
		if (plugin.getConfigFile().isExtraAllSitesCheck()) {
			manager.addKey(new UserDataKeyInt(getGottenAllSitesDayPath()));
		}
		manager.addKey(new UserDataKeyInt(getGottenAlmostAllSitesDayPath()));
		
		manager.addKey(new UserDataKeyString("VoteRemindersLast").setColumnType("BIGINT"));
		
		manager.addKey(new UserDataKeyString("VoteRemindersMap").setColumnType("LONGTEXT"));

	}

	/**
	 * Clear the offline-vote column only when no unresolved batch would be
	 * orphaned. Run on the ordered user-storage worker. Check every stored user
	 * before the bulk write, so a rejected clear leaves all queues untouched.
	 * Pending batches must be explicitly reconciled, never silently discarded.
	 */
	public void clearAllOfflineVotes() {
		clearAllOfflineVotes(false);
	}

	/**
	 * Explicit operator reconciliation for an exclusively owned user database.
	 * The flag asserts all other database-writing backends and vote ingress are
	 * stopped; it is not automatic topology detection or a distributed lock.
	 */
	public void clearAllOfflineVotes(boolean allBackendsQuiesced) {
		if (!allBackendsQuiesced && com.bencodez.advancedcore.api.user.UserStorage.MYSQL.equals(
				plugin.getUserManager().getDataManager().effectiveStorageType(plugin.getStorageType()))) {
			throw new IllegalStateException("Bulk offline-vote clearing is unavailable with MySQL: "
					+ "stop other database writers and vote ingress, then repeat the same console command within 30 seconds to confirm");
		}
		VotingPluginUser.beginOfflineVoteBulkClear();
		try {
			for (String storedUuid : getAllUUIDs()) {
				VotingPluginUser user = getVotingPluginUser(UUID.fromString(storedUuid), false);
				user.cache();
				if (user.isOfflineVoteRewardReplayActive() || !user.getPendingOfflineVoteRewardBatch().isEmpty()) {
					plugin.getLogger().warning("Offline vote clear refused: active or pending rewards for " + storedUuid
							+ "; use /av OfflineVoteRecovery first");
					throw new IllegalStateException("Offline rewards are active or pending for " + storedUuid
							+ "; use /av OfflineVoteRecovery before clearing offline votes");
				}
			}
			plugin.getUserManager().removeAllKeyValues("OfflineVotes", com.bencodez.simpleapi.sql.DataType.STRING);
		} finally {
			VotingPluginUser.endOfflineVoteBulkClear();
		}
	}

	/**
	 * Gets all user UUIDs.
	 * @return list of all UUIDs
	 */
	public ArrayList<String> getAllUUIDs() {
		return plugin.getUserManager().getAllUUIDs();
	}

	/**
	 * Gets the cooldown check path based on server configuration.
	 * @return the cooldown check path
	 */
	public String getCoolDownCheckPath() {
		if (plugin.getBungeeSettings().isUseBungeecoord()) {
			return "CoolDownCheck_" + plugin.getBungeeSettings().getServerNameStorage();
		}
		return "CoolDownCheck";
	}

	/**
	 * Gets the cooldown check site path based on server configuration.
	 * @return the cooldown check site path
	 */
	public String getCoolDownCheckSitePath() {
		if (plugin.getBungeeSettings().isUseBungeecoord()) {
			return "CoolDownCheck_" + plugin.getBungeeSettings().getServerNameStorage() + "_Sites";
		}
		return "CoolDownCheck" + "_Sites";
	}

	/**
	 * Gets the path for tracking when all sites were voted on.
	 * @return the all sites day path
	 */
	public String getGottenAllSitesDayPath() {
		if (plugin.getBungeeSettings().isUseBungeecoord()) {
			return "AllSitesLast_" + plugin.getBungeeSettings().getServerNameStorage();
		}
		return "AllSitesLast";
	}

	/**
	 * Gets the path for tracking when almost all sites were voted on.
	 * @return the almost all sites day path
	 */
	public String getGottenAlmostAllSitesDayPath() {
		if (plugin.getBungeeSettings().isUseBungeecoord()) {
			return "AlmostAllSitesLast_" + plugin.getBungeeSettings().getServerNameStorage();
		}
		return "AlmostAllSitesLast";
	}

	/**
	 * Gets the monthly totals path for the current time.
	 * @return the month totals path
	 */
	public String getMonthTotalsWithDatePath() {
		LocalDateTime cTime = plugin.getTimeChecker().getTime();
		return getMonthTotalsWithDatePath(cTime);
	}

	/**
	 * Gets the monthly totals path for a specific time.
	 * @param cTime the time to get the path for
	 * @return the month totals path
	 */
	public String getMonthTotalsWithDatePath(LocalDateTime cTime) {
		return "MonthTotal-" + cTime.getMonth().toString() + "-" + cTime.getYear();
	}

	/**
	 * Gets a VotingPluginUser from an AdvancedCoreUser.
	 * @param user the AdvancedCoreUser
	 * @return the VotingPluginUser
	 */
	public VotingPluginUser getVotingPluginUser(com.bencodez.advancedcore.api.user.AdvancedCoreUser user) {
		return new VotingPluginUser(plugin, user);
	}

	/**
	 * Gets a VotingPluginUser from an offline player.
	 * @param player the offline player
	 * @return the VotingPluginUser
	 */
	public VotingPluginUser getVotingPluginUser(OfflinePlayer player) {
		return getVotingPluginUser(player.getUniqueId(), player.getName());
	}

	/**
	 * Gets a VotingPluginUser from an online player.
	 * @param player the online player
	 * @return the VotingPluginUser
	 */
	public VotingPluginUser getVotingPluginUser(Player player) {
		return getVotingPluginUser(player.getUniqueId(), player.getName());
	}

	/**
	 * Gets a VotingPluginUser by player name.
	 * @param playerName the player name
	 * @return the VotingPluginUser
	 */
	@SuppressWarnings("deprecation")
	public VotingPluginUser getVotingPluginUser(String playerName) {
		return new VotingPluginUser(plugin, plugin.getUserManager().getProperName(playerName));
	}

	/**
	 * Gets a VotingPluginUser by UUID.
	 * @param uuid the player UUID
	 * @return the VotingPluginUser
	 * @deprecated UUID-only lookups can be ambiguous in offline mode because Minecraft
	 *             preserves name capitalization, while VotingPlugin derives its
	 *             offline UUID from the player name lowercased with Locale.ROOT.
	 *             Prefer {@link #getVotingPluginUser(UUID, String)} when both UUID
	 *             and player name are available; supplying the name allows the
	 *             existing offline UUID normalization. Use
	 *             {@link #getVotingPluginUser(Player)} for an online player,
	 *             {@link #getVotingPluginUser(OfflinePlayer)} when an offline
	 *             player object with a known name is available, or
	 *             {@link #getVotingPluginUser(String)} when only the name is known.
	 */
	@Deprecated
	@SuppressWarnings("deprecation")
	public VotingPluginUser getVotingPluginUser(UUID uuid) {
		LiveIdentity identity = offlineLiveIdentity(uuid);
		if (identity == null) return new VotingPluginUser(plugin, uuid);
		VotingPluginUser user = new VotingPluginUser(plugin, identity.storageUuid(), false);
		user.setPlayerName(identity.playerName());
		warnOfflineUuidCorrection(uuid, identity);
		return user;
	}

	/**
	 * Gets a VotingPluginUser by exact storage UUID with optional name loading.
	 * This overload preserves the supplied key for storage iteration, recovery
	 * and administrative operations, even when loadName is true.
	 * @param uuid the player UUID
	 * @param loadName whether to load the player name
	 * @return the VotingPluginUser
	 * @deprecated UUID-only lookups can be ambiguous in offline mode because Minecraft
	 *             preserves name capitalization, while VotingPlugin derives its
	 *             offline UUID from the player name lowercased with Locale.ROOT.
	 *             Prefer {@link #getVotingPluginUser(UUID, String)} when both UUID
	 *             and player name are available; supplying the name allows the
	 *             existing offline UUID normalization. Use
	 *             {@link #getVotingPluginUser(Player)} for an online player,
	 *             {@link #getVotingPluginUser(OfflinePlayer)} when an offline
	 *             player object with a known name is available, or
	 *             {@link #getVotingPluginUser(String)} when only the name is known.
	 *             Retain this overload when the exact stored UUID and explicit
	 *             name-loading behavior are required; name-aware alternatives
	 *             may normalize the supplied identity in offline mode.
	 */
	@Deprecated
	@SuppressWarnings("deprecation")
	public VotingPluginUser getVotingPluginUser(UUID uuid, boolean loadName) {
		return new VotingPluginUser(plugin, uuid, loadName);
	}

	/**
	 * Gets a VotingPluginUser by UUID and player name.
	 * @param uuid the player UUID
	 * @param playerName the player name
	 * @return the VotingPluginUser
	 */
	@SuppressWarnings("deprecation")
	public VotingPluginUser getVotingPluginUser(UUID uuid, String playerName) {
		return new VotingPluginUser(plugin, uuid, playerName);
	}

	/** Resolve only immutable live identity captured by the presence lifecycle. */
	private LiveIdentity offlineLiveIdentity(UUID uuid) {
		if (plugin.getOptions().isOnlineMode()) return null;
		var presence = plugin.getPlaceholderPlayerPresence();
		LiveIdentity identity = presence == null ? null : presence.liveIdentity(uuid);
		if (identity == null || identity.serverUuid() == null || identity.storageUuid() == null
				|| identity.playerName() == null || identity.playerName().isBlank()) return null;
		return identity;
	}

	private void warnOfflineUuidCorrection(UUID uuid, LiveIdentity identity) {
		if (!uuid.equals(identity.storageUuid()) && warnedOfflineUuidPlayers.add(identity.storageUuid())) {
			plugin.getLogger().warning("Offline UUID compatibility workaround used for " + identity.playerName()
					+ ". Server UUID: " + identity.serverUuid() + " -> VotingPlugin UUID: " + identity.storageUuid()
					+ ". Applied for third-party compatibility: a plugin may be using the server UUID instead of VotingPlugin's UUID.");
		}
	}

	/**
	 * Purges old players with no voting data.
	 */
	public void purgeOldPlayersNoData() {
		if (plugin.getOptions().isPurgeOldData() && plugin.getConfigFile().isPurgeNoDataOnStartup()) {
			plugin.addUserStartup(new UserStartup() {

				@Override
				public void onFinish() {
					plugin.debug("Finished no data purging");
				}

				@Override
				public void onStart() {

				}

				@Override
				public void onStartUp(AdvancedCoreUser acUser) {
					VotingPluginUser user = getVotingPluginUser(acUser);
					user.userDataFetechMode(UserDataFetchMode.NO_CACHE);
					int daysOld = plugin.getOptions().getPurgeMinimumDays();
					int days = user.getNumberOfDaysSinceLogin();
					if (days == -1) {
						// fix ones with no last online
						user.setLastOnline(System.currentTimeMillis());
					} else if (days > daysOld) {
						if (user.getTotal(TopVoter.AllTime) == 0 && user.getTotal(TopVoter.Monthly) == 0
								&& user.getTotal(TopVoter.Weekly) == 0 && user.getTotal(TopVoter.Daily) == 0) {
							plugin.debug("Removing " + user.getUUID() + " because of no data purge");
							user.remove();
						}
					}

				}
			});

		}

		plugin.getUserManager().getDataManager().clearCache();
	}

	/**
	 * Immediately purges old players with no voting data.
	 */
	public void purgeOldPlayersNowNoData() {
		plugin.getUserManager().forEachUserKeys((uuid, columns) -> {
			if (plugin.isEnabled()) {
				VotingPluginUser user = getVotingPluginUser(uuid, false);
				if (user != null) {
					user.userDataFetechMode(UserDataFetchMode.TEMP_ONLY);
					user.updateTempCacheWithColumns(columns);
					int daysOld = plugin.getOptions().getPurgeMinimumDays();
					int days = user.getNumberOfDaysSinceLogin();
					if (days == -1) {
						// fix ones with no last online
						user.setLastOnline(System.currentTimeMillis());
					} else if (days > daysOld) {
						if (user.getTotal(TopVoter.AllTime) == 0 && user.getTotal(TopVoter.Monthly) == 0
								&& user.getTotal(TopVoter.Weekly) == 0 && user.getTotal(TopVoter.Daily) == 0) {
							plugin.debug("Removing " + user.getUUID() + " because of no data purge");
							user.remove();
						}
					}

					user.clearTempCache();
					user = null;
				}
			}

		}, (count) -> {
			plugin.getUserManager().getDataManager().clearCache();
			plugin.setUpdate(true);
		});
	}
}
