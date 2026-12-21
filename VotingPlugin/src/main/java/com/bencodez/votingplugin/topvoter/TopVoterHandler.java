package com.bencodez.votingplugin.topvoter;

import java.io.File;
import java.time.LocalDateTime;
import java.time.Month;
import java.time.YearMonth;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedList;
import java.util.List;
import java.util.Map.Entry;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

import org.bukkit.Bukkit;
import org.bukkit.OfflinePlayer;
import org.bukkit.event.EventHandler;
import org.bukkit.event.EventPriority;
import org.bukkit.event.Listener;

import com.bencodez.advancedcore.api.time.TimeChangeTransition;
import com.bencodez.advancedcore.api.time.TimeType;
import com.bencodez.advancedcore.api.time.events.DateChangedEvent;
import com.bencodez.advancedcore.api.time.events.DayChangeEvent;
import com.bencodez.advancedcore.api.time.events.MonthChangeEvent;
import com.bencodez.advancedcore.api.time.events.PreDateChangedEvent;
import com.bencodez.advancedcore.api.time.events.WeekChangeEvent;
import com.bencodez.advancedcore.api.user.UserDataFetchMode;
import com.bencodez.advancedcore.api.user.UserStorage;
import com.bencodez.simpleapi.array.ArrayUtils;
import com.bencodez.simpleapi.file.YMLFileHandler;
import com.bencodez.simpleapi.messages.MessageAPI;
import com.bencodez.simpleapi.sql.Column;
import com.bencodez.simpleapi.sql.DataType;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.user.VotingPluginUser;
import com.bencodez.votingplugin.voteshop.service.VoteShopPurchaseService;

/**
 * Handles top voter rankings and statistics.
 */
public class TopVoterHandler implements Listener {

	private VotingPluginMain plugin;
	private final TopVoterLoader loader;
	private final SharedPeriodReset sharedReset = new SharedPeriodReset();

	/**
	 * Constructs a new top voter handler.
	 * @param plugin the plugin instance
	 */
	public TopVoterHandler(VotingPluginMain plugin) {
		this.plugin = plugin;
		this.loader = new TopVoterLoader(plugin);
	}

	/**
	 * Checks if bungee should handle resets.
	 * @return true if bungee handles resets
	 */
	public boolean bungeeHandleResets() {
		if (plugin.getBungeeSettings().isUseBungeecoord()) {
			if (plugin.getBungeeSettings().isGloblalDataEnabled()) {
				return true;
			}
		}

		return false;
	}

	/**
	 * Gets monthly top voters at a specific time.
	 * @param atTime the time to check
	 * @return map of top voters and their vote counts
	 */
	public LinkedHashMap<TopVoterPlayer, Integer> getMonthlyTopVotersAtTime(LocalDateTime atTime) {
		return loader.getMonthlyTopVotersAtTime(atTime);
	}


	/**
	 * Gets the top voter blacklist.
	 * @return list of blacklisted players
	 */
	public ArrayList<String> getTopVoterBlackList() {
		return plugin.getConfigFile().getBlackList();
	}

	/**
	 * Gets top voters for a specific month.
	 * @param month the year-month to check
	 * @param cols player data columns
	 * @return map of top voters and their vote counts
	 */
	public LinkedHashMap<TopVoterPlayer, Integer> getTopVotersOfMonth(YearMonth month,
			HashMap<UUID, ArrayList<Column>> cols) {
		return loader.getTopVotersOfMonth(month, cols);
	}


	/**
	 * Top voters weekly.
	 *
	 * @return the string[]
	 */

	/**
	 * Gets weekly top voters as formatted strings.
	 * @return array of formatted top voter lines
	 */
	public String[] getTopVotersWeekly() {
		ArrayList<String> msg = new ArrayList<>();
		var board = plugin.getTopVoterDisplay(TopVoter.Weekly);
		ArrayList<TopVoterPlayer> users = new ArrayList<>(board.keySet());
		for (int i = 0; i < users.size(); i++) {
			String line = plugin.getConfigFile().getFormatCommandsVoteTopLine().replace("%num%", "" + (i + 1))
					.replace("%player%", users.get(i).getPlayerName())
					.replace("%votes%", "" + board.get(users.get(i)));
			msg.add(line);
		}
		msg = ArrayUtils.colorize(msg);
		return ArrayUtils.convert(msg);
	}

	private HashMap<Integer, String> handlePlaces(Set<String> places) {
		return TopVoterRanking.mapAwardPlaces(places);
	}


	/**
	 * Loads last month's top voter data.
	 */
	public void loadLastMonth() {
		loader.loadLastMonth();
	}


	/**
	 * Loads previous month top voters for all configured months.
	 */
	public void loadPreviousMonthTopVoters() {
		loader.loadPreviousMonthTopVoters();
	}


	/**
	 * Handles date change events.
	 *
	 * @param event date changed event
	 */
	@EventHandler(priority = EventPriority.NORMAL, ignoreCancelled = true)
	public void onDateChanged(DateChangedEvent event) {
		if (event.getTransition() != null
				&& !plugin.getConfigFile().isAutomaticTimeChangeEnabled(event.getTimeType())) {
			return;
		}
		plugin.setUpdate(true);
		plugin.update();
		if (event.getTimeType().equals(TimeType.MONTH)) {
			loadLastMonth();
		}
		if (plugin.getStorageType().equals(UserStorage.MYSQL)) {
			plugin.getMysql().clearCacheBasic();
		}
	}

	/**
	 * Handles day change events.
	 * @param event the day change event
	 */
	@EventHandler(priority = EventPriority.MONITOR, ignoreCancelled = true)
	public void onDayChange(DayChangeEvent event) {
		if (event.getTransition() != null
				&& !plugin.getConfigFile().isAutomaticTimeChangeEnabled(TimeType.DAY)) {
			return;
		}
		synchronized (VotingPluginMain.plugin) {
			if (resumeReset(TopVoter.Daily, event.getTransition())) return;
			long startTime = System.currentTimeMillis();
			if (plugin.getConfigFile().isStoreTopVotersDaily()) {
				plugin.getLogger().info("Saving TopVoters Daily");
				storeTopVoters(TopVoter.Daily);
			}

			archiveUnlessShared(TopVoter.Daily, event.getTransition());
			if (plugin.getConfigFile().isUseVoteStreaks() || plugin.getConfigFile().isUseHighestTotals()) {
				plugin.getUserManager().forEachUserKeys((uuid, columns) -> {
					VotingPluginUser user = plugin.getVotingPluginUserManager().getVotingPluginUser(uuid, false);
					user.userDataFetechMode(UserDataFetchMode.TEMP_ONLY);
					user.updateTempCacheWithColumns(columns);

					if (plugin.getConfigFile().isUseVoteStreaks()) {
						if (!user.voteStreakUpdatedToday(LocalDateTime.now().minusDays(1))) {
							if (user.getDayVoteStreak() != 0) {
								user.setDayVoteStreak(0);
							}
						}
					}

					if (plugin.getConfigFile().isUseHighestTotals()) {
						if (user.getHighestDailyTotal() < user.getTotal(TopVoter.Daily)) {
							user.setHighestDailyTotal(user.getTotal(TopVoter.Daily));
						}
					}
					user.clearTempCache();
				}, (count) -> {
					// finished
				});
			}

			try {
				if (plugin.getSpecialRewardsConfig().isEnableDailyRewards()) {
					HashMap<Integer, String> places = handlePlaces(
							plugin.getSpecialRewardsConfig().getDailyPossibleRewardPlaces());
					int i = 0;
					int lastTotal = -1;
					@SuppressWarnings("unchecked")
					LinkedHashMap<TopVoterPlayer, Integer> clone = (LinkedHashMap<TopVoterPlayer, Integer>) plugin
							.getTopVoter(TopVoter.Daily).clone();
					for (Entry<TopVoterPlayer, Integer> entry : clone.entrySet()) {
						if (plugin.getConfigFile().isTopVoterAwardsTies()) {
							if (entry.getValue().intValue() != lastTotal) {
								i++;
							}
						} else {
							i++;
						}
						if (places.containsKey(i)) {
							VotingPluginUser user = entry.getKey().getUser();
							user.userDataFetechMode(UserDataFetchMode.TEMP_ONLY);
							if (!plugin.getConfigFile().isTopVoterIgnorePermission() || !user.isTopVoterIgnore()) {
								user.giveDailyTopVoterAward(i, places.get(i));
								plugin.getLogger().info(
										"Giving daily top voter reward " + i + " to " + entry.getKey().getPlayerName());
							}
						}
						lastTotal = entry.getValue().intValue();
					}
				}
			} catch (Exception e) {
				e.printStackTrace();
			}

			for (String shopIdent : plugin.getShopFile().getShopIdentifiers()) {
				if (plugin.getShopFile().getVoteShopResetDaily(shopIdent)) {
					resetVoteShopLimit(shopIdent,
							VoteShopPurchaseService.currentLimitGenerationId(plugin, shopIdent));
				}
			}

			// give time for other servers to catch up
			if (!plugin.getTopVoterHandler().bungeeHandleResets() && plugin.getBungeeSettings().isUseBungeecoord()) {
				plugin.debug("Delaying time change 10 seconds for other servers to catchup");
				try {
					Thread.sleep(10000);
				} catch (InterruptedException e) {
					e.printStackTrace();
				}
			}
			if (!bungeeHandleResets()) {
				resetPeriod(TopVoter.Daily, event.getTransition());
			}

			if (plugin.getStorageType().equals(UserStorage.MYSQL)) {
				plugin.getMysql().clearCacheBasic();
			}

			long now = ((System.currentTimeMillis() - startTime) / 1000);
			plugin.getLogger().info("Finished processing day change, took " + now + " seconds");
		}
	}

	/**
	 * Handles month change events.
	 * @param event the month change event
	 */
	@EventHandler(priority = EventPriority.MONITOR, ignoreCancelled = true)
	public void onMonthChange(MonthChangeEvent event) {
		if (event.getTransition() != null
				&& !plugin.getConfigFile().isAutomaticTimeChangeEnabled(TimeType.MONTH)) {
			return;
		}
		long startTime = System.currentTimeMillis();
		synchronized (VotingPluginMain.plugin) {
			if (resumeReset(TopVoter.Monthly, event.getTransition())) return;
			plugin.getLogger().info("Saving TopVoters Monthly");
			storeTopVoters(TopVoter.Monthly);
			if (!bungeeHandleResets()) {
				archiveUnlessShared(TopVoter.Monthly, event.getTransition());
			}
			LocalDateTime lastMonthTime = plugin.getTimeChecker().getTime().minusMonths(1);
			if (plugin.getConfigFile().isUseHighestTotals() || plugin.getConfigFile().isUseVoteStreaks()) {
				plugin.getUserManager().forEachUserKeys((uuid, columns) -> {
					VotingPluginUser user = plugin.getVotingPluginUserManager().getVotingPluginUser(uuid, false);
					user.userDataFetechMode(UserDataFetchMode.TEMP_ONLY);
					user.updateTempCacheWithColumns(columns);

					if (plugin.getConfigFile().isUseVoteStreaks()) {
						if (user.getTotal(TopVoter.Monthly, lastMonthTime) == 0 && user.getMonthVoteStreak() != 0) {
							user.setMonthVoteStreak(0);
						} else {
							if (!plugin.getSpecialRewardsConfig().isVoteStreakRequirementUsePercentage()
									|| user.hasPercentageTotal(TopVoter.Monthly,
											plugin.getSpecialRewardsConfig().getVoteStreakRequirementMonth(),
											lastMonthTime)) {
								user.addMonthVoteStreak();
								plugin.getSpecialRewards().checkVoteStreak(null, user, "Month",
										plugin.getBungeeSettings().isUseBungeecoord());
							}
						}
					}

					// using new system
					// user.setLastMonthTotal(user.getTotal(TopVoter.Monthly));

					if (plugin.getConfigFile().isUseHighestTotals()) {
						if (user.getHighestMonthlyTotal() < user.getTotal(TopVoter.Monthly, lastMonthTime)) {
							user.setHighestMonthlyTotal(user.getTotal(TopVoter.Monthly, lastMonthTime));
						}
					}
					user.clearTempCache();
				}, (count) -> {
					// finished
				});

			}

			try {
				if (plugin.getSpecialRewardsConfig().isEnableMonthlyAwards()) {
					HashMap<Integer, String> places = handlePlaces(
							plugin.getSpecialRewardsConfig().getMonthlyPossibleRewardPlaces());
					int i = 0;
					int lastTotal = -1;

					LinkedHashMap<TopVoterPlayer, Integer> topVoters = null;
					if (plugin.getConfigFile().isUseMonthDateTotalsAsPrimaryTotal()) {
						topVoters = getMonthlyTopVotersAtTime(lastMonthTime);
					} else {
						@SuppressWarnings("unchecked")
						LinkedHashMap<TopVoterPlayer, Integer> clone = (LinkedHashMap<TopVoterPlayer, Integer>) plugin
								.getTopVoter(TopVoter.Monthly).clone();
						topVoters = clone;
					}

					for (Entry<TopVoterPlayer, Integer> entry : topVoters.entrySet()) {
						if (plugin.getConfigFile().isTopVoterAwardsTies()) {
							if (entry.getValue().intValue() != lastTotal) {
								i++;
							}
						} else {
							i++;
						}

						if (places.containsKey(i)) {
							VotingPluginUser user = entry.getKey().getUser();
							user.userDataFetechMode(UserDataFetchMode.TEMP_ONLY);
							if (!plugin.getConfigFile().isTopVoterIgnorePermission() || !user.isTopVoterIgnore()) {
								user.giveMonthlyTopVoterAward(i, places.get(i));
								plugin.getLogger().info("Giving Monthly top voter reward " + i + " to "
										+ entry.getKey().getPlayerName());
							}
						}
						lastTotal = entry.getValue().intValue();
					}

				}
			} catch (Exception e) {
				e.printStackTrace();
			}

			for (String shopIdent : plugin.getShopFile().getShopIdentifiers()) {
				if (plugin.getShopFile().getVoteShopResetMonthly(shopIdent)) {
					resetVoteShopLimit(shopIdent,
							VoteShopPurchaseService.currentLimitGenerationId(plugin, shopIdent));
				}
			}

			// give time for other servers to catch up
			if (!bungeeHandleResets() && plugin.getBungeeSettings().isUseBungeecoord()) {
				plugin.debug("Delaying time change 10 seconds for other servers to catchup");
				try {
					Thread.sleep(10000);
				} catch (InterruptedException e) {
					e.printStackTrace();
				}
			}
			if (!bungeeHandleResets()) {
				resetPeriod(TopVoter.Monthly, event.getTransition());
			}

			if (plugin.getStorageType().equals(UserStorage.MYSQL)) {
				plugin.getMysql().clearCacheBasic();
			}
			long now = ((System.currentTimeMillis() - startTime) / 1000);
			plugin.getLogger().info("Finished processing day change, took " + now + " seconds");
		}
	}

	/**
	 * Handles pre-date change events.
	 * @param event the pre-date changed event
	 */
	@EventHandler(priority = EventPriority.NORMAL, ignoreCancelled = true)
	public void onPreDateChanged(PreDateChangedEvent event) {
		if (event.getTimeType().equals(TimeType.DAY)) {
			plugin.getBannedPlayers().clear();
			for (OfflinePlayer p : Bukkit.getBannedPlayers()) {
				plugin.getBannedPlayers().add(p.getUniqueId().toString());
			}
		}
		if (event.getTransition() != null
				&& !plugin.getConfigFile().isAutomaticTimeChangeEnabled(event.getTimeType())) {
			return;
		}
		plugin.setUpdate(true);
		plugin.update();
	}

	/**
	 * Handles week change events.
	 *
	 * @param event week change event
	 */
	@EventHandler(priority = EventPriority.MONITOR, ignoreCancelled = true)
	public void onWeekChange(WeekChangeEvent event) {
		if (event.getTransition() != null
				&& !plugin.getConfigFile().isAutomaticTimeChangeEnabled(TimeType.WEEK)) {
			return;
		}
		long startTime = System.currentTimeMillis();
		synchronized (VotingPluginMain.plugin) {
			if (resumeReset(TopVoter.Weekly, event.getTransition())) return;
			if (plugin.getConfigFile().isStoreTopVotersWeekly()) {
				plugin.getLogger().info("Saving TopVoters Weekly");
				storeTopVoters(TopVoter.Weekly);
			}

			archiveUnlessShared(TopVoter.Weekly, event.getTransition());
			if (plugin.getConfigFile().isUseVoteStreaks() || plugin.getConfigFile().isUseHighestTotals()) {
				plugin.getUserManager().forEachUserKeys((uuid, columns) -> {
					VotingPluginUser user = plugin.getVotingPluginUserManager().getVotingPluginUser(uuid, false);
					user.userDataFetechMode(UserDataFetchMode.TEMP_ONLY);
					user.updateTempCacheWithColumns(columns);

					if (plugin.getConfigFile().isUseVoteStreaks()) {
						if (user.getTotal(TopVoter.Weekly) == 0 && user.getWeekVoteStreak() != 0) {
							user.setWeekVoteStreak(0);
						} else {
							if (!plugin.getSpecialRewardsConfig().isVoteStreakRequirementUsePercentage()
									|| user.hasPercentageTotal(TopVoter.Weekly,
											plugin.getSpecialRewardsConfig().getVoteStreakRequirementWeek(), null)) {
								user.addWeekVoteStreak();
								plugin.getSpecialRewards().checkVoteStreak(null, user, "Week",
										plugin.getBungeeSettings().isUseBungeecoord());
							}
						}
					}

					if (plugin.getConfigFile().isUseHighestTotals()) {
						if (user.getHighestWeeklyTotal() < user.getTotal(TopVoter.Weekly)) {
							user.setHighestWeeklyTotal(user.getTotal(TopVoter.Weekly));
						}
					}
					user.clearTempCache();
				}, (count) -> {
					// finished
				});
			}

			try {
				if (plugin.getSpecialRewardsConfig().isEnableWeeklyAwards()) {
					HashMap<Integer, String> places = handlePlaces(
							plugin.getSpecialRewardsConfig().getWeeklyPossibleRewardPlaces());
					int i = 0;
					int lastTotal = -1;
					@SuppressWarnings("unchecked")
					LinkedHashMap<TopVoterPlayer, Integer> clone = (LinkedHashMap<TopVoterPlayer, Integer>) plugin
							.getTopVoter(TopVoter.Weekly).clone();
					for (Entry<TopVoterPlayer, Integer> entry : clone.entrySet()) {
						if (plugin.getConfigFile().isTopVoterAwardsTies()) {
							if (entry.getValue().intValue() != lastTotal) {
								i++;
							}
						} else {
							i++;
						}
						if (places.containsKey(i)) {
							VotingPluginUser user = entry.getKey().getUser();
							user.userDataFetechMode(UserDataFetchMode.TEMP_ONLY);
							if (!plugin.getConfigFile().isTopVoterIgnorePermission() || !user.isTopVoterIgnore()) {
								user.giveWeeklyTopVoterAward(i, places.get(i));
								plugin.getLogger().info("Giving weekly top voter reward " + i + " to "
										+ entry.getKey().getPlayerName());
							}
						}
						lastTotal = entry.getValue().intValue();
					}
				}
			} catch (Exception e) {
				e.printStackTrace();
			}

			for (String shopIdent : plugin.getShopFile().getShopIdentifiers()) {
				if (plugin.getShopFile().getVoteShopResetWeekly(shopIdent)) {
					resetVoteShopLimit(shopIdent,
							VoteShopPurchaseService.currentLimitGenerationId(plugin, shopIdent));
				}
			}

			// give time for other servers to catch up
			if (!plugin.getTopVoterHandler().bungeeHandleResets() && plugin.getBungeeSettings().isUseBungeecoord()) {
				plugin.debug("Delaying time change 10 seconds for other servers to catchup");
				try {
					Thread.sleep(10000);
				} catch (InterruptedException e) {
					e.printStackTrace();
				}
			}
			if (!bungeeHandleResets()) {
				resetPeriod(TopVoter.Weekly, event.getTransition());
			}

			if (plugin.getStorageType().equals(UserStorage.MYSQL)) {
				plugin.getMysql().clearCacheBasic();
			}

			long now = ((System.currentTimeMillis() - startTime) / 1000);
			plugin.getLogger().info("Finished processing day change, took " + now + " seconds");
		}
	}

	/**
	 * Registers this handler as a listener.
	 */
	public void register() {
		plugin.getServer().getPluginManager().registerEvents(this, plugin);
	}

	private boolean sharedLocalReset(TimeChangeTransition transition) {
		return transition != null && plugin.getStorageType() == UserStorage.MYSQL
				&& plugin.getBungeeSettings().isUseBungeecoord() && !bungeeHandleResets();
	}

	private boolean resumeReset(TopVoter period, TimeChangeTransition transition) {
		if (!sharedLocalReset(transition)
				|| !sharedReset.completedLocally(plugin.getDataFolder().toPath(), period, transition)) return false;
		plugin.getLogger().info("Resuming shared reset without replaying local rewards: " + period);
		resetPeriod(period, transition);
		plugin.getMysql().clearCacheBasic();
		return true;
	}

	private void archiveUnlessShared(TopVoter period, TimeChangeTransition transition) {
		if (!sharedLocalReset(transition)) {
			plugin.getUserManager().copyColumnData(period.getColumnName(), period.getLastColumnName());
		}
	}

	private void resetPeriod(TopVoter period, TimeChangeTransition transition) {
		if (sharedLocalReset(transition)) {
			sharedReset.apply(plugin.getMysql(), plugin.getDataFolder().toPath(), period, transition);
		} else {
			resetTotals(period);
		}
	}

	/**
	 * Resets vote totals for a specific period.
	 * @param topVoter the top voter period to reset
	 */
	public void resetTotals(TopVoter topVoter) {
		plugin.getUserManager().removeAllKeyValues(topVoter.getColumnName(), DataType.INTEGER);
	}

	/**
	 * Resets vote shop limits for a specific shop.
	 * @param shopIdent the shop identifier
	 */
	public void resetVoteShopLimit(String shopIdent) {
		resetVoteShopLimit(shopIdent, null);
	}

	private void resetVoteShopLimit(String shopIdent, String resetGeneration) {
		String limitColumn = "VoteShopLimit" + shopIdent;
		if (UserStorage.MYSQL.equals(plugin.getStorageType()) && !plugin.getBungeeSettings().isPerServerPoints()) {
			if (resetGeneration == null) VoteShopPurchaseService.resetSharedMysqlLimit(plugin, limitColumn);
			else VoteShopPurchaseService.resetSharedMysqlLimit(plugin, limitColumn, resetGeneration);
			return;
		}
		if (UserStorage.MYSQL.equals(plugin.getStorageType())) {
			// The limit column is still shared with backends that have not switched to
			// per-server points.  Its wipe and epoch advance must therefore use the
			// journal's one transaction; doing the UserManager wipe after advancing the
			// epoch can erase a new-epoch reservation.
			VoteShopPurchaseService.resetMysqlLimitWithPurchaseFence(plugin, limitColumn,
					resetGeneration == null ? UUID.randomUUID().toString() : resetGeneration);
			return;
		}
		plugin.getUserManager().removeAllKeyValues(limitColumn, DataType.INTEGER);
	}

	/**
	 * Sorts top voters by their vote counts.
	 * @param map the map to sort
	 * @param order true for ascending order, false for descending
	 * @return sorted map of top voters
	 */
	public LinkedHashMap<TopVoterPlayer, Integer> sortByValues(LinkedHashMap<TopVoterPlayer, Integer> map,
			final boolean order) {
		return TopVoterRanking.sortByValues(map, order);
	}


	/**
	 * Stores top voter data to file.
	 * @param top the top voter period to store
	 */
	public void storeTopVoters(TopVoter top) {
		LocalDateTime time = LocalDateTime.now().minusDays(1);
		String month = time.getMonth().toString();
		int year = time.getYear();
		int week = time.getDayOfYear();
		int day = time.getDayOfMonth();
		String fileName = "TopVoter" + File.separator + top.toString() + File.separator + year + "_" + month;

		if (top.equals(TopVoter.Daily)) {
			fileName += "_" + day;
		} else if (top.equals(TopVoter.Weekly)) {
			fileName += "_" + week;
		}
		fileName += "_" + System.currentTimeMillis() + ".yml";

		YMLFileHandler file = new YMLFileHandler(plugin, new File(plugin.getDataFolder(), fileName));
		file.setup();
		file.header("Saving top voters for " + top.toString() + ", file also contains other top voter info as backup");
		for (TopVoter cTop : TopVoter.values()) {
			ArrayList<String> topVoters = new ArrayList<>();
			int cTotal = 0;
			try {
				ArrayList<Integer> nums = plugin.getUserManager().getNumbersInColumn(cTop.getColumnName());
				for (Integer num : nums) {
					cTotal += num.intValue();
				}
				topVoters.add("Combined total: " + cTotal);
			} catch (Exception e) {
				e.printStackTrace();
			}
			if (plugin.getTopVoter().containsKey(cTop)) {

				int count = 1;
				for (Entry<TopVoterPlayer, Integer> entry : plugin.getTopVoter(cTop).entrySet()) {
					topVoters.add(count + ": " + entry.getKey().getPlayerName() + ": " + entry.getValue());
					count++;
				}
				file.getData().set(cTop.toString(), topVoters);
			}
		}
		file.saveData();
	}

	/**
	 * Top voter all time
	 *
	 * @param page the page
	 * @return the string[]
	 */
	public String[] topVoterAllTime(int page) {
		page = Math.max(1, page);
		int pagesize = Math.max(1, plugin.getConfigFile().getFormatPageSize());
		ArrayList<String> msg = new ArrayList<>();
		ArrayList<String> topVoters = new ArrayList<>();
		int count = 1;
		for (Entry<TopVoterPlayer, Integer> entry : plugin.getTopVoterDisplay(TopVoter.AllTime).entrySet()) {
			String line = plugin.getConfigFile().getFormatCommandsVoteTopLine();
			line = line.replace("%num%", "" + count);
			line = line.replace("%player%", entry.getKey().getPlayerName());
			line = line.replace("%votes%", "" + entry.getValue());
			topVoters.add(line);
			count++;
		}

		int pageSize = (topVoters.size() / pagesize);
		if ((topVoters.size() % pagesize) != 0) {
			pageSize++;
		}

		String title = plugin.getConfigFile().getFormatCommandVoteTopTitle();
		title = title.replace("%page%", "" + page);
		title = title.replace("%maxpages%", "" + pageSize);
		title = title.replace("%Top%", plugin.getConfigFile().getFormatTopVoterAllTime());
		msg.add(MessageAPI.colorize(title));

		long start = (long) (page - 1) * pagesize;
		for (int i = (int) Math.min(start, topVoters.size()); i < topVoters.size() && i < start + pagesize; i++) {
			msg.add(topVoters.get(i));
		}

		msg = ArrayUtils.colorize(msg);
		return ArrayUtils.convert(msg);
	}

	/**
	 * Gets daily top voters with pagination.
	 * @param page the page number
	 * @return array of formatted top voter lines
	 */
	public String[] topVoterDaily(int page) {
		page = Math.max(1, page);
		int pagesize = Math.max(1, plugin.getConfigFile().getFormatPageSize());
		ArrayList<String> msg = new ArrayList<>();
		ArrayList<String> topVoters = new ArrayList<>();
		int count = 1;
		for (Entry<TopVoterPlayer, Integer> entry : plugin.getTopVoterDisplay(TopVoter.Daily).entrySet()) {
			String line = plugin.getConfigFile().getFormatCommandsVoteTopLine();
			line = line.replace("%num%", "" + count);
			line = line.replace("%player%", entry.getKey().getPlayerName());
			line = line.replace("%votes%", "" + entry.getValue());
			topVoters.add(line);
			count++;
		}

		int pageSize = (topVoters.size() / pagesize);
		if ((topVoters.size() % pagesize) != 0) {
			pageSize++;
		}

		String title = plugin.getConfigFile().getFormatCommandVoteTopTitle();
		title = title.replace("%page%", "" + page);
		title = title.replace("%maxpages%", "" + pageSize);
		title = title.replace("%Top%", plugin.getConfigFile().getFormatTopVoterDaily());
		msg.add(MessageAPI.colorize(title));

		long start = (long) (page - 1) * pagesize;
		for (int i = (int) Math.min(start, topVoters.size()); i < topVoters.size() && i < start + pagesize; i++) {
			msg.add(topVoters.get(i));
		}

		msg = ArrayUtils.colorize(msg);
		return ArrayUtils.convert(msg);
	}

	/**
	 * Gets monthly top voters with pagination.
	 * @param page the page number
	 * @return array of formatted top voter lines
	 */
	public String[] topVoterMonthly(int page) {
		page = Math.max(1, page);
		int pagesize = Math.max(1, plugin.getConfigFile().getFormatPageSize());
		ArrayList<String> msg = new ArrayList<>();
		ArrayList<String> topVoters = new ArrayList<>();
		int count = 1;
		for (Entry<TopVoterPlayer, Integer> entry : plugin.getTopVoterDisplay(TopVoter.Monthly).entrySet()) {
			String line = plugin.getConfigFile().getFormatCommandsVoteTopLine();
			line = line.replace("%num%", "" + count);
			line = line.replace("%player%", entry.getKey().getPlayerName());
			line = line.replace("%votes%", "" + entry.getValue());
			topVoters.add(line);
			count++;
		}

		int pageSize = (topVoters.size() / pagesize);
		if ((topVoters.size() % pagesize) != 0) {
			pageSize++;
		}

		String title = plugin.getConfigFile().getFormatCommandVoteTopTitle();
		title = title.replace("%page%", "" + page);
		title = title.replace("%maxpages%", "" + pageSize);
		title = title.replace("%Top%", plugin.getConfigFile().getFormatTopVoterMonthly());
		msg.add(MessageAPI.colorize(title));

		long start = (long) (page - 1) * pagesize;
		for (int i = (int) Math.min(start, topVoters.size()); i < topVoters.size() && i < start + pagesize; i++) {
			msg.add(topVoters.get(i));
		}

		msg = ArrayUtils.colorize(msg);
		return ArrayUtils.convert(msg);
	}

	/**
	 * Gets all-time top voters as formatted strings.
	 * @return array of formatted top voter lines
	 */
	public String[] topVotersAllTime() {
		ArrayList<String> msg = new ArrayList<>();
		List<Entry<TopVoterPlayer, Integer>> list = new LinkedList<>(plugin.getTopVoterDisplay(TopVoter.AllTime).entrySet());
		int i = 0;
		for (Entry<TopVoterPlayer, Integer> entry : list) {
			String line = "%num%: %player%, %votes%";
			line = line.replace("%num%", "" + (i + 1));
			try {
				line = line.replace("%player%", entry.getKey().getPlayerName());
			} catch (Exception ex) {
				VotingPluginMain.plugin.debug(ex);
			}
			line = line.replace("%votes%", "" + entry.getValue());

			msg.add(line);
			i++;
		}

		msg = ArrayUtils.colorize(msg);
		return ArrayUtils.convert(msg);
	}

	/**
	 * Gets daily top voters as formatted strings.
	 * @return array of formatted top voter lines
	 */
	public String[] topVotersDaily() {
		ArrayList<String> msg = new ArrayList<>();
		var board = plugin.getTopVoterDisplay(TopVoter.Daily);
		ArrayList<TopVoterPlayer> users = new ArrayList<>(board.keySet());
		for (int i = 0; i < users.size(); i++) {
			String line = "%num%: %player%, %votes%";
			line = line.replace("%num%", "" + (i + 1));
			try {
				line = line.replace("%player%", users.get(i).getPlayerName());
			} catch (Exception ex) {
				VotingPluginMain.plugin.debug(ex);
			}
			line = line.replace("%votes%", "" + board.get(users.get(i)));
			msg.add(line);
		}

		msg = ArrayUtils.colorize(msg);
		return ArrayUtils.convert(msg);
	}

	/**
	 * Gets monthly top voters as formatted strings.
	 * @return array of formatted top voter lines
	 */
	public String[] topVotersMonthly() {
		ArrayList<String> msg = new ArrayList<>();
		List<Entry<TopVoterPlayer, Integer>> list = new LinkedList<>(plugin.getTopVoterDisplay(TopVoter.Monthly).entrySet());
		int i = 0;
		for (Entry<TopVoterPlayer, Integer> entry : list) {
			String line = "%num%: %player%, %votes%";
			line = line.replace("%num%", "" + (i + 1));
			try {
				line = line.replace("%player%", entry.getKey().getPlayerName());
			} catch (Exception ex) {
				VotingPluginMain.plugin.debug(ex);
			}
			line = line.replace("%votes%", "" + entry.getValue());

			msg.add(line);
			i++;
		}

		msg = ArrayUtils.colorize(msg);
		return ArrayUtils.convert(msg);
	}

	/**
	 * Gets weekly top voters with pagination.
	 * @param page the page number
	 * @return array of formatted top voter lines
	 */
	public String[] topVoterWeekly(int page) {
		page = Math.max(1, page);
		int pagesize = Math.max(1, plugin.getConfigFile().getFormatPageSize());
		ArrayList<String> msg = new ArrayList<>();
		ArrayList<String> topVoters = new ArrayList<>();
		int count = 1;
		for (Entry<TopVoterPlayer, Integer> entry : plugin.getTopVoterDisplay(TopVoter.Weekly).entrySet()) {
			String line = plugin.getConfigFile().getFormatCommandsVoteTopLine();
			line = line.replace("%num%", "" + count);
			line = line.replace("%player%", entry.getKey().getPlayerName());
			line = line.replace("%votes%", "" + entry.getValue());
			topVoters.add(line);
			count++;
		}

		int pageSize = (topVoters.size() / pagesize);
		if ((topVoters.size() % pagesize) != 0) {
			pageSize++;
		}

		String title = plugin.getConfigFile().getFormatCommandVoteTopTitle();
		title = title.replace("%page%", "" + page);
		title = title.replace("%maxpages%", "" + pageSize);
		title = title.replace("%Top%", plugin.getConfigFile().getFormatTopVoterWeekly());
		msg.add(MessageAPI.colorize(title));

		long start = (long) (page - 1) * pagesize;
		for (int i = (int) Math.min(start, topVoters.size()); i < topVoters.size() && i < start + pagesize; i++) {
			msg.add(topVoters.get(i));
		}

		msg = ArrayUtils.colorize(msg);
		return ArrayUtils.convert(msg);
	}

	/**
	 * Updates top voter rankings for a specific period.
	 * @param tempTopVoter map of top voter periods to player rankings
	 */
	public synchronized void updateTopVoters(
			LinkedHashMap<TopVoter, LinkedHashMap<TopVoterPlayer, Integer>> tempTopVoter) {

		int limitSize = plugin.getConfigFile().getMaxiumNumberOfTopVotersToLoad();
		for (Entry<TopVoter, LinkedHashMap<TopVoterPlayer, Integer>> entry : tempTopVoter.entrySet()) {
			LinkedHashMap<TopVoterPlayer, Integer> map = entry.getValue();
			map = sortByValues(map, false);
			if (limitSize > 0) {
				ArrayList<TopVoterPlayer> listKeys = new ArrayList<>(map.keySet());
				if (listKeys.size() > limitSize) {
					for (int i = listKeys.size() - 1; i >= 0 && i >= limitSize; i--) {
						map.remove(listKeys.get(i));
					}
				}

			}
			tempTopVoter.put(entry.getKey(), map);
			plugin.setTopVoter(tempTopVoter);
			plugin.debug(entry.getKey().getName() + " TopVoter loaded, number of players " + map.size());

		}

		plugin.debug("Updated TopVoter");
	}
}
