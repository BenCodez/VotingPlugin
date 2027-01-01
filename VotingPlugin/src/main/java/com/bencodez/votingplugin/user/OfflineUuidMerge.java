package com.bencodez.votingplugin.user;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

import com.bencodez.simpleapi.sql.data.DataValue;
import com.bencodez.simpleapi.sql.data.DataValueInt;
import com.bencodez.simpleapi.sql.data.DataValueString;

/**
 * Combines the stored rows of one offline-mode player for /av MergeOfflineUUIDs.
 * The caller deletes the old rows afterwards, so every column that is not named
 * here is kept from the row with the latest vote, or from another row when that
 * one has no value.
 */
final class OfflineUuidMerge {
	private static final String LINE = "%line%";
	private static final String LAST_VOTES = "LastVotes";
	private static final String MILESTONE_LIMITS = "VoteMilestoneLimits";
	/**
	 * Identity, the queue of offline votes, which has its own writer, and the state
	 * of a finished reward batch, which belongs to its own row.
	 */
	private static final Set<String> NOT_COPIED = lower("uuid", "PlayerName", "OfflineVotes",
			"OfflineVotesRewardPending", OfflineVoteJournal.KEY);
	private static final Set<String> ADDED = lower("AllTimeTotal", "MonthTotal", "WeeklyTotal", "DailyTotal",
			"VotePartyVotes", "LastMonthTotal", "LastWeeklyTotal", "LastDailyTotal");
	private static final Set<String> HIGHEST = lower("DayVoteStreak", "WeekVoteStreak", "MonthVoteStreak",
			"BestDayVoteStreak", "BestWeekVoteStreak", "BestMonthVoteStreak", "HighestDailyTotal", "HighestWeeklyTotal",
			"HighestMonthlyTotal", "DayVoteStreakLastUpdate");
	private static final Set<String> JOINED = lower("UnClaimedChoices", "TimedRewards");
	private static final Set<String> EITHER = lower("NameMCLikeRewardClaimed", "NameMCLikeRewardPending",
			"TopVoterIgnore");

	private OfflineUuidMerge() {
	}

	/**
	 * @param rows the stored values of each row, as read from the storage
	 * @return the values of the one row that remains
	 */
	static HashMap<String, DataValue> merge(List<? extends Map<String, DataValue>> rows) {
		List<Map<String, DataValue>> ordered = new ArrayList<>(rows);
		ordered.sort((one, other) -> Long.compare(latestVote(other), latestVote(one)));

		Map<String, String> names = new LinkedHashMap<>();
		for (Map<String, DataValue> row : ordered) {
			for (String name : row.keySet()) {
				names.putIfAbsent(name.toLowerCase(Locale.ROOT), name);
			}
		}

		HashMap<String, DataValue> merged = new HashMap<>();
		for (Map.Entry<String, String> name : names.entrySet()) {
			if (NOT_COPIED.contains(name.getKey())) {
				continue;
			}
			List<DataValue> values = new ArrayList<>();
			for (Map<String, DataValue> row : ordered) {
				DataValue value = value(row, name.getValue());
				if (!text(value).isEmpty()) {
					values.add(value);
				}
			}
			if (!values.isEmpty()) {
				merged.put(name.getValue(), combine(name.getValue(), values));
			}
		}
		return merged;
	}

	/**
	 * With PerServerPoints the column is {@code <server>_Points}, see {@link VotingPluginUser#getPointsPath()}. Servers,
	 * streaks and shop items can have any name, so owed rewards, streaks and cooldowns can end like this too. Those are
	 * no numbers. Upper and lower case do not count, because a database keeps the name that a column got first.
	 */
	private static boolean isPoints(String column, List<DataValue> values) {
		String name = column.toLowerCase(Locale.ROOT);
		return name.equals("points") || name.endsWith("_points") && values.stream().allMatch(DataValue::isInt);
	}

	/**
	 * AllSitesLast_a_Points is the balance of a server "AllSitesLast_a", or the day of a server "a_Points". Only one of
	 * them may be added, so two different values cannot be merged.
	 */
	private static void requireClear(String column, String name, List<DataValue> values) {
		if ((name.startsWith("allsiteslast_") || name.startsWith("almostallsiteslast_"))
				&& values.stream().filter(value -> number(value) != 0).count() > 1) {
			throw new IllegalStateException("the column " + column
					+ " can be a balance or a day, because of the name of a server. Nothing was changed");
		}
	}

	private static DataValue combine(String column, List<DataValue> values) {
		String name = column.toLowerCase(Locale.ROOT);
		DataValue latest = values.get(0);
		if (values.size() == 1) {
			return latest;
		}
		boolean points = isPoints(column, values);
		if (points) {
			requireClear(column, name, values);
		}
		// VoteShopLimit<item> counts what the player has bought of a limited item.
		if (points || ADDED.contains(name) || name.startsWith("monthtotal-") || name.startsWith("voteshoplimit")) {
			long sum = 0;
			for (DataValue value : values) {
				sum += number(value);
			}
			return like(latest, sum);
		}
		if (HIGHEST.contains(name)) {
			long highest = Long.MIN_VALUE;
			for (DataValue value : values) {
				highest = Math.max(highest, number(value));
			}
			return like(latest, highest);
		}
		// Per-server rewards are in OfflineRewards<server>.
		if (JOINED.contains(name) || name.startsWith("offlinerewards")) {
			return new DataValueString(join(LINE, values));
		}
		if (EITHER.contains(name)) {
			for (DataValue value : values) {
				if (Boolean.parseBoolean(text(value))) {
					return value;
				}
			}
			return latest;
		}
		if (name.equalsIgnoreCase(LAST_VOTES)) {
			return new DataValueString(lastVotes(values));
		}
		if (name.equalsIgnoreCase(MILESTONE_LIMITS)) {
			return new DataValueString(milestoneLimits(values));
		}
		return latest;
	}

	/**
	 * The latest time of each milestone, "id|time;id|time". IDs stay escaped as they were stored. VoteMilestonesManager
	 * removes backslashes twice when it reads, so two stored IDs can be the same milestone.
	 */
	private static String milestoneLimits(List<DataValue> values) {
		Map<String, String> stored = new LinkedHashMap<>();
		Map<String, Long> latest = new LinkedHashMap<>();
		for (DataValue value : values) {
			for (String entry : text(value).split("(?<!\\\\);")) {
				int end = entry.lastIndexOf('|');
				if (end <= 0) {
					continue;
				}
				try {
					long time = Long.parseLong(entry.substring(end + 1));
					String id = unescape(unescape(entry.substring(0, end)));
					stored.putIfAbsent(id, entry.substring(0, end));
					latest.merge(id, time, Math::max);
				} catch (NumberFormatException damaged) {
					// The plugin cannot read such an entry either.
				}
			}
		}
		List<String> entries = new ArrayList<>();
		latest.forEach((id, time) -> entries.add(stored.get(id) + "|" + time));
		return String.join(";", entries);
	}

	private static String unescape(String text) {
		return text.replaceAll("\\\\(.?)", "$1");
	}

	/** The newest vote of each site. */
	private static String lastVotes(List<DataValue> values) {
		Map<String, Long> newest = new LinkedHashMap<>();
		for (DataValue value : values) {
			votes(text(value)).forEach((site, time) -> newest.merge(site, time, Math::max));
		}
		List<String> lines = new ArrayList<>();
		newest.forEach((site, time) -> lines.add(site + "//" + time));
		return String.join(LINE, lines);
	}

	private static Map<String, Long> votes(String stored) {
		Map<String, Long> votes = new LinkedHashMap<>();
		for (String line : stored.split(Pattern.quote(LINE))) {
			String[] parts = line.split("//");
			if (parts.length != 2) {
				continue;
			}
			try {
				votes.merge(parts[0], Long.parseLong(parts[1]), Math::max);
			} catch (NumberFormatException damaged) {
				// The plugin cannot read such a line either.
			}
		}
		return votes;
	}

	private static long latestVote(Map<String, DataValue> row) {
		return votes(text(value(row, LAST_VOTES))).values().stream().mapToLong(Long::longValue).max().orElse(0);
	}

	private static DataValue value(Map<String, DataValue> row, String name) {
		DataValue exact = row.get(name);
		if (exact != null) {
			return exact;
		}
		for (Map.Entry<String, DataValue> column : row.entrySet()) {
			if (column.getKey().equalsIgnoreCase(name)) {
				return column.getValue();
			}
		}
		return null;
	}

	private static String join(String separator, List<DataValue> values) {
		List<String> parts = new ArrayList<>();
		for (DataValue value : values) {
			parts.add(text(value));
		}
		return String.join(separator, parts);
	}

	private static String text(DataValue value) {
		if (value == null) {
			return "";
		}
		if (value.isInt()) {
			return Integer.toString(value.getInt());
		}
		String text = value.isBoolean() ? Boolean.toString(value.getBoolean()) : value.getString();
		return text == null || text.equals("null") ? "" : text;
	}

	private static long number(DataValue value) {
		try {
			return Long.parseLong(text(value).trim());
		} catch (NumberFormatException damaged) {
			return 0;
		}
	}

	private static DataValue like(DataValue sample, long number) {
		return sample.isInt() ? new DataValueInt((int) Math.max(Integer.MIN_VALUE, Math.min(Integer.MAX_VALUE, number)))
				: new DataValueString(Long.toString(number));
	}

	private static Set<String> lower(String... names) {
		Set<String> lower = new HashSet<>();
		for (String name : names) {
			lower.add(name.toLowerCase(Locale.ROOT));
		}
		return Set.copyOf(lower);
	}
}
