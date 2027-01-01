package com.bencodez.votingplugin.tests.user;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.HashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;

import com.bencodez.simpleapi.sql.data.DataValue;
import com.bencodez.simpleapi.sql.data.DataValueInt;
import com.bencodez.simpleapi.sql.data.DataValueString;

/** /av MergeOfflineUUIDs deletes the old rows, so what this leaves out is lost. */
class OfflineUuidMergeTest {
	private static HashMap<String, DataValue> row(Object... columns) {
		HashMap<String, DataValue> row = new HashMap<>();
		for (int i = 0; i < columns.length; i += 2) {
			row.put((String) columns[i], columns[i + 1] instanceof Integer number ? new DataValueInt(number)
					: new DataValueString((String) columns[i + 1]));
		}
		return row;
	}

	private static Map<String, Object> merged(List<HashMap<String, DataValue>> rows) {
		Map<String, Object> plain = new HashMap<>();
		OfflineUuidMergeAccess.merge(rows)
				.forEach((name, value) -> plain.put(name, value.isInt() ? (Object) value.getInt() : value.getString()));
		return plain;
	}

	@Test
	void aSingleRowUnderAWrongIdKeepsEveryValue() {
		assertEquals(
				Map.of("AllTimeTotal", 2, "Points", 6, "OfflineRewards", "first", "DayVoteStreak", 1, "BestDayVoteStreak", 4, "VoteStreak_daily", "2026-12-31|3|1|true||0||3",
						"SomethingElse", "kept"),
				merged(List.of(row("uuid", "old", "PlayerName", "Alice", "AllTimeTotal", 2, "Points", 6, "OfflineRewards",
						"first", "DayVoteStreak", 1, "BestDayVoteStreak", 4,
						"VoteStreak_daily", "2026-12-31|3|1|true||0||3", "SomethingElse", "kept"))));
	}

	@Test
	void totalsAreAddedAndWhatIsOwedIsJoined() {
		Map<String, Object> merged = merged(List.of(
				row("AllTimeTotal", 2, "MonthTotal-DECEMBER-2026", 2, "Points", 6, "OfflineRewards", "a%line%b",
						"OfflineRewardslobby", "c", "TimedRewards", "x//1", "UnClaimedChoices", "y"),
				row("AllTimeTotal", 3, "MonthTotal-DECEMBER-2026", 1, "Points", 1, "OfflineRewards", "", "OfflineRewardslobby",
						"d", "TimedRewards", "z//2")));
		assertEquals(Map.of("AllTimeTotal", 5, "MonthTotal-DECEMBER-2026", 3, "Points", 7, "OfflineRewards", "a%line%b",
				"OfflineRewardslobby", "c%line%d", "TimedRewards", "x//1%line%z//2",
				"UnClaimedChoices", "y"), merged);
	}

	@Test
	void theBalanceOfEveryServerIsAdded() {
		assertEquals(Map.of("lobby_Points", 100, "survival_Points", 12, "Points", 1, "LastVotes", "First//400"), merged(List.of(
				row("lobby_Points", 100, "survival_Points", 5, "Points", 1),
				row("LastVotes", "First//400", "lobby_Points", 0, "survival_Points", 7))));
	}

	@Test
	void aStreakNamedPointsIsNoBalanceButAServerNamedLikeAStreakHasOne() {
		assertEquals(Map.of("votestreaklobby_Points", 105, "VoteStreak_Points", "2026-12-31|3|1|true||0||3"), merged(List.of(
				row("LastVotes", "", "votestreaklobby_Points", 100, "VoteStreak_Points", "2026-12-31|3|1|true||0||3"),
				row("votestreaklobby_Points", 5, "VoteStreak_Points", "2026-12-30|2|1|true||0||2"))));
	}

	@Test
	void otherColumnsOfAServerNamedLikePointsAreNoBalance() {
		assertEquals(Map.of("LastVotes", "First//400", "OfflineRewardssurvival_points", "a%line%b", "survival_points_Points", 3,
				"CoolDownCheck_survival_points", "true", "AllSitesLast_survival_points", 365), merged(List.of(
				row("LastVotes", "First//400", "OfflineRewardssurvival_points", "a", "survival_points_Points", 1,
						"CoolDownCheck_survival_points", "true", "AllSitesLast_survival_points", 365),
				row("OfflineRewardssurvival_points", "b", "survival_points_Points", 2, "CoolDownCheck_survival_points", "false",
						"AllSitesLast_survival_points", 360))));
	}

	@Test
	void theHigherStreakStaysAndTheRowWithTheLatestVoteDecidesTheRest() {
		Map<String, Object> merged = merged(List.of(
				row("LastVotes", "First//100%line%Later//300", "DayVoteStreak", 5, "BestDayVoteStreak", 9,
						"DayVoteStreakLastUpdate", "300", "ChoicePreference", "old", "VoteMilestoneLimits", "a|9;b\\;c|2"),
				row("LastVotes", "First//400", "DayVoteStreak", 1, "BestDayVoteStreak", 1, "DayVoteStreakLastUpdate", "400",
						"ChoicePreference", "new", "VoteMilestoneLimits", "a|4")));
		assertEquals(Map.of("LastVotes", "First//400%line%Later//300", "DayVoteStreak", 5, "BestDayVoteStreak", 9,
				"DayVoteStreakLastUpdate", "400", "ChoicePreference", "new", "VoteMilestoneLimits", "a|9;b\\;c|2"), merged);
	}

	@Test
	void aClaimedRewardStaysClaimedAndAnEmptyValueHidesNothing() {
		Map<String, Object> merged = merged(List.of(
				row("LastVotes", "First//400", "NameMCLikeRewardClaimed", "false", "InputMethod", "", "VoteStreak_daily", "null"),
				row("NameMCLikeRewardClaimed", "true", "InputMethod", "CHAT", "VoteStreak_daily", "2026-12-30|2|1|true||0||2")));
		assertEquals("true", merged.get("NameMCLikeRewardClaimed"));
		assertEquals("CHAT", merged.get("InputMethod"));
		assertEquals("2026-12-30|2|1|true||0||2", merged.get("VoteStreak_daily"));
	}

	@Test
	void theVoteQueueAndItsBatchStateAreNotWrittenAsPlainValues() {
		assertEquals(Map.of("AllTimeTotal", 1), merged(
				List.of(row("OfflineVotes", "First", "OfflineVoteJournal", "{}", "OfflineVotesRewardPending", "", "AllTimeTotal", 1))));
	}
}
