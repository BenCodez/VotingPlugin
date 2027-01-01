package com.bencodez.votingplugin.tests.user;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.file.Path;
import java.sql.DriverManager;
import java.sql.SQLException;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.UUID;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.bencodez.advancedcore.api.user.UserStorage;
import com.bencodez.advancedcore.api.user.usercache.keys.UserDataKey;
import com.bencodez.advancedcore.api.user.usercache.keys.UserDataKeyInt;
import com.bencodez.advancedcore.api.user.usercache.keys.UserDataKeyString;
import com.bencodez.advancedcore.core.user.storage.sql.SqlBackendLogger;
import com.bencodez.advancedcore.core.user.storage.sql.SqlUserSchema;
import com.bencodez.advancedcore.core.user.storage.sql.SqliteUserBackend;
import com.bencodez.votingplugin.user.OfflineUuidMergeTransaction;
import com.bencodez.votingplugin.user.OfflineUuidMergeTransaction.Table;

/** The merge on a real SQLite file: all of a player moves, or nothing changes. */
class OfflineUuidMergeTransactionTest {
	private static final UUID RIGHT = new UUID(0, 1), OLD = new UUID(0, 2), OLDER = new UUID(0, 3);
	private static final List<UserDataKey> KEYS = List.of(new UserDataKeyString("PlayerName"),
			new UserDataKeyString("LastVotes"), new UserDataKeyString("OfflineVotes"),
			new UserDataKeyString("OfflineVotesRewardPending"), new UserDataKeyInt("Points"),
			new UserDataKeyInt("AllTimeTotal"));
	@TempDir
	Path folder;
	private SqliteUserBackend backend;

	@BeforeEach
	void open() throws SQLException {
		backend = new SqliteUserBackend(folder, "Users", "Users", SqlUserSchema.fromKeys(KEYS), SqlBackendLogger.NO_OP);
		// The balance of another server: this one has no key for it.
		sql("ALTER TABLE Users ADD COLUMN survival_Points INTEGER");
	}

	@AfterEach
	void close() {
		backend.close();
	}

	private void sql(String statement) throws SQLException {
		try (var connection = DriverManager.getConnection("jdbc:sqlite:" + folder.resolve("Users.db"));
				var work = connection.createStatement()) {
			work.executeUpdate(statement);
		}
	}

	private void row(UUID id, String name, int votes, int points, int survival, String queued, String pending)
			throws SQLException {
		sql("INSERT INTO Users (uuid, PlayerName, AllTimeTotal, Points, survival_Points, OfflineVotes, OfflineVotesRewardPending)"
				+ " VALUES ('" + id + "', '" + name + "', " + votes + ", " + points + ", " + survival + ", '" + queued + "', '"
				+ pending + "')");
	}

	private Map<String, String> rows() throws SQLException {
		Map<String, String> rows = new TreeMap<>();
		try (var connection = DriverManager.getConnection("jdbc:sqlite:" + folder.resolve("Users.db"));
				var work = connection.createStatement();
				var found = work.executeQuery(
						"SELECT uuid, PlayerName, AllTimeTotal, Points, survival_Points, OfflineVotes FROM Users")) {
			while (found.next()) {
				rows.put(found.getString(1).substring(35), found.getString(2) + " " + found.getInt(3) + " " + found.getInt(4) + " "
						+ found.getInt(5) + " " + found.getString(6));
			}
		}
		return rows;
	}

	private int merge(UUID... ids) {
		return backend.user(RIGHT).transaction(UserStorage.SQLITE, Map.of(), scope -> OfflineUuidMergeTransaction
				.merge(scope, Table.sqlite("Users"), KEYS, "alice", RIGHT, List.of(ids)));
	}

	@Test
	void everythingMovesIntoTheRightRowOnce() throws SQLException {
		row(RIGHT, "alice", 1, 3, 1, "First", "");
		row(OLD, "Alice", 2, 6, 4, "Second%line%Second", "");
		row(OLDER, "ALICE", 4, 12, 0, "", "");
		assertEquals(2, merge(RIGHT, OLD, OLDER));
		assertEquals(Map.of("1", "alice 7 21 5 First%line%Second%line%Second"), rows());
		assertEquals(0, merge(RIGHT, OLD, OLDER));
		assertEquals(Map.of("1", "alice 7 21 5 First%line%Second%line%Second"), rows());
	}

	@Test
	void aMissingRightRowIsMade() throws SQLException {
		row(OLD, "Alice", 2, 6, 4, "Second", "");
		assertEquals(1, merge(OLD));
		assertEquals(Map.of("1", "alice 2 6 4 Second"), rows());
	}

	@Test
	void theRowOfAnotherPlayerIsLeftAlone() throws SQLException {
		row(RIGHT, "Bob", 9, 27, 0, "First", "");
		row(OLD, "Alice", 2, 6, 4, "Second", "");
		Map<String, String> before = rows();
		assertTrue(assertThrows(IllegalStateException.class, () -> merge(OLD)).getMessage().contains("belongs to Bob"));
		assertEquals(before, rows());
	}

	@Test
	void unfinishedRewardsAndAFailedRemovalChangeNothing() throws SQLException {
		row(OLD, "Alice", 2, 6, 4, "Second", "Second%line%");
		Map<String, String> before = rows();
		assertThrows(IllegalStateException.class, () -> merge(OLD));
		assertEquals(before, rows());

		sql("UPDATE Users SET OfflineVotesRewardPending = ''");
		sql("CREATE TRIGGER broken BEFORE DELETE ON Users BEGIN SELECT RAISE(ABORT, 'broken'); END");
		assertThrows(IllegalStateException.class, () -> merge(OLD));
		assertEquals(before, rows());
		sql("DROP TRIGGER broken");
		assertEquals(1, merge(OLD));
		assertEquals(Map.of("1", "alice 2 6 4 Second"), rows());
	}
}
