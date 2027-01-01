package com.bencodez.votingplugin.user;

import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.TreeSet;
import java.util.UUID;
import java.util.function.UnaryOperator;

import com.bencodez.advancedcore.api.user.UserStorage;
import com.bencodez.advancedcore.api.user.usercache.UserDataCache;
import com.bencodez.advancedcore.api.user.usercache.UserDataManager;
import com.bencodez.advancedcore.api.user.usercache.keys.UserDataKey;
import com.bencodez.advancedcore.api.user.usercache.keys.UserDataKeyBoolean;
import com.bencodez.advancedcore.api.user.usercache.keys.UserDataKeyInt;
import com.bencodez.advancedcore.core.user.storage.SqlUserStorage.TransactionScope;
import com.bencodez.simpleapi.sql.data.DataValue;
import com.bencodez.simpleapi.sql.data.DataValueBoolean;
import com.bencodez.simpleapi.sql.data.DataValueInt;
import com.bencodez.simpleapi.sql.data.DataValueString;
import com.bencodez.simpleapi.sql.mysql.DbType;
import com.bencodez.votingplugin.VotingPluginMain;

/**
 * Moves the rows of one offline-mode player into the row of the right UUID, for /av MergeOfflineUUIDs.
 * Reading, writing and deleting are one transaction on locked rows: a vote of another writer comes
 * before or after it, and after a failure every row is as it was, so the command can be repeated.
 */
public final class OfflineUuidMergeTransaction {
	/** How the user table is addressed in SQL. */
	public record Table(String name, UnaryOperator<String> quote, String uuidParameter, String lock) {
		static Table of(VotingPluginMain plugin, UserStorage storage) {
			if (storage == UserStorage.SQLITE) {
				return sqlite(plugin.getSQLiteUserTable().getName());
			}
			var table = plugin.getMysql();
			return new Table(table.getTableName(), table::qi, table.getDbType() == DbType.POSTGRESQL ? "?::uuid" : "?",
					" FOR UPDATE");
		}

		/** SQLite has no row locks; its transaction already holds the whole file. */
		public static Table sqlite(String name) {
			return new Table(name, column -> '"' + column.replace("\"", "\"\"") + '"', "?", "");
		}

		private String whereUuid() {
			return " WHERE " + quote.apply("uuid") + " = " + uuidParameter;
		}
	}

	private final TransactionScope scope;
	private final Table table;
	private final Map<String, UserDataKey> keys = new HashMap<>();

	private OfflineUuidMergeTransaction(TransactionScope scope, Table table, List<UserDataKey> keys) {
		this.scope = scope;
		this.table = table;
		keys.forEach(key -> this.keys.put(key.getKey().toLowerCase(Locale.ROOT), key));
	}

	/**
	 * Call it on a thread that may wait for the storage.
	 * @param name the player name in lower case
	 * @param target the UUID that belongs to the name
	 * @param uuids the rows with this name, with or without the target
	 * @return the number of rows that were removed
	 * @throws IllegalStateException with the reason, when nothing was changed
	 */
	public static int merge(VotingPluginMain plugin, String name, UUID target, List<UUID> uuids) {
		UserDataManager manager = plugin.getUserManager().getDataManager();
		UserStorage storage = manager.effectiveStorageType(plugin.getStorageType());
		for (UUID uuid : uuids) {
			VotingPluginUser user = plugin.getVotingPluginUserManager().getVotingPluginUser(uuid, false);
			if (user.isOfflineVoteRewardReplayActive()) {
				throw unfinishedRewards();
			}
			// What waits in the memory of this server belongs to the row before it is read.
			SharedMysqlCacheReconciler.withCacheDumpFence(() -> {
				UserDataCache cache = manager.getUserDataCache().get(uuid);
				if (cache != null) {
					SharedMysqlCacheReconciler.discardOptimisticPoint(cache, user.getPointsPath());
					manager.removeCache(uuid, null);
				}
			});
		}
		Table table = Table.of(plugin, storage);
		int removed = manager.withAtomicUserTransaction(target, storage, Map.of(),
				scope -> merge(scope, table, manager.getKeys(), name, target, uuids));
		for (UUID uuid : uuids) {
			UserDataCache cache = uuid.equals(target) ? null : manager.getUserDataCache().get(uuid);
			if (cache != null) {
				manager.retireSharedCache(uuid, cache);
			}
		}
		if (storage == UserStorage.MYSQL) {
			plugin.getMysql().clearCacheBasic();
		}
		return removed;
	}

	/** The part inside the transaction. An exception rolls everything back. */
	public static int merge(TransactionScope scope, Table table, List<UserDataKey> keys, String name, UUID target,
			List<UUID> uuids) throws SQLException {
		return new OfflineUuidMergeTransaction(scope, table, keys).merge(name, target, uuids);
	}

	private int merge(String name, UUID target, List<UUID> uuids) throws SQLException {
		List<Map<String, DataValue>> rows = new ArrayList<>();
		Map<String, DataValue> kept = read(target);
		String owner = text(kept, "PlayerName").trim();
		if (!owner.isEmpty() && !owner.toLowerCase(Locale.ROOT).equals(name)) {
			throw new IllegalStateException("the entry with the right UUID " + target + " belongs to " + owner
					+ ". Nothing was changed. Repeat the command once " + owner + " is repaired");
		}
		rows.add(kept);

		// The same order everywhere, so two servers cannot wait for each other.
		List<UUID> sources = new ArrayList<>();
		for (UUID uuid : new TreeSet<>(uuids)) {
			Map<String, DataValue> row = uuid.equals(target) ? Map.of() : read(uuid);
			if (row.isEmpty()) {
				continue;
			}
			if (!text(row, "PlayerName").trim().toLowerCase(Locale.ROOT).equals(name)) {
				throw new IllegalStateException("the entry " + uuid + " got another name meanwhile. Nothing was changed");
			}
			rows.add(row);
			sources.add(uuid);
		}
		List<String> votes = new ArrayList<>();
		for (Map<String, DataValue> row : rows) {
			if (!text(row, "OfflineVotesRewardPending").isEmpty()) {
				throw unfinishedRewards();
			}
			if (!text(row, "OfflineVotes").isEmpty()) {
				votes.add(text(row, "OfflineVotes"));
			}
		}

		HashMap<String, DataValue> merged = OfflineUuidMerge.merge(rows);
		merged.put("PlayerName", new DataValueString(name));
		if (!votes.isEmpty()) {
			merged.put("OfflineVotes", new DataValueString(String.join(OfflineVoteJournal.DELIMITER, votes)));
		}
		write(target, merged);
		for (UUID uuid : sources) {
			try (PreparedStatement delete = scope.connection()
					.prepareStatement("DELETE FROM " + table.quote.apply(table.name) + table.whereUuid())) {
				delete.setString(1, uuid.toString());
				if (delete.executeUpdate() != 1) {
					throw new IllegalStateException("the entry " + uuid + " could not be removed. Nothing was changed");
				}
			}
		}
		return sources.size();
	}

	private static IllegalStateException unfinishedRewards() {
		return new IllegalStateException(
				"offline vote rewards are unfinished, use /av OfflineVoteRecovery first. Nothing was changed");
	}

	private Map<String, DataValue> read(UUID uuid) throws SQLException {
		Map<String, DataValue> row = new HashMap<>();
		try (PreparedStatement select = scope.connection().prepareStatement(
				"SELECT * FROM " + table.quote.apply(table.name) + table.whereUuid() + table.lock)) {
			select.setString(1, uuid.toString());
			try (ResultSet result = select.executeQuery()) {
				if (!result.next()) {
					return row;
				}
				var columns = result.getMetaData();
				for (int i = 1; i <= columns.getColumnCount(); i++) {
					Object stored = result.getObject(i);
					if (stored != null) {
						String column = columns.getColumnLabel(i);
						row.put(column, value(keys.get(column.toLowerCase(Locale.ROOT)), stored, result.getString(i)));
					}
				}
			}
		}
		return row;
	}

	private static DataValue value(UserDataKey key, Object stored, String text) {
		if (key instanceof UserDataKeyBoolean) {
			return new DataValueBoolean(List.of("true", "t", "yes", "1").contains(text.trim().toLowerCase(Locale.ROOT)));
		}
		// A column without a key belongs to another server, such as its points.
		if (key instanceof UserDataKeyInt || key == null && stored instanceof Number) {
			try {
				return new DataValueInt(Integer.parseInt(text.trim()));
			} catch (NumberFormatException damaged) {
				if (key != null) {
					return new DataValueInt(0);
				}
			}
		}
		return new DataValueString(text);
	}

	private void write(UUID target, Map<String, DataValue> merged) throws SQLException {
		Map<String, DataValue> known = new HashMap<>();
		for (Map.Entry<String, DataValue> column : merged.entrySet()) {
			if (keys.containsKey(column.getKey().toLowerCase(Locale.ROOT))) {
				known.put(column.getKey(), column.getValue());
				continue;
			}
			try (PreparedStatement update = scope.connection().prepareStatement("UPDATE " + table.quote.apply(table.name)
					+ " SET " + table.quote.apply(column.getKey()) + " = ?" + table.whereUuid())) {
				if (column.getValue().isInt()) {
					update.setInt(1, column.getValue().getInt());
				} else {
					update.setString(1, column.getValue().getString());
				}
				update.setString(2, target.toString());
				update.executeUpdate();
			}
		}
		scope.writeValues(known);
	}

	private static String text(Map<String, DataValue> row, String name) {
		for (Map.Entry<String, DataValue> column : row.entrySet()) {
			if (column.getKey().equalsIgnoreCase(name)) {
				String text = column.getValue().isString() ? column.getValue().getString() : "";
				return text == null || text.equals("null") ? "" : text;
			}
		}
		return "";
	}
}
