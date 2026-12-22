package com.bencodez.votingplugin.topvoter;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.sql.Statement;
import java.util.EnumMap;
import java.util.HashMap;
import java.util.Map;
import java.util.UUID;

import com.bencodez.advancedcore.api.time.TimeChangeTransition;
import com.bencodez.advancedcore.api.user.userstorage.mysql.MySQL;
import com.bencodez.simpleapi.sql.mysql.DbType;

/** Local schedulers sharing one users table must archive and reset a period only once. */
final class SharedPeriodReset {
	// One bounded receipt per local scheduler and period, never shared across servers.
	// Access is serialized by the same plugin monitor as the top voter handlers.
	private final EnumMap<TopVoter, String> completed = new EnumMap<>(TopVoter.class);

	private static Path receipt(Path folder, TopVoter period) {
		return folder.resolve("rollover-" + period.name() + ".completed");
	}

	boolean completedLocally(Path folder, TopVoter period, TimeChangeTransition transition) {
		if (transition.getId().equals(completed.get(period))) return true;
		try {
			return hasReceipt(folder, period, transition.getId());
		} catch (IOException failure) {
			transition.retain().fail(failure);
			throw new IllegalStateException("Cannot read local rollover receipt", failure);
		}
	}

	private static boolean hasReceipt(Path folder, TopVoter period, String id) throws IOException {
		try {
			return id.equals(Files.readString(receipt(folder, period)));
		} catch (NoSuchFileException firstRun) {
			return false;
		}
	}

	private void recordLocalPass(Path folder, TopVoter period, String id) throws IOException {
		completed.put(period, id);
		// A prior write can fail after the in-memory pass. Only the disk receipt permits skipping it.
		if (hasReceipt(folder, period, id)) return;
		Path temporary = Files.createTempFile(folder, "rollover-", ".tmp");
		try {
			Files.writeString(temporary, id, StandardOpenOption.WRITE, StandardOpenOption.SYNC);
			Files.move(temporary, receipt(folder, period), StandardCopyOption.ATOMIC_MOVE,
					StandardCopyOption.REPLACE_EXISTING);
		} finally {
			Files.deleteIfExists(temporary);
		}
	}

	static final class Pass {
		static final Pass LOCAL = new Pass();
		static final Pass SKIP = new Pass();
		int minimum = 1;
		final Map<UUID, Integer> totals = new HashMap<>();

		@Override
		public String toString() {
			return this == SKIP ? "SKIP" : this == LOCAL ? "LOCAL" : "SHARED";
		}
	}

	static final class Options {
		String datedColumn;
		boolean highest;
		boolean streaks;
		int minimum = 1;
	}

	private static boolean claim(Connection connection, String markers, boolean postgres,
			String scope, String key) throws SQLException {
		String insert = "INSERT INTO " + markers + " (scope_id, period_key) VALUES (?, '')"
				+ (postgres ? " ON CONFLICT DO NOTHING" : " ON DUPLICATE KEY UPDATE scope_id = scope_id");
		try (PreparedStatement seed = connection.prepareStatement(insert)) {
			seed.setString(1, scope);
			seed.executeUpdate();
		}
		try (PreparedStatement update = connection.prepareStatement("UPDATE " + markers
				+ " SET period_key = ? WHERE scope_id = ? AND period_key < ?")) {
			update.setString(1, key);
			update.setString(2, scope);
			update.setString(3, key);
			return update.executeUpdate() == 1;
		}
	}

	Pass begin(MySQL table, Path folder, TopVoter period, TimeChangeTransition transition, Options options) {
		if (completedLocally(folder, period, transition)) {
			finish(folder, period, transition);
			return Pass.SKIP;
		}
		TimeChangeTransition.Lease lease = transition.retain();
		try {
			Pass pass = reset(table, period, transition.getPeriodKey(), options);
			lease.complete();
			return pass;
		} catch (SQLException | RuntimeException failure) {
			lease.fail(failure);
			throw new IllegalStateException("Shared vote reset failed for " + period, failure);
		}
	}

	void finish(Path folder, TopVoter period, TimeChangeTransition transition) {
		TimeChangeTransition.Lease lease = transition.retain();
		try {
			recordLocalPass(folder, period, transition.getId());
		} catch (IOException | RuntimeException failure) {
			lease.fail(failure);
			throw new IllegalStateException("Cannot record shared vote awards for " + period, failure);
		}
		lease.complete();
	}

	private static boolean transactional(Connection connection, String name) throws SQLException {
		String query = "SELECT e.TRANSACTIONS, t.ENGINE FROM information_schema.TABLES t "
				+ "JOIN information_schema.ENGINES e ON t.ENGINE = e.ENGINE "
				+ "WHERE t.TABLE_SCHEMA = DATABASE() AND t.TABLE_NAME = ?";
		try (PreparedStatement check = connection.prepareStatement(query)) {
			check.setString(1, name);
			try (ResultSet rows = check.executeQuery()) {
				if (!rows.next()) throw new SQLException("Missing storage metadata for " + name);
				boolean supported = "YES".equalsIgnoreCase(rows.getString(1));
				boolean legacy = "MyISAM".equalsIgnoreCase(rows.getString(2));
				if (rows.next() || (!supported && !legacy)) {
					throw new SQLException("Shared vote resets require transactional storage for " + name);
				}
				return supported;
			}
		}
	}

	private static void ensureTransactional(Connection connection, MySQL table, String name) throws SQLException {
		if (transactional(connection, name)) return;
		// Convert legacy MyISAM in place before claiming a period. Never drop or recreate user data.
		try (Statement migration = connection.createStatement()) {
			migration.executeUpdate("ALTER TABLE " + table.qi(name) + " ENGINE=InnoDB");
		}
		// MySQL can substitute engines. Never claim a reset until the conversion is confirmed.
		if (!transactional(connection, name)) throw new SQLException("InnoDB conversion failed for " + name);
	}

	private static Pass reset(MySQL table, TopVoter period, String key, Options options) throws SQLException {
		String markers = table.qi("VotingPlugin_PeriodResets");
		boolean postgres = table.getDbType() == DbType.POSTGRESQL;
		try (Connection connection = table.getMysql().getConnectionManager().getConnection()) {
			if (connection == null) throw new SQLException("No connection for shared vote reset");
			// MySQL DDL implicitly commits. Create outside the reset transaction.
			try (Statement schema = connection.createStatement()) {
				schema.executeUpdate("CREATE TABLE IF NOT EXISTS " + markers
						+ " (scope_id VARCHAR(128) PRIMARY KEY, period_key VARCHAR(32) NOT NULL)"
						+ (postgres ? "" : " ENGINE=InnoDB"));
			}
			if (!postgres) {
				ensureTransactional(connection, table, table.getTableName());
				ensureTransactional(connection, table, "VotingPlugin_PeriodResets");
			}
			connection.setAutoCommit(false);
			try {
				String scope = table.getTableName() + "/" + period.name();
				String users = table.qi(table.getTableName());
				String previous = table.qi(period.getLastColumnName());
				if (claim(connection, markers, postgres, scope, key)) {
					String current = table.qi(period.getColumnName());
					try (Statement reset = connection.createStatement()) {
						reset.executeUpdate("UPDATE " + users + " SET " + previous + " = " + current + ", " + current + " = 0");
					}
				}
				// Also lock on a no-op claim, including PostgreSQL ON CONFLICT DO NOTHING.
				try (PreparedStatement current = connection.prepareStatement(
						"SELECT period_key FROM " + markers + " WHERE scope_id = ? FOR UPDATE")) {
					current.setString(1, scope);
					try (ResultSet row = current.executeQuery()) {
						if (!row.next()) throw new SQLException("Missing period marker");
						if (!key.equals(row.getString(1))) {
							connection.rollback();
							return Pass.SKIP;
						}
					}
				}
				String total = options.datedColumn == null ? previous : table.qi(options.datedColumn);
				// A backend with a feature disabled must not consume that feature's claim.
				if (options.highest && claim(connection, markers, postgres, scope + "/highest", key)) {
					String highest = table.qi("Highest" + period.name() + "Total");
					try (Statement update = connection.createStatement()) {
						update.executeUpdate("UPDATE " + users + " SET " + highest + " = " + total
								+ " WHERE " + total + " > COALESCE(" + highest + ", 0)");
					}
				}
				Pass pass = new Pass();
				boolean advance = period != TopVoter.Daily && options.streaks
						&& claim(connection, markers, postgres, scope + "/streak", key);
				if (advance) {
					String rule = "INSERT INTO " + markers + " (scope_id, period_key) VALUES (?, ?)"
							+ (postgres ? " ON CONFLICT (scope_id) DO UPDATE SET period_key = EXCLUDED.period_key"
									: " ON DUPLICATE KEY UPDATE period_key = ?");
					try (PreparedStatement save = connection.prepareStatement(rule)) {
						save.setString(1, scope + "/minimum");
						save.setString(2, Integer.toString(options.minimum));
						if (!postgres) save.setString(3, Integer.toString(options.minimum));
						save.executeUpdate();
					}
					pass.minimum = options.minimum;
					String prefix = period == TopVoter.Monthly ? "Month" : "Week";
					String streak = table.qi(prefix + "VoteStreak");
					String best = table.qi("Best" + prefix + "VoteStreak");
					try (PreparedStatement update = connection.prepareStatement("UPDATE " + users
							+ " SET " + streak + " = CASE WHEN COALESCE(" + total + ", 0) = 0 THEN 0"
							+ " WHEN " + total + " >= ? THEN COALESCE(" + streak + ", 0) + 1 ELSE " + streak + " END")) {
						update.setInt(1, options.minimum);
						update.executeUpdate();
					}
					try (Statement update = connection.createStatement()) {
						update.executeUpdate("UPDATE " + users + " SET " + best + " = " + streak
								+ " WHERE " + streak + " > COALESCE(" + best + ", 0)");
					}
				} else if (period != TopVoter.Daily && options.streaks) {
					// A local reward may be stricter but cannot reward a streak that never advanced.
					try (PreparedStatement read = connection.prepareStatement(
							"SELECT period_key FROM " + markers + " WHERE scope_id = ?")) {
						read.setString(1, scope + "/minimum");
						try (ResultSet rule = read.executeQuery()) {
							if (!rule.next()) throw new SQLException("Missing streak threshold");
							pass.minimum = Math.max(options.minimum, rule.getInt(1));
						}
					}
				}
				// Copy the accepted period while the marker is locked. Never re-read Last* during awards.
				try (Statement read = connection.createStatement();
						ResultSet rows = read.executeQuery("SELECT " + table.qi("UUID") + ", " + total
								+ " FROM " + users + " WHERE " + total + " > 0")) {
					while (rows.next()) {
						String id = rows.getString(1);
						if (id == null) continue;
						try {
							pass.totals.put(UUID.fromString(id), rows.getInt(2));
						} catch (IllegalArgumentException invalidPlayer) {
							// Non-player rows cannot receive a player award.
						}
					}
				}
				connection.commit();
				return pass;
			} catch (SQLException | RuntimeException failure) {
				try {
					connection.rollback();
				} catch (SQLException rollbackFailure) {
					failure.addSuppressed(rollbackFailure);
				}
				throw failure;
			}
		}
	}
}
