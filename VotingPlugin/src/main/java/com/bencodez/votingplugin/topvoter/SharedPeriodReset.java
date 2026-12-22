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

	enum Pass { LOCAL, OWNER, FOLLOWER, SKIP }

	Pass begin(MySQL table, Path folder, TopVoter period, TimeChangeTransition transition) {
		if (completedLocally(folder, period, transition)) {
			finish(folder, period, transition);
			return Pass.SKIP;
		}
		TimeChangeTransition.Lease lease = transition.retain();
		try {
			Pass pass = reset(table, period, transition.getPeriodKey());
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

	private static Pass reset(MySQL table, TopVoter period, String key) throws SQLException {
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
				Pass pass;
				String scope = table.getTableName() + "/" + period.name();
				String insert = "INSERT INTO " + markers + " (scope_id, period_key) VALUES (?, '')"
						+ (postgres ? " ON CONFLICT DO NOTHING" : " ON DUPLICATE KEY UPDATE scope_id = scope_id");
				try (PreparedStatement seed = connection.prepareStatement(insert)) {
					seed.setString(1, scope);
					seed.executeUpdate();
				}
				// AdvancedCore supplies sortable YYYY-MM-DD, YYYY-Www and YYYY-MM keys.
				// A delayed retry of an older transition must not move the marker back.
				try (PreparedStatement claim = connection.prepareStatement("UPDATE " + markers
						+ " SET period_key = ? WHERE scope_id = ? AND period_key < ?")) {
					claim.setString(1, key);
					claim.setString(2, scope);
					claim.setString(3, key);
					if (claim.executeUpdate() == 1) {
						pass = Pass.OWNER;
						String current = table.qi(period.getColumnName());
						String previous = table.qi(period.getLastColumnName());
						try (Statement reset = connection.createStatement()) {
							reset.executeUpdate("UPDATE " + table.qi(table.getTableName())
									+ " SET " + previous + " = " + current + ", " + current + " = 0");
						}
					} else {
						// The locked marker tells us whether Last* still belongs to this transition.
						try (PreparedStatement current = connection.prepareStatement(
								"SELECT period_key FROM " + markers + " WHERE scope_id = ?")) {
							current.setString(1, scope);
							try (ResultSet row = current.executeQuery()) {
								if (!row.next()) throw new SQLException("Missing period marker");
								pass = key.equals(row.getString(1)) ? Pass.FOLLOWER : Pass.SKIP;
							}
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
