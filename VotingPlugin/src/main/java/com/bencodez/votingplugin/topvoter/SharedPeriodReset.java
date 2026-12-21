package com.bencodez.votingplugin.topvoter;

import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.SQLException;
import java.sql.Statement;

import com.bencodez.advancedcore.api.time.TimeChangeTransition;
import com.bencodez.advancedcore.api.user.userstorage.mysql.MySQL;
import com.bencodez.simpleapi.sql.mysql.DbType;

/** Local schedulers sharing one users table must archive and reset a period only once. */
final class SharedPeriodReset {
	private SharedPeriodReset() {
	}

	static void apply(MySQL table, TopVoter period, TimeChangeTransition transition) {
		TimeChangeTransition.Lease lease = transition.retain();
		try {
			reset(table, period, transition.getPeriodKey());
		} catch (SQLException | RuntimeException failure) {
			// Bukkit can swallow listener exceptions. Keep the durable transition pending.
			lease.fail(failure);
			throw new IllegalStateException("Shared vote reset failed for " + period, failure);
		}
		lease.complete();
	}

	private static void reset(MySQL table, TopVoter period, String key) throws SQLException {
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
			connection.setAutoCommit(false);
			try {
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
						String current = table.qi(period.getColumnName());
						String previous = table.qi(period.getLastColumnName());
						try (Statement reset = connection.createStatement()) {
							reset.executeUpdate("UPDATE " + table.qi(table.getTableName())
									+ " SET " + previous + " = " + current + ", " + current + " = 0");
						}
					}
				}
				connection.commit();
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
