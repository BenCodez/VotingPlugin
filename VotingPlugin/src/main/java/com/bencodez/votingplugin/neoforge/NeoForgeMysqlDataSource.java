package com.bencodez.votingplugin.neoforge;

import java.io.IOException;
import java.io.PrintWriter;
import java.sql.Connection;
import java.sql.Driver;
import java.sql.SQLException;
import java.sql.SQLFeatureNotSupportedException;
import java.util.Properties;
import java.util.logging.Logger;

import javax.sql.DataSource;

import com.zaxxer.hikari.HikariConfig;
import com.zaxxer.hikari.HikariDataSource;

/** Uses the MySQL driver supplied by the MySQLDriver mod, without a global JDBC lookup. */
final class NeoForgeMysqlDataSource {
    private static final String DRIVER = "com.mysql.cj.jdbc.Driver";
    /** Settings are passed as properties, so a database name or password cannot add URL options. */
    private static final String URL = "jdbc:mysql:///";

    private NeoForgeMysqlDataSource() { }

    static Driver loadDriver(ClassLoader loader) throws IOException {
        try {
            return (Driver) Class.forName(DRIVER, true, loader).getDeclaredConstructor().newInstance();
        } catch (ReflectiveOperationException | LinkageError | ClassCastException failure) {
            throw new IOException("MySQL JDBC is unavailable. Install the MySQLDriver 1.1 or newer NeoForge mod "
                    + "in the server's mods directory and restart.", failure);
        }
    }

    static Properties properties(NeoForgeProxyTransportConfiguration.Mysql settings) {
        Properties properties = new Properties();
        properties.setProperty("host", settings.host());
        properties.setProperty("port", Integer.toString(settings.port()));
        properties.setProperty("dbname", settings.database());
        properties.setProperty("user", settings.username());
        properties.setProperty("password", settings.password());
        properties.setProperty("connectTimeout", "2000");
        properties.setProperty("socketTimeout", "2000");
        properties.setProperty("sslMode", settings.ssl() ? "VERIFY_IDENTITY" : "DISABLED");
        properties.setProperty("allowPublicKeyRetrieval", Boolean.toString(settings.publicKeyRetrieval()));
        properties.setProperty("allowLoadLocalInfile", "false");
        properties.setProperty("allowMultiQueries", "false");
        properties.setProperty("dumpQueriesOnException", "false");
        return properties;
    }

    static HikariDataSource open(NeoForgeProxyTransportConfiguration.Mysql settings) throws IOException {
        HikariConfig pool = new HikariConfig();
        pool.setPoolName("VotingPlugin-NeoForge-MySQL");
        pool.setDataSource(new Source(loadDriver(NeoForgeMysqlDataSource.class.getClassLoader()), properties(settings)));
        pool.setMaximumPoolSize(settings.maxConnections());
        pool.setMinimumIdle(0);
        pool.setConnectionTimeout(2000);
        pool.setValidationTimeout(1000);
        pool.setInitializationFailTimeout(-1);
        return new HikariDataSource(pool);
    }

    private static final class Source implements DataSource {
        private final Driver driver;
        private final Properties properties;
        Source(Driver driver, Properties properties) {
            this.driver = driver;
            this.properties = properties;
        }
        @Override public Connection getConnection() throws SQLException {
            Connection connection = driver.connect(URL, (Properties) properties.clone());
            if (connection == null) throw new SQLException("MySQL driver refused the transport connection");
            return connection;
        }
        @Override public Connection getConnection(String user, String password) throws SQLException {
            throw new SQLFeatureNotSupportedException("Use the configured transport credentials");
        }
        @Override public PrintWriter getLogWriter() { return null; }
        @Override public void setLogWriter(PrintWriter writer) throws SQLException {
            if (writer != null) throw new SQLFeatureNotSupportedException("Transport diagnostics are redacted");
        }
        @Override public int getLoginTimeout() { return 2; }
        @Override public void setLoginTimeout(int seconds) throws SQLException {
            if (seconds < 0) throw new SQLException("Invalid login timeout");
            // The driver properties retain the stricter two-second connection bound.
        }
        @Override public Logger getParentLogger() { return Logger.getLogger("VotingPlugin-NeoForge-MySQL"); }
        @Override public <T> T unwrap(Class<T> type) throws SQLException {
            if (type.isInstance(this)) return type.cast(this);
            throw new SQLException("Unsupported datasource wrapper");
        }
        @Override public boolean isWrapperFor(Class<?> type) { return type.isInstance(this); }
    }
}
