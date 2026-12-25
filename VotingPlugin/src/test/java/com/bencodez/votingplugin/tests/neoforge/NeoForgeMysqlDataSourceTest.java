package com.bencodez.votingplugin.tests.neoforge;

import static org.junit.jupiter.api.Assertions.*;

import java.util.UUID;

import org.junit.jupiter.api.Test;

import com.mysql.cj.conf.ConnectionUrl;
import com.mysql.cj.conf.HostInfo;
import com.mysql.cj.conf.PropertyDefinitions;
import com.mysql.cj.conf.PropertyKey;
import com.mysql.cj.jdbc.JdbcPropertySetImpl;
import com.bencodez.votingplugin.tests.support.ReflectiveAccess;
import com.zaxxer.hikari.HikariDataSource;

class NeoForgeMysqlDataSourceTest {
    private static final String OWNER = "com.bencodez.votingplugin.neoforge.NeoForgeMysqlDataSource";

    @Test void settingsReachTheDriverWithoutBecomingUrlOptions() throws Exception {
        String opaque = " " + UUID.randomUUID() + "&allowMultiQueries=true ";
        ConnectionUrl parsed = parsed(settings(opaque, true));
        assertEquals(1, parsed.getHostsList().size());
        HostInfo host = parsed.getMainHost();
        assertEquals("db.example", host.getHost());
        assertEquals(3307, host.getPort());
        assertEquals("fixture?sslMode=disable", host.getDatabase());
        assertEquals(opaque, host.getUser());
        assertEquals(opaque, host.getPassword());
        JdbcPropertySetImpl options = new JdbcPropertySetImpl();
        options.initializeProperties(host.exposeAsProperties());
        assertEquals(PropertyDefinitions.SslMode.VERIFY_IDENTITY, options.getEnumProperty(PropertyKey.sslMode).getValue());
        assertEquals(2000, options.getIntegerProperty(PropertyKey.connectTimeout).getValue());
        assertEquals(2000, options.getIntegerProperty(PropertyKey.socketTimeout).getValue());
        for (PropertyKey key : new PropertyKey[] {PropertyKey.allowLoadLocalInfile, PropertyKey.allowMultiQueries,
                PropertyKey.dumpQueriesOnException, PropertyKey.allowPublicKeyRetrieval}) {
            assertFalse(options.getBooleanProperty(key).getValue(), key.getKeyName());
        }
        assertEquals("DISABLED", parsed(settings(opaque, false)).getMainHost().getProperty("sslMode"));
    }

    @Test void missingDriverNamesTheModToInstall() {
        Throwable failure = assertThrows(Throwable.class, () -> ReflectiveAccess.call(OWNER, null, "loadDriver",
                new String[] {"ClassLoader"}, new Object[] {ClassLoader.getPlatformClassLoader()}));
        while (!(failure instanceof java.io.IOException) && failure.getCause() != null) failure = failure.getCause();
        assertTrue(failure.getMessage().contains("Install the MySQLDriver 1.1 or newer NeoForge mod"), failure.toString());
    }

    private static ConnectionUrl parsed(Object settings) {
        return ConnectionUrl.getConnectionUrlInstance("jdbc:mysql:///", (java.util.Properties) ReflectiveAccess.call(
                OWNER, null, "properties", new String[] {"Mysql"}, new Object[] {settings}));
    }

    @Test void poolStartsWithoutNetworkHasBoundedResourcesAndDoesNotExposeCredentials() {
        String opaque = UUID.randomUUID().toString();
        try (HikariDataSource pool = (HikariDataSource) ReflectiveAccess.call(OWNER, null, "open",
                new String[] {"Mysql"}, new Object[] {settings(opaque, false)})) {
            assertEquals(1, pool.getMaximumPoolSize());
            assertEquals(0, pool.getMinimumIdle());
            assertEquals(2000, pool.getConnectionTimeout());
            assertEquals(1000, pool.getValidationTimeout());
            assertEquals(-1, pool.getInitializationFailTimeout());
            assertEquals(2, pool.getDataSource().getLoginTimeout());
            assertFalse(pool.getDataSource().toString().contains(opaque));
            assertFalse(pool.getDataSource().toString().contains("fixture?sslMode"));
            assertNull(pool.getJdbcUrl());
        } catch (java.sql.SQLException failure) { throw new AssertionError(failure); }
    }

    @Test void poolLeavesOtherModsDriversRegistered() {
        var before = java.sql.DriverManager.drivers().toList();
        try (HikariDataSource pool = (HikariDataSource) ReflectiveAccess.call(OWNER, null, "open",
                new String[] {"Mysql"}, new Object[] {settings("", false)})) {
            assertFalse(pool.isClosed());
        }
        assertTrue(java.sql.DriverManager.drivers().toList().containsAll(before));
    }

    private static Object settings(String opaque, boolean ssl) {
        return ReflectiveAccess.construct(
                "com.bencodez.votingplugin.neoforge.NeoForgeProxyTransportConfiguration$Mysql",
                new String[] {"String", "int", "String", "String", "String", "boolean", "boolean", "int"},
                new Object[] {"db.example", 3307, "fixture?sslMode=disable", opaque, opaque, ssl, false, 1});
    }
}
