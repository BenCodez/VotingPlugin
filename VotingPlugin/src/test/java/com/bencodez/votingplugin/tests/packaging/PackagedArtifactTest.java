package com.bencodez.votingplugin.tests.packaging;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assumptions.assumeTrue;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.io.StringWriter;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.jar.JarOutputStream;
import javax.tools.ToolProvider;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/** Package-phase checks for the actual downloadable plugin artifact. */
public class PackagedArtifactTest {
    private static final long ARTIFACT_SIZE_TARGET_BYTES = 10L * 1024L * 1024L;

    @Test
    void nativeBrokerIngressLinksAgainstMinecraftProvidedGson() throws Exception {
        com.bencodez.votingplugin.tests.neoforge.NeoForgePlatformGsonTest.verify(
                packagedJar().toUri().toURL(), true);
    }

    @Test
    void containsOneRelocatedRuntimeWithoutUnusedHttpCrypto() throws Exception {
        Path artifactPath = packagedJar();
        try (JarFile artifact = new JarFile(artifactPath.toFile())) {
            assertNotNull(artifact.getEntry("com/bencodez/votingplugin/VotingPluginMain.class"));
            assertNotNull(artifact.getEntry("plugin.yml"));
            assertNotNull(artifact.getEntry("META-INF/neoforge.mods.toml"));
            String modMetadata = new String(artifact.getInputStream(
                    artifact.getEntry("META-INF/neoforge.mods.toml")).readAllBytes(), StandardCharsets.UTF_8);
            assertTrue(modMetadata.contains("modId=\"votingplugin\""));
            assertTrue(Arrays.stream(modMetadata.split("\\[\\[")).anyMatch(section ->
                    section.startsWith("dependencies.votingplugin]]") && section.contains("modId=\"mysqldriver\"")
                    && section.contains("type=\"optional\"") && section.contains("ordering=\"AFTER\"")
                    && section.contains("side=\"SERVER\"")), "MySQLDriver must be an optional NeoForge server provider");
            assertFalse(modMetadata.contains("${"), "NeoForge metadata must have a resolved version");
            assertNotNull(artifact.getEntry("com/bencodez/votingplugin/neoforge/NeoForgeVotingPlugin.class"));
            assertNoBundledSqlite(artifact);
            assertNull(artifact.getEntry("net/neoforged/neoforge/common/NeoForge.class"));
            assertFalse(artifact.stream().anyMatch(entry -> entry.getName().startsWith("org/checkerframework/")));
            assertFalse(artifact.stream().anyMatch(entry -> entry.getName().startsWith("org/jspecify/")),
                    "The final plugin should not ship compile-time JSpecify annotations");
            assertNotNull(artifact.getManifest(), "The universal plugin must retain its manifest");
            assertFalse("true".equalsIgnoreCase(artifact.getManifest().getMainAttributes()
                    .getValue("Multi-Release")), "Do not strip versioned payload from a multi-release JAR");
            assertFalse(artifact.stream().anyMatch(entry -> entry.getName().startsWith("META-INF/versions/")),
                    "Versioned entries are unreachable in the non-multi-release distribution");
            assertNull(artifact.getEntry("org/slf4j/Logger.class"));
            assertNull(artifact.getEntry("com/bencodez/votingplugin/slf4j/Logger.class"));
            assertNull(artifact.getEntry("META-INF/services/org.slf4j.spi.SLF4JServiceProvider"));
            String velocityClass = new String(artifact.getInputStream(artifact.getEntry(
                    "com/bencodez/votingplugin/proxy/velocity/VotingPluginVelocity.class")).readAllBytes(),
                    StandardCharsets.ISO_8859_1);
            assertTrue(velocityClass.contains("Lorg/slf4j/Logger;"),
                    "Velocity's injected logger must retain its platform type");
            assertFalse(velocityClass.contains("Lcom/bencodez/votingplugin/slf4j/Logger;"));
            assertNotNull(artifact.getEntry(
                    "com/bencodez/votingplugin/advancedcore/rhino/Context.class"));
            assertNotNull(artifact.getEntry(
                    "com/bencodez/votingplugin/simpleapi/scheduler/BukkitScheduler.class"));
            assertNotNull(artifact.getEntry(
                    "com/bencodez/votingplugin/simpleapi/hikari/HikariDataSource.class"));

            assertNull(artifact.getEntry("org/mozilla/javascript/Context.class"));
            assertNull(artifact.getEntry("com/zaxxer/hikari/HikariDataSource.class"));
            assertNull(artifact.getEntry("com/tcoded/folialib/FoliaLib.class"));
            assertFalse(artifact.stream().anyMatch(entry -> entry.getName().contains("/bouncycastle/")));

        }
        long artifactBytes = Files.size(artifactPath);
        warnIfArtifactExceedsSizeTarget(artifactBytes, System.out);
        System.out.printf("VotingPlugin downloadable artifact: %,d bytes; duplicate Rhino, external crypto and all SQLite JDBC payloads absent%n",
                Files.size(artifactPath));
    }

    private static final java.util.List<String> TRIMMED = java.util.List.of(
            "com/bencodez/votingplugin/advancedcore/rhino/", "org/mozilla/classfile/", "redis/clients/", "org/json/",
            "org/eclipse/paho/", "org/apache/commons/pool2/", "com/bencodez/votingplugin/simpleapi/hikari/",
            "com/bencodez/simpleapi/configurate/", "com/bencodez/simpleapi/geantyref/");

    private static boolean trimmed(String name) {
        return TRIMMED.stream().anyMatch(name::startsWith);
    }

    @Test
    void trimmedLibrariesKeepEverythingThePluginCalls() throws Exception {
        try (JarFile artifact = new JarFile(packagedJar().toFile())) {
            ClassLinks links = new ClassLinks(artifact);
            assertEquals(java.util.Set.of(), links.missing(PackagedArtifactTest::trimmed));
            assertEquals(java.util.Set.of(), links.enumsWithoutValues(), "EnumMap and valueOf find values() by name");
            assertNull(artifact.getEntry("com/bencodez/votingplugin/advancedcore/rhino/optimizer/Codegen.class"),
                    "Rhino's compiler is never used");
            assertNull(artifact.getEntry("redis/clients/jedis/UnifiedJedis.class"), "Unused Jedis client");
            assertNull(artifact.getEntry("com/bencodez/votingplugin/snakeyaml/Yaml.class"), "Second SnakeYAML copy");
        }
    }

    @Test
    void trimmedLibrariesStillWorkFromThePackagedJar(@TempDir Path directory) throws Exception {
        Files.writeString(directory.resolve("LibraryProbe.java"), """
                import com.bencodez.simpleapi.configurate.yaml.YamlConfigurationLoader;
                import com.bencodez.simpleapi.configurate.yaml.internal.snakeyaml.*;
                import com.bencodez.votingplugin.simpleapi.hikari.*;
                import org.eclipse.paho.client.mqttv3.*;
                import org.eclipse.paho.client.mqttv3.persist.MqttDefaultFilePersistence;

                public final class LibraryProbe {
                    static void check(boolean passed, String what) {
                        if (!passed) throw new AssertionError(what);
                    }

                    public static void yaml(java.nio.file.Path folder) throws Exception {
                        var loader = YamlConfigurationLoader.builder().path(folder.resolve("probe.yml")).build();
                        var node = loader.load();
                        node.node("Votes", "Amount").set(5);
                        node.node("Votes", "Enabled").set(true);
                        node.node("Commands").setList(String.class, java.util.List.of("say a", "say 'b'"));
                        loader.save(node);
                        var read = loader.load();
                        check(read.node("Votes", "Amount").getInt() == 5 && read.node("Votes", "Enabled").getBoolean()
                                && read.node("Commands").getList(String.class).equals(java.util.List.of("say a", "say 'b'")),
                                "Configurate round trip");
                    }

                    public static void comments(java.nio.file.Path folder) {
                        var load = new LoaderOptions();
                        load.setProcessComments(true);
                        var dump = new DumperOptions();
                        dump.setProcessComments(true);
                        var text = new java.io.StringWriter();
                        var yaml = new Yaml(load, dump);
                        yaml.serialize(yaml.compose(new java.io.StringReader("# note\\nKey: 'v' # end\\nList:\\n- 1\\n")), text);
                        check(text.toString().equals("# note\\nKey: 'v' # end\\nList:\\n- 1\\n"), "Comments: " + text);
                    }

                    public static void hikari(java.nio.file.Path folder) {
                        var properties = new java.util.Properties();
                        properties.setProperty("maximumPoolSize", "3");
                        properties.setProperty("jdbcUrl", "jdbc:none:probe");
                        var copy = new HikariConfig();
                        new HikariConfig(properties).copyStateTo(copy);
                        check(copy.getMaximumPoolSize() == 3 && "jdbc:none:probe".equals(copy.getJdbcUrl()), "Hikari");
                    }

                    public static void mqtt(java.nio.file.Path folder) throws Exception {
                        for (String scheme : new String[] { "tcp", "ssl", "ws", "wss" }) {
                            var client = new MqttAsyncClient(scheme + "://127.0.0.1:1", "probe",
                                    new MqttDefaultFilePersistence(folder.toString()));
                            try {
                                client.connect(new MqttConnectOptions()).waitForCompletion(5000);
                                check(false, "Nothing listens on port 1");
                            } catch (MqttException refused) {
                                check(refused.getReasonCode() == MqttException.REASON_CODE_SERVER_CONNECT_ERROR
                                        && refused.getMessage().equals("Unable to connect to server"),
                                        scheme + ": " + refused);
                            } finally {
                                client.close(true);
                            }
                        }
                    }
                }
                """);
        var compiler = ToolProvider.getSystemJavaCompiler();
        StringWriter diagnostics = new StringWriter();
        Path untrimmed = untrimmedJar();
        try (var files = compiler.getStandardFileManager(null, null, StandardCharsets.UTF_8)) {
            // Compile against the full libraries, so a missing part shows up when the trimmed JAR runs it.
            assertTrue(compiler.getTask(diagnostics, files, null, java.util.List.of("--release", "21", "-proc:none",
                    "-classpath", untrimmed.toString(), "-d", directory.toString()), null,
                    files.getJavaFileObjects(directory.resolve("LibraryProbe.java").toFile())).call(),
                    diagnostics.toString());
        }
        URL platformSlf4j = org.slf4j.Logger.class.getProtectionDomain().getCodeSource().getLocation();
        try (URLClassLoader loader = new URLClassLoader(new URL[] { directory.toUri().toURL(),
                packagedJar().toUri().toURL(), platformSlf4j }, ClassLoader.getPlatformClassLoader())) {
            Class<?> probe = loader.loadClass("LibraryProbe");
            org.junit.jupiter.api.Assertions.assertAll(java.util.stream.Stream
                    .of("yaml", "comments", "hikari", "mqtt").map(name -> () -> {
                        try {
                            probe.getMethod(name, Path.class).invoke(null, directory);
                        } catch (java.lang.reflect.InvocationTargetException failure) {
                            throw new AssertionError(name + ": " + failure.getCause(), failure.getCause());
                        }
                    }));
        }
    }

    @Test
    void trimmingLeavesEveryOtherFileUnchanged() throws Exception {
        try (JarFile before = new JarFile(untrimmedJar().toFile());
                JarFile after = new JarFile(packagedJar().toFile())) {
            for (JarEntry entry : java.util.Collections.list(before.entries())) {
                String name = entry.getName();
                boolean trimmed = trimmed(name) || name.startsWith("org/jetbrains/annotations/")
                        || name.startsWith("org/intellij/lang/annotations/");
                if (entry.isDirectory() || trimmed && name.endsWith(".class")) continue;
                assertNotNull(after.getEntry(name), "Trimming removed " + name);
                try (var expected = before.getInputStream(entry);
                        var actual = after.getInputStream(after.getEntry(name))) {
                    assertArrayEquals(expected.readAllBytes(), actual.readAllBytes(), name);
                }
            }
        }
    }

    @Test
    void packagedScriptParserHandlesValidAndInvalidScripts() throws Exception {
        URL jar = packagedJar().toUri().toURL();
        URL bukkit = org.bukkit.OfflinePlayer.class.getProtectionDomain().getCodeSource().getLocation();
        try (URLClassLoader loader = new URLClassLoader(new URL[] { jar, bukkit },
                ClassLoader.getPlatformClassLoader())) {
            var bind = loader.loadClass("com.bencodez.votingplugin.advancedcore.api.javascript.JavascriptPlaceholderBinder")
                    .getDeclaredMethod("bind", String.class, java.util.function.Function.class,
                            java.util.function.BiConsumer.class);
            bind.setAccessible(true);
            java.util.function.Function<String, String> resolver = name -> "Ben";
            java.util.function.BiConsumer<String, Object> ignore = (name, value) -> { };
            assertEquals("/a/g.test(`Ben`) || 'Ben' == \"Ben\"; // %name%",
                    bind.invoke(null, "/a/g.test(`%name%`) || '%name%' == \"%name%\"; // %name%", resolver, ignore));
            var failure = assertThrows(java.lang.reflect.InvocationTargetException.class,
                    () -> bind.invoke(null, "if ( %name%", resolver, ignore));
            assertEquals("Unable to safely parse JavaScript containing placeholders: "
                    + "missing ) after condition (AdvancedCore#1)", failure.getCause().getMessage());
        }
    }

    private static boolean sqlitePayload(String name) {
        String path = "/" + name.toLowerCase(java.util.Locale.ROOT);
        return path.contains("/org/sqlite/") || path.startsWith("/meta-inf/maven/org.xerial/sqlite-jdbc/")
                || path.endsWith("/sqlite/jdbc.class") || path.endsWith("/sqlitejdbcloader.class")
                || path.endsWith("/libsqlitejdbc.so") || path.endsWith("/libsqlitejdbc.dylib")
                || path.endsWith("/sqlitejdbc.dll")
                || (path.endsWith(".jar") && path.contains("sqlite"));
    }

    @Test
    void rejectsSqliteNativesAtTheArchiveRoot(@TempDir Path directory) throws Exception {
        Path archive = directory.resolve("plugin.jar");
        for (String name : Arrays.asList("libsqlitejdbc.so", "libsqlitejdbc.dylib", "sqlitejdbc.dll")) {
            try (JarOutputStream output = new JarOutputStream(Files.newOutputStream(archive))) {
                output.putNextEntry(new JarEntry(name));
                output.closeEntry();
            }
            try (JarFile artifact = new JarFile(archive.toFile())) {
                AssertionError failure = assertThrows(AssertionError.class, () -> assertNoBundledSqlite(artifact));
                assertTrue(failure.getMessage().contains(name));
            }
        }
    }

    private static void assertNoBundledSqlite(JarFile artifact) throws Exception {
        for (var entry : java.util.Collections.list(artifact.entries())) {
            assertFalse(sqlitePayload(entry.getName()), "SQLite payload must not be bundled: " + entry.getName());
            if (entry.isDirectory()) continue;
            if (entry.getName().equals("META-INF/services/java.sql.Driver")) {
                try (var stream = artifact.getInputStream(entry)) {
                    assertFalse(new String(stream.readAllBytes(), StandardCharsets.UTF_8).contains("org.sqlite.JDBC"),
                            "SQLite service providers belong to the external runtime");
                }
            }
            if (entry.getName().toLowerCase(java.util.Locale.ROOT).endsWith(".jar")) {
                try (var nested = new java.util.zip.ZipInputStream(artifact.getInputStream(entry))) {
                    for (var child = nested.getNextEntry(); child != null; child = nested.getNextEntry()) {
                        assertFalse(sqlitePayload(child.getName()), "Nested SQLite payload: " + entry.getName()
                                + "!/" + child.getName());
                        assertFalse(child.getName().toLowerCase(java.util.Locale.ROOT).endsWith(".jar"),
                                "Nested archives must be explicitly reviewed rather than conceal dependencies");
                        if (child.getName().equals("META-INF/services/java.sql.Driver")) {
                            assertFalse(new String(nested.readAllBytes(), StandardCharsets.UTF_8)
                                    .contains("org.sqlite.JDBC"), "Nested SQLite JDBC service provider");
                        }
                    }
                }
            }
        }
    }

    @Test
    void artifactSizeTargetWarnsWithoutRejectingOversizedArtifacts() {
        ByteArrayOutputStream output = new ByteArrayOutputStream();
        try (PrintStream report = new PrintStream(output, true, StandardCharsets.UTF_8)) {
            warnIfArtifactExceedsSizeTarget(ARTIFACT_SIZE_TARGET_BYTES, report);
            assertTrue(output.toString(StandardCharsets.UTF_8).isEmpty());
            warnIfArtifactExceedsSizeTarget(ARTIFACT_SIZE_TARGET_BYTES + 1, report);
            String warning = output.toString(StandardCharsets.UTF_8);
            assertTrue(warning.contains("[WARNING]"));
            assertTrue(warning.contains("10 MiB size target"));
            assertTrue(warning.contains("does not fail the build"));
        }
    }

    private static void warnIfArtifactExceedsSizeTarget(long artifactBytes, PrintStream output) {
        if (artifactBytes > ARTIFACT_SIZE_TARGET_BYTES) {
            output.printf("[WARNING] VotingPlugin downloadable artifact exceeds the 10 MiB size target: %,d bytes. "
                    + "Review dependency growth; this warning does not fail the build.%n", artifactBytes);
        }
    }

    @Test
    void packagedNeoForgeRuntimeStartsWithExternalSqliteOnly(@TempDir Path directory) throws Exception {
        URL jar = packagedJar().toUri().toURL();
        URL platformSlf4j = org.slf4j.Logger.class.getProtectionDomain().getCodeSource().getLocation();
        URL externalDriver = org.sqlite.JDBC.class.getProtectionDomain().getCodeSource().getLocation();
        assertFalse(jar.equals(externalDriver));
        try (URLClassLoader loader = new URLClassLoader(new URL[] { jar, platformSlf4j, externalDriver },
                ClassLoader.getPlatformClassLoader())) {
            Class<?> driver = Class.forName("org.sqlite.JDBC", false, loader);
            assertEquals(externalDriver, driver.getProtectionDomain().getCodeSource().getLocation());
            Class<?> runtime = Class.forName("com.bencodez.votingplugin.neoforge.NeoForgeRuntime", true, loader);
            try (AutoCloseable instance = (AutoCloseable) runtime.getMethod("start", Path.class).invoke(null, directory)) {
                assertTrue(Files.isRegularFile(directory.resolve("VotingPlugin.db")));
            }
        }
    }

    @Test
    void packagedNeoForgeWithoutSqliteFailsBeforeDatabaseCreation(@TempDir Path directory) throws Exception {
        URL jar = packagedJar().toUri().toURL();
        URL platformSlf4j = org.slf4j.Logger.class.getProtectionDomain().getCodeSource().getLocation();
        try (URLClassLoader loader = new URLClassLoader(new URL[] { jar, platformSlf4j },
                ClassLoader.getPlatformClassLoader())) {
            assertThrows(ClassNotFoundException.class, () -> Class.forName("org.sqlite.JDBC", false, loader));
            Class<?> runtime = Class.forName("com.bencodez.votingplugin.neoforge.NeoForgeRuntime", true, loader);
            var failure = assertThrows(java.lang.reflect.InvocationTargetException.class,
                    () -> runtime.getMethod("start", Path.class).invoke(null, directory));
            assertTrue(failure.getCause() instanceof java.io.IOException);
            assertTrue(failure.getCause().getMessage().contains("SQLite JDBC is unavailable"));
            assertFalse(Files.exists(directory.resolve("VotingPlugin.db")));
        }
    }

    @Test
    void packagedRedisClientLinksWithModuleApis() throws Exception {
        URL jar = untrimmedJar().toUri().toURL();
        URL platformSlf4j = org.slf4j.Logger.class.getProtectionDomain().getCodeSource().getLocation();
        try (URLClassLoader loader = new URLClassLoader(new URL[] { jar, platformSlf4j },
                ClassLoader.getPlatformClassLoader())) {
            Class<?> redisClient = Class.forName("redis.clients.jedis.RedisClient", true, loader);
            try (AutoCloseable client = (AutoCloseable) redisClient.getMethod("create").invoke(null)) {
                assertTrue(Class.forName("redis.clients.jedis.UnifiedJedis", true, loader).isInstance(client));
            }
        }
    }

    @Test
    void neoForgeMysqlUsesTheExternalDriver() throws Exception {
        try (JarFile artifact = new JarFile(packagedJar().toFile())) {
            assertTrue(artifact.stream().map(JarEntry::getName).noneMatch(name -> name.startsWith("com/mysql/")
                    || name.contains("/mariadb/") || name.equals("META-INF/services/java.sql.Driver")),
                    "MySQLDriver supplies the database drivers");
        }
        URL platformSlf4j = org.slf4j.Logger.class.getProtectionDomain().getCodeSource().getLocation();
        URL driver = com.mysql.cj.jdbc.Driver.class.getProtectionDomain().getCodeSource().getLocation();
        try (URLClassLoader loader = new URLClassLoader(new URL[] {packagedJar().toUri().toURL(), platformSlf4j, driver},
                ClassLoader.getPlatformClassLoader())) {
            Class<?> settings = Class.forName(
                    "com.bencodez.votingplugin.neoforge.NeoForgeProxyTransportConfiguration$Mysql", true, loader);
            var constructor = settings.getDeclaredConstructors()[0];
            constructor.setAccessible(true);
            Object configuration = constructor.newInstance("db.example", 3306, "fixture", "", "", false, false, 1);
            Class<?> source = Class.forName("com.bencodez.votingplugin.neoforge.NeoForgeMysqlDataSource", true, loader);
            var open = source.getDeclaredMethod("open", settings);
            open.setAccessible(true);
            try (AutoCloseable pool = (AutoCloseable) open.invoke(null, configuration)) {
                assertNotNull(pool);
            }
        }
    }

    @Test
    void packagedProxySqlDriverSelectionKeepsExternalMariaDbIdentity() throws Exception {
        // Shade must not rewrite the driver name in plugin or shaded SDK classes.
        try (URLClassLoader loader = new URLClassLoader(new URL[] {packagedJar().toUri().toURL()},
                ClassLoader.getPlatformClassLoader())) {
            Class<?> installer = Class.forName(
                    "com.bencodez.votingplugin.proxy.velocity.VelocityDatabaseDriverInstaller", true, loader);
            var field = installer.getDeclaredField("MARIADB");
            field.setAccessible(true);
            assertTrue("org.mariadb.jdbc.Driver".equals(field.get(null)),
                    "Velocity must probe the external MariaDB driver");
        }
        try (JarFile artifact = new JarFile(packagedJar().toFile())) {
            for (String path : new String[] {
                    "com/bencodez/votingplugin/simpleapi/sql/mysql/ConnectionManager.class",
                    "com/bencodez/votingplugin/control/NetworkHealthStorageFacts.class"}) {
                var entry = artifact.getEntry(path);
                assertNotNull(entry, "Missing packaged driver-selection class: " + path);
                String bytes = new String(artifact.getInputStream(entry).readAllBytes(), StandardCharsets.ISO_8859_1);
                assertTrue(bytes.contains("org.mariadb.jdbc.Driver"),
                        "Proxy SQL must retain the external MariaDB driver identity: " + path);
            }
        }
    }

    @Test
    void packagedJedisUsesTheResolvedClientRatherThanAnEmbeddedProducerCopy() throws Exception {
        Path selected = Path.of(redis.clients.jedis.Jedis.class.getProtectionDomain()
                .getCodeSource().getLocation().toURI());
        try (JarFile dependency = new JarFile(selected.toFile());
                JarFile artifact = new JarFile(untrimmedJar().toFile())) {
            // MultiDbClient differs across the 8.0.1/8.0.2 patch boundary; Jedis alone does not.
            for (String name : java.util.List.of("redis/clients/jedis/Jedis.class",
                    "redis/clients/jedis/JedisPool.class", "redis/clients/jedis/MultiDbClient.class")) {
                assertNotNull(dependency.getEntry(name), "Missing resolved client API: " + name);
                assertNotNull(artifact.getEntry(name), "Missing packaged client API: " + name);
                assertEquals(1L, artifact.stream().filter(entry -> entry.getName().equals(name)).count(),
                        "Duplicate packaged client: " + name);
                try (var expected = dependency.getInputStream(dependency.getEntry(name));
                        var actual = artifact.getInputStream(artifact.getEntry(name))) {
                    assertArrayEquals(expected.readAllBytes(), actual.readAllBytes(),
                            "A producer's embedded client must not shadow the resolved dependency: " + name);
                }
            }
        }
    }

    @Test
    void packagedSimpleApiRedisHandlerUsesTheSelectedClientWithoutMavenDependencies(@TempDir Path directory)
            throws Exception {
        assertRedisHandlerLinks(packagedJar(),
                "com.bencodez.votingplugin.simpleapi.servercomm.redis.RedisHandler", directory);
    }

    @Test
    void publishedProducerArtifactsRetainLegacyRedisApisAndLinkTheirHandlers(@TempDir Path directory) throws Exception {
        var resources = PackagedArtifactTest.class.getClassLoader()
                .getResources("com/bencodez/simpleapi/servercomm/redis/RedisHandler.class");
        java.util.Set<URL> producers = new java.util.LinkedHashSet<>();
        while (resources.hasMoreElements()) {
            URL resource = resources.nextElement();
            assertEquals("jar", resource.getProtocol(), "Producer verification requires actual dependency JARs");
            var connection = (java.net.JarURLConnection) resource.openConnection();
            connection.setUseCaches(false);
            producers.add(connection.getJarFileURL());
        }
        assertEquals(2, producers.size(), "Verify both the normal AdvancedCore and direct SimpleAPI artifacts");
        int index = 0;
        URL platformSlf4j = org.slf4j.Logger.class.getProtectionDomain().getCodeSource().getLocation();
        for (URL producer : producers) {
            try (URLClassLoader loader = new URLClassLoader(new URL[] { producer, platformSlf4j },
                    ClassLoader.getPlatformClassLoader())) {
                Class<?> endpoint = Class.forName("redis.clients.jedis.HostAndPort", true, loader);
                Class<?> config = Class.forName("redis.clients.jedis.JedisClientConfig", true, loader);
                Class.forName("redis.clients.jedis.JedisPooled", true, loader).getConstructor(endpoint, config);
                Class.forName("redis.clients.jedis.JedisSentineled", true, loader)
                        .getConstructor(String.class, config, java.util.Set.class, config);
                Class.forName("redis.clients.jedis.UnifiedJedis", true, loader).getConstructor(endpoint, config);
            }
            assertRedisHandlerLinks(Path.of(producer.toURI()), "com.bencodez.simpleapi.servercomm.redis.RedisHandler",
                    Files.createDirectory(directory.resolve("producer-" + index++)));
        }
    }

    private static void assertRedisHandlerLinks(Path artifact, String handlerName, Path directory) throws Exception {
        Path source = directory.resolve("PackagedRedisHandlerProbe.java");
        Files.writeString(source, """
                public final class PackagedRedisHandlerProbe
                        extends %s {
                    public PackagedRedisHandlerProbe(boolean tls) {
                        super("localhost", 0, "", "", 3, tls);
                    }
                    @Override public void debug(String message) { }
                    public Object listener() {
                        return createEnvelopeListener("synthetic", (channel, envelope) -> { });
                    }
                }
                """.formatted(handlerName));
        var compiler = ToolProvider.getSystemJavaCompiler();
        assertNotNull(compiler);
        StringWriter diagnostics = new StringWriter();
        try (var files = compiler.getStandardFileManager(null, null, StandardCharsets.UTF_8)) {
            assertTrue(compiler.getTask(diagnostics, files, null,
                    java.util.List.of("--release", "21", "-proc:none", "-classpath", artifact.toString(),
                            "-d", directory.toString()), null,
                    files.getJavaFileObjects(source.toFile())).call(), diagnostics.toString());
        }
        URL platformSlf4j = org.slf4j.Logger.class.getProtectionDomain().getCodeSource().getLocation();
        try (URLClassLoader loader = new URLClassLoader(new URL[] {
                directory.toUri().toURL(), artifact.toUri().toURL(), platformSlf4j },
                ClassLoader.getPlatformClassLoader())) {
            Class<?> probe = Class.forName("PackagedRedisHandlerProbe", true, loader);
            Class<?> handler = probe.getSuperclass();
            Class<?> configApi = Class.forName("redis.clients.jedis.JedisClientConfig", true, loader);
            Class<?> subscriber = Class.forName("redis.clients.jedis.JedisPubSub", true, loader);
            Class<?> jedis = Class.forName("redis.clients.jedis.Jedis", true, loader);
            jedis.getMethod("publish", String.class, String.class);
            jedis.getMethod("subscribe", subscriber, String[].class);
            var configField = handler.getDeclaredField("clientConfig");
            configField.setAccessible(true);
            var poolField = handler.getDeclaredField("publisherPool");
            poolField.setAccessible(true);
            for (boolean tls : new boolean[] { false, true }) {
                Object instance = probe.getConstructor(boolean.class).newInstance(tls);
                Object pool = poolField.get(instance);
                try {
                    Object config = configField.get(instance);
                    assertEquals(tls, configApi.getMethod("isSsl").invoke(config));
                    assertEquals(3, configApi.getMethod("getDatabase").invoke(config));
                    if (tls) {
                        var parameters = (javax.net.ssl.SSLParameters) configApi.getMethod("getSslParameters").invoke(config);
                        assertEquals("HTTPS", parameters.getEndpointIdentificationAlgorithm());
                    }
                    assertTrue(subscriber.isInstance(probe.getMethod("listener").invoke(instance)));
                    assertEquals(false, pool.getClass().getMethod("isClosed").invoke(pool));
                } finally {
                    // Constructors are lazy: no publish, subscribe or connection borrow is performed.
                    handler.getMethod("close").invoke(instance);
                }
                assertEquals(true, pool.getClass().getMethod("isClosed").invoke(pool));
            }
        }
    }

    @Test
    void packagedJdkTlsIdentityWorksWithoutExternalCrypto(@TempDir Path directory) throws Exception {
        URL jar = packagedJar().toUri().toURL();
        try (URLClassLoader loader = new URLClassLoader(new URL[] { jar }, ClassLoader.getPlatformClassLoader())) {
            Class<?> identityType = Class.forName(
                    "com.bencodez.votingplugin.simpleapi.servercomm.http.HttpTlsIdentity", true, loader);
            Object identity = identityType.getMethod("loadOrCreate", Path.class, String.class)
                    .invoke(null, directory, "localhost");
            assertNotNull(identityType.getMethod("serverContext").invoke(identity));
            Object issued = identityType.getMethod("issueClientCertificate", String.class)
                    .invoke(identity, "packaged-artifact-test");
            assertNotNull(issued.getClass().getMethod("certificate").invoke(issued));
            assertNotNull(issued.getClass().getMethod("pkcs12").invoke(issued));
            Class<?> credentialStoreType = Class.forName(
                    "com.bencodez.votingplugin.simpleapi.servercomm.http.HttpClientCredentialStore", true, loader);
            Path clientDirectory = directory.resolve("client");
            credentialStoreType.getMethod("save", Path.class, issued.getClass())
                    .invoke(null, clientDirectory, issued);
            assertNotNull(credentialStoreType.getMethod("load", Path.class).invoke(null, clientDirectory));
        }
    }

    @Test
    void mainProfilePreservesEveryUnrelatedEntry() throws Exception {
        org.junit.jupiter.api.Assumptions.assumeTrue(
                Boolean.getBoolean("votingplugin.testMainArtifact"), "Main profile is opt-in");
        assertPlatformSubset("votingplugin.mainJar", name ->
                name.startsWith("com/bencodez/votingplugin/neoforge/")
                        || name.equals("META-INF/neoforge.mods.toml"));
    }

    @Test
    void neoForgeProfileOnlyChangesPlatformDiscovery() throws Exception {
        org.junit.jupiter.api.Assumptions.assumeTrue(
                Boolean.getBoolean("votingplugin.testNeoForgeArtifact"), "NeoForge profile is opt-in");
        assertPlatformSubset("votingplugin.neoForgeJar", name ->
                name.equals("plugin.yml") || name.equals("bungee.yml")
                        || name.equals("velocity-plugin.json"));
    }

    private static void assertPlatformSubset(String property,
            java.util.function.Predicate<String> excluded) throws Exception {
        Path original = packagedJar();
        Path selected = Path.of(System.getProperty(property));
        assertTrue(Files.isRegularFile(selected), "Requested platform artifact must be produced");
        try (JarFile before = new JarFile(original.toFile()); JarFile after = new JarFile(selected.toFile())) {
            var expected = before.stream().filter(entry -> !excluded.test(entry.getName()))
                    .map(java.util.zip.ZipEntry::getName).collect(java.util.stream.Collectors.toSet());
            var entries = after.stream().map(java.util.zip.ZipEntry::getName).toList();
            assertEquals(entries.size(), new java.util.HashSet<>(entries).size());
            assertEquals(expected, new java.util.HashSet<>(entries));
            String version = new String(after.getInputStream(after.getEntry("votingpluginversion.yml"))
                    .readAllBytes(), StandardCharsets.UTF_8);
            assertFalse(version.contains("${build.profile.id}"), "Profile metadata must be resolved");
            for (String name : expected) {
                try (var input = before.getInputStream(before.getEntry(name));
                        var output = after.getInputStream(after.getEntry(name))) {
                    byte[] retained = output.readAllBytes();
                    assertArrayEquals(input.readAllBytes(), retained, name);
                    if (property.equals("votingplugin.mainJar") && name.endsWith(".class")) {
                        assertFalse(new String(retained, StandardCharsets.ISO_8859_1)
                                .contains("com/bencodez/votingplugin/neoforge/"),
                                "Retained classes must not link to the removed adapter: " + name);
                    }
                }
            }
            assertEquals(before.getComment(), after.getComment());
            assertNotNull(after.getManifest());
        }
        try (var input = new java.util.jar.JarInputStream(Files.newInputStream(selected))) {
            assertNotNull(input.getManifest(), "Streaming readers must see the original manifest");
        }
    }

    /** The shaded JAR as it was before unused library code was removed. */
    private static Path untrimmedJar() {
        packagedJar();
        return Path.of(System.getProperty("votingplugin.untrimmedJar"));
    }

    private static Path packagedJar() {
        String configured = System.getProperty("votingplugin.packagedJar");
        assumeTrue(configured != null, "Packaged artifact is available only in the package lifecycle");
        Path artifact = Path.of(configured).toAbsolutePath().normalize();
        assertTrue(Files.isRegularFile(artifact), "Missing packaged artifact: " + artifact);
        return artifact;
    }
}
