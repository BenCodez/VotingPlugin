package com.bencodez.votingplugin.tests.neoforge;

import com.bencodez.votingplugin.tests.support.ReflectiveAccess;
import com.bencodez.votingplugin.neoforge.*;
import com.bencodez.votingplugin.neoforge.NeoForgeRuntime.*;
import java.io.IOException;
import java.nio.file.Path;
import java.nio.file.Files;
import java.time.Clock;

/** Typed test-only access to package-private NeoForgeRuntime seams. */
@SuppressWarnings({"unchecked", "rawtypes"})
public final class NeoForgeRuntimeAccess {
    public static final String USER_TABLE_NAME = (String) ReflectiveAccess.field("com.bencodez.votingplugin.neoforge.NeoForgeRuntime", "USER_TABLE_NAME");
    private NeoForgeRuntimeAccess() { }
    private static boolean nativePrepared;

    /** Build-owned storage survives per-test TempDir cleanup while this fork owns the native. */
    public static Path nativeDirectory() throws IOException {
        try {
            return Path.of(NeoForgeRuntimeAccess.class.getProtectionDomain().getCodeSource().getLocation().toURI())
                    .getParent().resolve("unit-test-native-libraries");
        } catch (java.net.URISyntaxException failure) {
            throw new IOException("Unable to resolve test native directory", failure);
        }
    }

    /** Explicit selections are loaded in place rather than extracted into test-owned storage. */
    public static boolean usesConfiguredNative() {
        String name = System.getProperty("org.sqlite.lib.name");
        return System.getProperty("org.sqlite.lib.path") != null
                || (name != null && !name.equals(System.mapLibraryName("sqlitejdbc")));
    }

    public static synchronized void prepareNativeForTestFork() throws IOException {
        if (!nativePrepared) {
            com.bencodez.votingplugin.util.SqliteNativeLibrary.ensureAvailable(nativeDirectory());
            Files.createDirectories(nativeDirectory());
            Files.writeString(nativeDirectory().resolve("owner.pid"), Long.toString(ProcessHandle.current().pid()));
            nativePrepared = true;
        }
    }

    public static NeoForgeRuntime start(Path directory) throws IOException { prepareNativeForTestFork(); return (NeoForgeRuntime) ReflectiveAccess.call("com.bencodez.votingplugin.neoforge.NeoForgeRuntime", null, "start", new String[]{"Path"}, new Object[]{directory}); }
    public static NeoForgeRuntime start(Path directory, Clock clock) throws IOException { prepareNativeForTestFork(); return (NeoForgeRuntime) ReflectiveAccess.call("com.bencodez.votingplugin.neoforge.NeoForgeRuntime", null, "start", new String[]{"Path", "Clock"}, new Object[]{directory, clock}); }
    public static NeoForgeRuntime start(Path directory, Object server) throws IOException { prepareNativeForTestFork(); return (NeoForgeRuntime) ReflectiveAccess.call("com.bencodez.votingplugin.neoforge.NeoForgeRuntime", null, "start", new String[]{"Path", "Object"}, new Object[]{directory, server}); }
    public static RuntimeException closeAll(Runnable... steps) { return (RuntimeException) ReflectiveAccess.call("com.bencodez.votingplugin.neoforge.NeoForgeRuntime", null, "closeAll", new String[]{"Runnable[]"}, new Object[]{steps}); }
}
