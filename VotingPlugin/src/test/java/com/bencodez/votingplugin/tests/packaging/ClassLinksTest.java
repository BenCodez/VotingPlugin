package com.bencodez.votingplugin.tests.packaging;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.jar.JarFile;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

import javax.tools.ToolProvider;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

class ClassLinksTest {
    @TempDir
    Path directory;

    @Test
    void reportsRemovedMethodOnClassWithJdkParent() throws Exception {
        Path full = compile("full", "package lib; public class Tool implements java.io.Closeable {"
                + " public void close() { } public void used() { } }", USER);
        Path cut = compile("cut", "package lib; public class Tool implements java.io.Closeable {"
                + " public void close() { } }");
        assertEquals(Set.of(), missing(full));
        Files.copy(full.resolve("User.class"), cut.resolve("User.class"));
        assertEquals(Set.of("lib/Tool.used()V used by User"), missing(cut));
    }

    @Test
    void reportsRemovedConstructorInsteadOfFindingTheParents() throws Exception {
        Path full = compile("full", "package lib; public class Tool { public void used() { } }", USER);
        Path cut = compile("cut", "package lib; public class Tool { public Tool(int size) { } public void used() { } }");
        Files.copy(full.resolve("User.class"), cut.resolve("User.class"));
        assertEquals(Set.of("lib/Tool.<init>()V used by User"), missing(cut));
    }

    @Test
    void acceptsMethodsInheritedFromTheJdk() throws Exception {
        Path full = compile("full", "package lib; public class Tool extends java.util.ArrayList<String> { }",
                "class User { int run(lib.Tool tool) { tool.add(\"a\"); tool.stream(); tool.getClass(); return tool.size(); } }");
        assertEquals(Set.of(), missing(full));
    }

    @Test
    void reportsRemovedTypesUsedOnlyInDescriptorsOrArrays() throws Exception {
        Path full = compile("full", "package lib; public class Tool { }",
                "class User { lib.Tool field; }",
                "abstract class Caller { abstract int[] run(lib.Tool[] tools, int count); }",
                "class Maker { Object run() { return new lib.Tool[1][1]; } }");
        assertEquals(Set.of(), missing(full));
        Files.delete(full.resolve("lib/Tool.class"));
        assertEquals(Set.of("lib/Tool used by Caller", "lib/Tool used by Maker", "lib/Tool used by User"),
                missing(full));
    }

    private static final String USER = "class User { void run() { new lib.Tool().used(); } }";

    private Set<String> missing(Path classes) throws Exception {
        Path jar = Files.createTempFile(directory, "links", ".jar");
        try (var out = new ZipOutputStream(Files.newOutputStream(jar)); var files = Files.walk(classes)) {
            for (Path file : files.filter(path -> path.toString().endsWith(".class")).toList()) {
                out.putNextEntry(new ZipEntry(classes.relativize(file).toString().replace('\\', '/')));
                out.write(Files.readAllBytes(file));
            }
        }
        try (JarFile opened = new JarFile(jar.toFile())) {
            return new ClassLinks(opened).missing(name -> name.startsWith("lib/"));
        }
    }

    private Path compile(String name, String... sources) throws Exception {
        Path output = Files.createDirectories(directory.resolve(name));
        List<String> arguments = new ArrayList<>(List.of("-proc:none", "-d", output.toString()));
        for (int i = 0; i < sources.length; i++) {
            Path folder = Files.createDirectories(directory.resolve(name + "-source" + i));
            Path file = folder.resolve(i == 0 ? "Tool.java" : "Source.java");
            arguments.add(Files.writeString(file, sources[i], StandardCharsets.UTF_8).toString());
        }
        assertTrue(ToolProvider.getSystemJavaCompiler().run(null, null, null, arguments.toArray(String[]::new)) == 0);
        return output;
    }
}
