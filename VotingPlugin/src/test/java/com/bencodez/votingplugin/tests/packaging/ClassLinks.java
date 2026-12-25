package com.bencodez.votingplugin.tests.packaging;

import java.io.ByteArrayInputStream;
import java.io.DataInputStream;
import java.io.IOException;
import java.lang.invoke.MethodType;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.function.Predicate;
import java.util.jar.JarFile;
import java.util.regex.Pattern;

/** Reads class files in a JAR to find references to classes, methods or fields that it no longer contains. */
final class ClassLinks {
    private record ClassFile(Set<String> parents, Set<String> members, Set<String> classes,
            Set<String[]> references) { }

    private final Map<String, ClassFile> files = new HashMap<>();

    ClassLinks(JarFile jar) throws IOException {
        for (var entry : java.util.Collections.list(jar.entries())) {
            if (!entry.getName().endsWith(".class")) continue;
            try (var stream = jar.getInputStream(entry)) {
                read(stream.readAllBytes());
            }
        }
    }

    /** Missing targets among the owners selected by the filter, each with one class that uses it. */
    Set<String> missing(Predicate<String> owners) {
        Set<String> missing = new TreeSet<>();
        files.forEach((user, file) -> {
            for (String name : file.classes()) {
                if (owners.test(name) && !files.containsKey(name)) missing.add(name + " used by " + user);
            }
            for (String[] reference : file.references()) {
                if (owners.test(reference[0]) && files.containsKey(reference[0])
                        && !declares(reference[0], reference[1])) {
                    missing.add(reference[0] + "." + reference[1] + " used by " + user);
                }
            }
        });
        return missing;
    }

    /** Enums whose values() method is gone although the class is still there. */
    Set<String> enumsWithoutValues() {
        Set<String> broken = new TreeSet<>();
        files.forEach((name, file) -> {
            if (file.parents().contains("java/lang/Enum")
                    && !file.members().contains("values()[L" + name + ";")) broken.add(name);
        });
        return broken;
    }

    private boolean declares(String owner, String member) {
        ClassFile file = files.get(owner);
        if (file == null) return declaredOutside(owner, member);
        if (file.members().contains(member)) return true;
        // Constructors are not inherited.
        return !member.startsWith("<init>") && file.parents().stream().anyMatch(parent -> declares(parent, member));
    }

    private static boolean declaredOutside(String owner, String member) {
        Class<?> type;
        try {
            type = Class.forName(owner.replace('/', '.'), false, ClassLoader.getPlatformClassLoader());
        } catch (ClassNotFoundException platformApi) {
            return true; // Supplied by the server, so its members are unknown here.
        }
        for (Class<?> next = type; next != null; next = next.getSuperclass()) {
            if (declaredByJdk(next, member)) return true;
        }
        return false;
    }

    private static boolean declaredByJdk(Class<?> type, String member) {
        for (var method : type.getDeclaredMethods()) {
            if (member.equals(method.getName() + MethodType.methodType(method.getReturnType(),
                    method.getParameterTypes()).toMethodDescriptorString())) return true;
        }
        for (var field : type.getDeclaredFields()) {
            if (member.equals(field.getName() + field.getType().descriptorString())) return true;
        }
        for (Class<?> parent : type.getInterfaces()) {
            if (declaredByJdk(parent, member)) return true;
        }
        return false;
    }

    private static void addTypes(String descriptor, Set<String> classes) {
        var types = DESCRIPTOR_TYPE.matcher(descriptor);
        while (types.find()) classes.add(types.group(1));
    }

    private static final Pattern DESCRIPTOR_TYPE = Pattern.compile("L([^;]+);");

    private void read(byte[] bytes) throws IOException {
        DataInputStream in = new DataInputStream(new ByteArrayInputStream(bytes));
        in.skipBytes(8);
        int size = in.readUnsignedShort();
        String[] text = new String[size];
        int[][] pool = new int[size][];
        for (int i = 1; i < size; i++) {
            int tag = in.readUnsignedByte();
            switch (tag) {
                case 1 -> text[i] = in.readUTF();
                case 3, 4 -> in.skipBytes(4);
                case 5, 6 -> { in.skipBytes(8); i++; }
                case 7, 8, 16, 19, 20 -> pool[i] = new int[] { tag, in.readUnsignedShort() };
                case 9, 10, 11, 12, 17, 18 ->
                    pool[i] = new int[] { tag, in.readUnsignedShort(), in.readUnsignedShort() };
                case 15 -> in.skipBytes(3);
                default -> throw new IOException("Unknown constant " + tag);
            }
        }
        in.readUnsignedShort();
        String name = text[pool[in.readUnsignedShort()][1]];
        Set<String> parents = new HashSet<>();
        int parent = in.readUnsignedShort();
        if (parent != 0) parents.add(text[pool[parent][1]]);
        for (int i = in.readUnsignedShort(); i > 0; i--) parents.add(text[pool[in.readUnsignedShort()][1]]);
        Set<String> members = new HashSet<>();
        Set<String> classes = new HashSet<>();
        for (int kind = 0; kind < 2; kind++) {
            for (int i = in.readUnsignedShort(); i > 0; i--) {
                in.readUnsignedShort();
                String member = text[in.readUnsignedShort()];
                String descriptor = text[in.readUnsignedShort()];
                members.add(member + descriptor);
                addTypes(descriptor, classes);
                for (int j = in.readUnsignedShort(); j > 0; j--) {
                    in.readUnsignedShort();
                    in.skipNBytes(in.readInt());
                }
            }
        }
        Set<String[]> references = new HashSet<>();
        for (int[] entry : pool) {
            if (entry == null) continue;
            if (entry[0] == 7) {
                String type = text[entry[1]];
                if (type.startsWith("[")) addTypes(type, classes);
                else classes.add(type);
            }
            if (entry[0] == 12) addTypes(text[entry[2]], classes);
            if (entry[0] == 16) addTypes(text[entry[1]], classes);
            if (entry[0] >= 9 && entry[0] <= 11) {
                int[] member = pool[entry[2]];
                references.add(new String[] { text[pool[entry[1]][1]], text[member[1]] + text[member[2]] });
            }
        }
        files.put(name, new ClassFile(parents, members, classes, references));
    }
}
