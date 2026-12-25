# Drops unused code from the bundled Rhino, Jedis and org.json only.
# Everything else is a root here, and the build restores its original bytes afterwards.
-dontobfuscate
-dontoptimize
-dontwarn **
-dontnote **
-ignorewarnings
-keepattributes !LocalVariableTable,!LocalVariableTypeTable,**
-keep class !com.bencodez.votingplugin.advancedcore.rhino.**,!redis.clients.**,!org.json.**,!org.mozilla.classfile.**,** { *; }
