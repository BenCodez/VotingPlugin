# Drops unused code from the bundled libraries listed here and in the pom's "libraries" property.
# Everything else is a root here, and the build restores its original bytes afterwards.
-dontobfuscate
-dontoptimize
-dontwarn **
-dontnote **
-ignorewarnings
-keepattributes !LocalVariableTable,!LocalVariableTypeTable,**
-keep class !com.bencodez.votingplugin.advancedcore.rhino.**,!org.mozilla.classfile.**,!redis.clients.**,!org.json.**,!org.eclipse.paho.**,!org.apache.commons.pool2.**,!com.bencodez.votingplugin.simpleapi.hikari.**,!com.bencodez.simpleapi.configurate.**,!com.bencodez.simpleapi.geantyref.**,** { *; }

# Code that is only reached by name.
-keepclassmembers enum ** { public static **[] values(); public static ** valueOf(java.lang.String); }
-keep class * implements org.eclipse.paho.client.mqttv3.spi.NetworkModuleFactory { *; }
-keep class org.eclipse.paho.client.mqttv3.logging.JSR47Logger { *; }
-keep class org.eclipse.paho.client.mqttv3.internal.ResourceBundleCatalog { *; }
-keep class org.apache.commons.pool2.impl.DefaultEvictionPolicy { *; }
-keep interface org.apache.commons.pool2.impl.*MXBean { *; }
-keep interface com.bencodez.votingplugin.simpleapi.hikari.*MXBean { *; }
-keep class com.bencodez.votingplugin.simpleapi.hikari.HikariConfig { *; }
-keep class com.bencodez.votingplugin.simpleapi.hikari.HikariDataSource { *; }
-if class com.bencodez.simpleapi.configurate.loader.ConfigurationFormats
-keep class * implements com.bencodez.simpleapi.configurate.loader.ConfigurationFormat { *; }
