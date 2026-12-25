# JAR packaging contract

VotingPlugin consumes AdvancedCore's normal artifact and applies a narrow
artifact-specific filter so both the currently published SNAPSHOT and the
coordinated slimmer successor produce the same dependency ownership. VotingPlugin
directly declares the Jedis and Paho libraries used by its Redis and MQTT
transports. Gson is platform-supplied and is therefore `provided`.

AdvancedCore already contains the relocated Rhino implementation needed by its
JavaScript support, so VotingPlugin excludes the second unrelocated Rhino
dependency. SimpleAPI's HTTP identity uses the JDK cryptography APIs, so the
downloadable plugin does not bundle Bouncy Castle.

The package phase runs `PackagedArtifactTest` after shading. It opens the actual
downloadable JAR, checks plugin resources and required relocated classes, and
rejects duplicate Rhino, raw Hikari/Folia, external crypto providers, all
SQLite JDBC classes and native targets, and Checker Framework annotations. It creates both
server and client TLS identities from the packaged JDK-only implementation.

The universal plugin JAR is not a multi-release archive. Shade inputs are
filtered to omit `META-INF/versions/**` entries that are never selected
without a `Multi-Release: true` manifest; package tests enforce this
contract. Compile-time-only `org/jspecify/**` annotations are also omitted,
but real service descriptors, platform entry points, relocated Rhino,
and required runtime resources remain packaged.
These are small conservative optimizations, not removal of supported features.

## Trimmed libraries

After shading, ProGuard removes unused code from these bundled libraries: Rhino,
Jedis, `org.json`, Paho MQTT, Commons Pool, HikariCP, Configurate and GeantyRef.
Nothing is renamed or optimized. All plugin, AdvancedCore and SimpleAPI classes,
and every other library, keep their original bytes. Rules are in
`VotingPlugin/src/build/shrink-libraries.pro`, and the pom's `libraries` property
lists the same packages.

Configurate bundles its own SnakeYAML. The code that uses `org.yaml.snakeyaml` is
pointed at that copy, so a second one is not shipped.

Rhino's interpreter is also removed when the embedded AdvancedCore reports
syntax errors without it. Older AdvancedCore builds keep it.

`PackagedArtifactTest` fails if any class in the JAR refers to a class, method or
field missing from these libraries. Code that reaches them by name through
reflection is not detected, so add a `-keep` rule for it. The build JDK needs its
`jmods` directory.

## External SQLite JDBC ownership

VotingPlugin does not ship SQLite JDBC classes, native libraries, or nested
SQLite driver JARs in any distribution. Its Maven SQLite dependency is test-only.
The package checks reject bundled SQLite payloads and dangling JDBC services.

Bukkit, Spigot, Paper and Folia use the platform's SQLite driver when it is compatible
and visible to the plugin. An installation that already supplies that driver does
not need an extra provider JAR.

Before upgrading any Bukkit-family installation using SQLite, install
`MySQLDriver-1.1.jar` in `plugins/` if a compatible SQLite driver is not already
visible to VotingPlugin. Install the provider before replacing VotingPlugin and fully
restarting, and keep it installed across later restarts and upgrades. For an
offline upgrade, obtain the provider and verify its release checksum beforehand.
Keep `DataStorage: SQLITE`, the existing database and the existing configuration;
this is not a storage conversion and does not require deleting cached data.
Bukkit startup does not download the provider automatically. An old driver JAR in
VotingPlugin's `libraries/` directory or a native-library path setting alone does
not make the SQLite JDBC Java classes available to the plugin.

On Velocity, automatic installation supports the MySQL, MariaDB and PostgreSQL JDBC
drivers. When an installation needs one of these drivers and automatic installation
is enabled, VotingPlugin downloads `MySQLDriver-1.1.jar` from tag `v1.1`, verifies
its pinned SHA-256, and stages it in `plugins/` for the next proxy startup. If a
configured custom driver is missing, install that driver manually.

On NeoForge, VotingPlugin declares an optional dependency on the `mysqldriver` mod
and checks for SQLite before opening its database. If the loader lacks SQLite,
install `NeoForge-MySQLDriver-1.1.jar` in `mods/` before startup. NeoForge loads
the nested Xerial driver and its native libraries, including on offline restarts.
[MySQLDriver v1.1 release and checksums](https://github.com/BenCodez/MySQLDriver/releases/tag/v1.1)

The isolated package test exercises the runtime with an external JDBC dependency
and verifies failure before database creation when that dependency is absent.

The package-phase test reports a prominent warning when the downloadable artifact
exceeds the 10 MiB size target. Size alone does not fail the build; dependency
growth should still be reviewed. Required runtime resources, duplicate libraries,
linkage, and other packaging-safety checks remain build failures. Release/deployment profiles
reuse this Shade setup; the artifact check follows their configured JAR name.

Keep the downloadable VotingPlugin JAR as small as practical. Before adding a
runtime dependency, inspect the shaded artifact and assign one owner for each
embedded package. Prefer platform-provided APIs where every supported loader
supplies them, and filter unused native targets or duplicate transitive classes
only when the retained runtime paths are covered by packaging and startup tests.
