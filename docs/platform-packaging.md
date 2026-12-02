# Opt-in platform packaging

The normal `mvn -B -f VotingPlugin/pom.xml clean package` contract is unchanged:
`VotingPlugin/target/VotingPlugin.jar` remains the universal main artifact, with
its existing coordinates and platform discovery metadata. No Jenkins, Nexus or
other download consumer is switched by this change.

Two optional profiles attach additional artifacts after shading:

| Maven profile | Additional local file | Maven classifier | Discovery |
| --- | --- | --- | --- |
| `platform-main` | `VotingPlugin-main.jar` | `main` | Bukkit/Spigot/Paper/Folia, BungeeCord and Velocity |
| `platform-neoforge` | `VotingPlugin-neoforge.jar` | `neoforge` | NeoForge only |

Run either profile, or both together:

```sh
mvn -B -f VotingPlugin/pom.xml -Pplatform-main,platform-neoforge clean package
```

Files use `${packaged.jar.name}` when an existing build overrides that property.
The unclassified artifact is still built and remains the source of both attached
artifacts. Existing deploy profiles may be combined explicitly; no install or
deploy is necessary to build the files. These profiles force fresh JAR creation
to prevent reshading a previous shaded output. They preserve the mapping manifest
entry even though selecting a profile disables Maven's active-by-default profile.
Do not use the developer-specific `dev` profile in automation.

The main classifier removes only the NeoForge adapter package and its discovery
metadata. It preserves proxy/backend support, shared core, libraries, license
notices, services, configuration defaults and every SQLite entry in its input.
The NeoForge classifier removes only the three other platform discovery files;
it deliberately retains implementation and dependency classes until a separate
compatibility assessment proves a narrower closure safe. It is a separate
installable file, not a claim of a lightweight neutral library or native runtime
acceptance. No dependency minimization, new runtime download or engine substitution
is used. ZIP64 remains automatic, the manifest is first, and retained entry bytes
must match the universal artifact in package-phase checks.

The current default branch's SQLite native policy is inherited, not broadened or
narrowed here. It does not embed every supported native architecture. Restoring
full supported offline/native behavior is a separate dependency acceptance gate;
these profile checks must not be represented as Windows/native acceptance. The
frozen dependency candidate is not modified. Once that work is integrated, every
additional SQLite/native/resource entry automatically flows to both classifiers
and is covered by the retained-byte comparison. Custom native override behavior
is not changed by profile extraction.

Fabric has an existing standalone Gradle/Loom bootstrap in a separate open change.
It is not on this baseline and does not yet implement the full vote-processing
feature set. This change does not duplicate it, rename its remapped output or
present a Maven ZIP as a remapped Fabric mod. A Maven orchestration profile needs
the actual module, wrapper/build-tool contract, mapping/remap output and owning
maintainer agreement first. No Fabric artifact is advertised by these profiles.

A future switch of the default download to the main classifier needs an explicit
artifact/download migration decision and consumer validation. Changing default
coordinates or replacing a universal artifact is outside this opt-in change.
These classifiers alone do not promise a multi-megabyte reduction; measured
savings must be reported for final files against a verified published release.
