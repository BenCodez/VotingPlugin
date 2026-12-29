# Interrupted offline-vote and NameMC rewards

VotingPlugin retains a pending marker before these asynchronous reward chains
start. If delivery or its final storage acknowledgment fails, the marker prevents
an automatic replay that could repeat money, items, or external commands. A
restart or timeout does not prove that a reward was never delivered.

These console-only commands inspect and reconcile that state. They do not grant
rewards or change vote totals. They require `VotingPlugin.Admin` or the respective
`VotingPlugin.Commands.AdminVote.OfflineVoteRecovery` /
`VotingPlugin.Commands.AdminVote.NameMCLikeRecovery` permission. Use the stored UUID for NameMC.
OfflineVoteRecovery also accepts an exact, unique stored player name.

## Before making a recovery change

1. Stop new reward processing and let accepted work finish. In a network, stop
   **all** backends using the same user database, including pending callbacks.
   Stopping only the server where the command runs is insufficient.
2. Check console logs and any affected economy, inventory, or external command
   system. Establish whether the entire batch was delivered, no effects were
   delivered, or delivery was partial/unknown.
3. Request a fresh status preview. Its token expires in five minutes, is
   single-use, and is bound to the reviewed pending state. Changes to that state
   require another preview.
4. Apply only the resolution supported by the evidence. Do not blindly retry a
   partial or unknown delivery. These commands cannot undo external effects or
   guarantee exactly-once execution across different systems.

The local in-flight check blocks recovery while this server is delivering the
reward. With shared user storage, the first valid mutation command explains the
precautions and makes **no changes**. After taking those precautions, repeat the
**identical command** from the same console within 30 seconds to confirm. No
extra argument or separate command is needed. The shared-storage check also
applies to the current shared SQLite runtime.

Confirmation is an **operator acknowledgement**, not a distributed lock or
server-verified proof that other backends are idle. Keep other database writers
and vote/reward ingress stopped until reconciliation finishes. A five-minute, single-use preview remains mandatory.
For offline votes the same console can omit the token. NameMC still requires it. A different action, UUID, or token needs a fresh
confirmation. Expired confirmations, reloads, and restarts do not authorize a
mutation. At most 128 pending console identities are retained per confirmation
owner; excess requests fail without changing data until capacity is available.

## Offline vote batches

Run from the server console. Omit the leading slash there.

```text
/av OfflineVoteRecovery list
/av OfflineVoteRecovery <uuid|name> status
/av OfflineVoteRecovery <uuid|name> partial [token]
/av OfflineVoteRecovery <uuid|name> unknown [token]
/av OfflineVoteRecovery <uuid|name> delivered [token]
/av OfflineVoteRecovery <uuid|name> retry [token]
/av OfflineVoteRecovery <uuid|name> already-cleared [token]
```

List shows the total and up to 50 pending UUIDs. Name lookup scans stored names
case-insensitively and rejects duplicates. Use the UUID for nonstandard names.
Status binds the preview to this queue, pending prefix and journal revision.
On shared storage, repeat the same resolution command only after quiescing writers.
Request status again after any state change, including an appended vote.

- `partial` or `unknown` records the decision and retains quarantine. Compare the
  batch time and stage with economy transactions, inventory records and command
  audit logs. Verify each site occurrence separately. Confirm quarantine with
  `partial` or `unknown` before making manual grants. Manually supply only
  confirmed missing effects. Leave uncertain effects quarantined. Once every
  effect is accounted for, request a new preview and use `delivered`.
- `delivered`: after verifying all effects were delivered, remove only the
  reviewed original queue prefix and its pending marker in one storage write.
  Votes appended after that batch remain queued.
- `retry`: after verifying **no** effects were delivered, clear the pending
  marker while retaining the original votes for normal reward processing.
  A batch with completed stages rejects whole-batch retry.
- `already-cleared`: remove only an orphaned marker when audit evidence shows
  that the original prefix was already removed. A nonmatching prefix alone is
  not evidence of delivery. The command rejects a still-matching prefix.

For example, with 36 pending and 144 queued, a matching prefix proves only
that the site names match. After verified delivery, `delivered` leaves the
108 later votes in order. If delivery is unknown, all 144 stay queued.

### Automatic recovery and rollback

The JAR registers one additional user column, `OfflineVoteJournal`. No setup
or data conversion is needed. On first replay, a legacy marker without matching
evidence acquires an unknown disposition. It never grants anything automatically.
The existing queue and pending columns remain readable by older builds. New
markers have a trailing list delimiter that old readers ignore. This distinguishes
a later old-build marker even if every site name repeats. Quiesce all writers
before rollback. Keep all three columns and use the older manual recovery
procedure for any pending marker. Old writers do not participate in stage claims.

Each new batch has an ID. Stage zero evaluates AnySite once with the original
count. Each occurrence then checkpoints EverySite and the site-specific reward
separately. The number after # is the one-based queue position. For a missing
or disabled site, restore its configuration before the next replay. The affected
stage stays unstarted. Replays use the currently loaded rewards. On the next normal
replay, READY resumes at the first unstarted stage. At stage `ack` only the
prefix removal is retried. A worker transaction claims each stage before dispatch.
STARTED without a durable completion and UNKNOWN both require reconciliation.
Never infer success from a scheduler accepting work or from elapsed time.

A checkpoint means AdvancedCore returned normal completion, including denied
and no-op rewards. Individual commands, money and item deliveries inside a
stage have no independent transactional receipts. Check external records for
those effects. Storage or scheduler failure can prevent recording a cause,
leaving the last committed fence as the evidence. Each player retains the
latest batch and up to 12 failure or resolution events with epoch milliseconds,
stage, outcome, a fixed diagnostic reason and up to six exception types.

Match `ref=<batch UUID>/<stage>` in status to the same reference in the server
console. This identifies the reward occurrence without printing the player or
the command. Diagnostic reasons distinguish missing sites, failed claims,
cancellation, rejected tasks, timeouts, I/O, SQL, checkpoint and acknowledgment
failures. They exclude throwable messages, command arguments and stack data.
Repeated warnings for the same player, reference and reason are limited to one
per five minutes with at most 1,024 entries per server.

If storage fails before preparation, there may be no batch ID yet. If a worker
rejects the checkpoint, look up the persisted STARTED reference in the console.
The callback cannot safely write SQL on an entity thread. If the final commit
succeeded but its response was lost, status may already show CLOSED. Check the
remaining queue and never recreate or reissue the completed batch.

Legacy queue entries contain site names, not unique vote occurrence IDs. If new
votes from the same sites resemble an old prefix, do not guess which votes to
remove. Retain the quarantine and reconcile using independent evidence.

`clearOfflineVotes()`, `ClearOfflineVotes`, and `ClearOfflineVoteRewards` cannot
replace a queue containing an unresolved batch. The bulk commands check stored
users before clearing any queue. Reconcile the pending batch first; do not
manually delete its database marker. Non-MySQL bulk clears without a pending batch keep
their existing single-invocation behavior. Bulk clears on a network likewise require operational
quiescence; the preflight is not a cross-process lock.

## NameMC claims

```text
/av NameMCLikeRecovery <uuid> status
/av NameMCLikeRecovery <uuid> delivered <token>
/av NameMCLikeRecovery <uuid> retry <token>
```

- `delivered`: confirm the claim before clearing the pending marker, after
  verifying that the complete reward was delivered.
- `retry`: clear the pending marker only after verifying no effects were
  delivered. An already-completed claim cannot be reset for retry.

Recovery changes are logged with the UUID, operator, and chosen resolution.
Failures retain the available recovery evidence; inspect the console and request
another preview before taking further action. A restored healthy storage worker
or a plugin reload alone never authorizes a replay of an uncertain reward.

### Bulk clear and replay concurrency

The legacy void join/background replay entry point now admits work to the user
storage worker and uses the same durable asynchronous completion protocol as
backend replay. Returning from that void method does not confirm delivery.
Login rewards, the public background-update hook, and dependent generic offline rewards
continue only after confirmed replay. The player-aware completion API captures permissions
on the entity owner and returns dependent storage work to the storage worker. Disabled
replay and absent players remain successful no-ops; failed replay leaves dependent work
unexecuted and logs the pending failure. Non-shared-storage proxy updates also wait
for replay before writing the vote timestamp and acknowledging the ordered update.
Both entry points acquire the same local per-player fence before reading a queue
or its pending marker. Empty queues and
failed replay release that fence; asynchronous delivery retains it through confirmed
storage completion. This fence coordinates one JVM, not multiple backends.

`ClearOfflineVotes` and the vote-queue portion of `ClearOfflineVoteRewards` require
a console confirmation when the authoritative active storage type is MySQL.
SQLite retains its existing single-invocation bulk-clear behavior, including
AdvancedCore’s shared-runtime SQLite adapter. A scan followed by a bulk deletion
cannot safely exclude a concurrently starting remote reward batch.

Use the existing commands (including on a single-backend MySQL installation):

```text
/av ClearOfflineVotes
/av ClearOfflineVoteRewards
```

On MySQL the first invocation makes no changes and asks you to stop other writers
and vote/reward ingress. Repeat the same command from the same console within
30 seconds after doing so. Changing from one bulk-clear command to the other
replaces the previous prompt and cannot confirm it. Confirmation is consumed
before the attempted write; a failure requires a fresh confirmation. No automatic
retry is performed. `ClearOfflineVoteRewards` clears both the vote queue and the
separate generic offline reward queue, only after the vote-queue safeguards pass.

This acknowledgement does not detect or lock other JVMs. Confirming while another
backend can modify the database can race reward delivery or delete concurrent
votes. Local bulk clearing continues to reject active or unresolved batches and
excludes new local replay admissions until the bulk write finishes. No monitor is
held during storage work; competing replay fails or defers rather than waiting.
Individual audited recovery uses the same repeat-command acknowledgement above;
it does not automatically coordinate other JVMs.
