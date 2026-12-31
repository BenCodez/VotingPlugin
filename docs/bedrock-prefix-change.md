# Changing the Bedrock prefix

VotingPlugin stores each player's name, including the Geyser/Floodgate prefix. After the prefix is changed, stored names keep the old prefix until each player joins again. Until then, votes under the new name are not matched to that player.

1. If `AllowUnjoined` is `true`, set it to `false` until step 3 is done. Otherwise a vote for the new name can create a second record, and the command then skips that player.
2. Change the prefix in Floodgate and set the same `BedrockPlayerPrefix` in VotingPlugin's `Config.yml`, and in `bungeeconfig.yml` when a proxy is used.
3. Restart, then run this on one server:

```
/av ChangeBedrockPrefix <old> <new>
/av ChangeBedrockPrefix _ .
```

4. If several servers or a proxy share the database, restart the others so they stop using the old names.

Only the stored names of players with a Floodgate UUID are changed. Java players whose name starts with the same character are left alone, and votes, points and queued rewards are not touched. A player is skipped and listed when another record already has the new name. Running the command again is safe. The two prefixes must be different, and neither can start with the other (such as `_` and `__`).

The permission is `VotingPlugin.Commands.AdminVote.ChangeBedrockPrefix`. With `OnlineMode: false`, player records are tied to the name instead of a Floodgate UUID, so this command does not change them.
