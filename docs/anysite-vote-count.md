# AnySite reward vote count

In Bukkit/Paper/Folia AnySite rewards, `%votes%` is the number of vote entries represented by that invocation:

- An ordinary immediate AnySite invocation receives `1`.
- A nonempty queued offline-vote batch receives the size of its captured queue, across all sites. The player receiving this batch may now be online. Later arrivals belong to a subsequent batch.
- Empty queues do not invoke AnySite. Grouped immediate vote processing retains its existing rule of invoking AnySite only when `voteNumber == 1`; this placeholder does not change that rule.

For example, configure an explicitly supported quantity command in `SpecialRewards.yml`:

```yaml
AnySiteRewards:
  Commands:
    Console:
    - 'crazycrates give virtual Vote %votes% %player%'
```

Confirm the command syntax and quantity limits for your installed recipient plugin. With 149 captured entries, this requests 149 keys through one command. It does not automatically combine other commands or verify that the recipient plugin delivered or persisted the keys.

Move the equivalent uniform grant out of `EverySiteReward` and individual site rewards to avoid duplicate grants. Existing configurations and per-site commands remain unchanged unless you explicitly edit them.

AnySite conditions and random rolls still evaluate once for that AnySite invocation, not once per captured vote. Its count is the captured input, not the number of condition-qualified rewards, successful commands or votes at a particular site. Even an entry whose site no longer resolves is included. Keep site-specific and independently randomized rewards in their existing per-vote paths.

The queued AnySite reward still finishes before the sequential site rewards. The queue is committed only after the existing asynchronous reward chain completes. A denied/cancelled AnySite reward may complete without granting anything, under existing reward rules. Failed or ambiguous delivery retains the existing pending recovery fence; this placeholder adds no automatic retry or recovery guarantee. A crash after a command effect but before completion storage can still require audited reconciliation.

The value is local to the reward options for this invocation; it is not a live queue lookup or a global PlaceholderAPI vote total. Existing top-voter, VoteParty and GUI uses of `%votes%` retain their own meanings. No claim is made for separate proxy/native-loader reward engines or external calls constructing unrelated reward options.
