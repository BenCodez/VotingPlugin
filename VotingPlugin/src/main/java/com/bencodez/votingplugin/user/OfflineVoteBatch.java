package com.bencodez.votingplugin.user;

import java.sql.SQLException;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionStage;
import java.util.function.Supplier;

import com.bencodez.advancedcore.api.rewards.RewardOptions;
import com.bencodez.advancedcore.core.user.storage.SqlUserStorage.TransactionScope;
import com.bencodez.advancedcore.core.user.storage.SqlUserStorage.TransactionWork;
import com.bencodez.simpleapi.sql.Column;
import com.bencodez.simpleapi.sql.data.DataValue;
import com.bencodez.simpleapi.sql.data.DataValueString;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.user.OfflineVoteJournal.Phase;
import com.bencodez.votingplugin.user.OfflineVoteFailure.Reason;

/** Worker-only transitions. Never invoke a reward inside a storage transaction. */
final class OfflineVoteBatch {
	private static final String QUEUE = "OfflineVotes";
	private static final String PENDING = "OfflineVotesRewardPending";
	private static final String SEP = OfflineVoteJournal.DELIMITER;
	private final VotingPluginMain plugin;
	private final VotingPluginUser user;
	private final UUID id;

	OfflineVoteBatch(VotingPluginMain plugin, VotingPluginUser user) {
		this.plugin = plugin;
		this.user = user;
		id = UUID.fromString(user.getUUID());
	}

	private <T> T transaction(TransactionWork<T> work) {
		return plugin.getUserManager().getDataManager().withAtomicUserTransaction(id, plugin.getStorageType(),
				Map.of(), work);
	}

	record Row(String queue, String marker, String raw) {
		static Row load(TransactionScope scope) throws SQLException {
			List<Column> row = scope.readRow();
			return from(row);
		}

		static Row from(List<Column> row) {
			return new Row(value(row, QUEUE), value(row, PENDING), value(row, OfflineVoteJournal.KEY));
		}

		static String value(List<Column> row, String key) {
			for (Column column : row) {
				if (key.equalsIgnoreCase(column.getName())) {
					String value = column.getValue().getString();
					return value == null ? "" : value;
				}
			}
			throw new IllegalStateException("Missing offline vote column");
		}

		// Bind all three raw columns, including legacy/new marker encoding. Retain
		// only a fixed-size digest in the console preview cache.
		String revision() {
			return OfflineVoteJournal.digest(OfflineVoteJournal.digest(queue)
					+ OfflineVoteJournal.digest(marker) + OfflineVoteJournal.digest(raw));
		}

		List<String> pending() {
			return split(marker);
		}

		boolean prefix() {
			var pending = pending();
			var votes = split(queue);
			return !pending.isEmpty() && votes.size() >= pending.size()
					&& votes.subList(0, pending.size()).equals(pending);
		}

		String remaining() {
			if (!prefix()) throw new IllegalStateException("Offline vote prefix changed");
			var votes = split(queue);
			return String.join(SEP, votes.subList(pending().size(), votes.size()));
		}

		OfflineVoteJournal journal() {
			var journal = OfflineVoteJournal.read(raw);
			if (!marker.isEmpty() && !journal.matches(marker)) {
				journal.begin(marker, pending().size(), true);
			}
			return journal;
		}
	}

	static List<String> split(String value) {
		return value.isEmpty() ? List.of() : List.of(value.split(SEP));
	}

	void append(String site) {
		transaction(scope -> {
			String queue = Row.load(scope).queue();
			scope.writeValues(Map.of(QUEUE, new DataValueString(queue.isEmpty() ? site : queue + SEP + site)));
			return null;
		});
		refreshAfterQueueCommit();
	}

	void replace(List<String> votes) {
		transaction(scope -> {
			var row = Row.load(scope);
			var queued = split(row.queue);
			if (row.marker.isEmpty() ? user.isOfflineVoteRewardReplayActive()
					: !row.prefix() || votes.size() < queued.size() || !votes.subList(0, queued.size()).equals(queued)) {
				throw new IllegalStateException("Offline rewards require reconciliation for " + id);
			}
			scope.writeValues(Map.of(QUEUE, new DataValueString(String.join(SEP, votes))));
			return null;
		});
		refreshAfterQueueCommit();
	}

	// A later vote may commit while a dispatched reward awaits its entity
	// scheduler. Restore its retired snapshot without retrying a committed
	// queue write. An effect already in flight still owns its outcome.
	private void refreshAfterQueueCommit() {
		try {
			if (user.isOfflineVoteRewardReplayActive()) refreshSnapshot(plugin, id);
		} catch (RuntimeException unavailable) {
			OfflineVoteFailure.report(plugin, id.toString(), "queue", Reason.QUEUE_REFRESH, false);
		}
	}

	private record Step(List<String> pending, String raw, int cursor) { }

	private static Step save(TransactionScope scope, List<String> pending, OfflineVoteJournal journal,
			Map<String, DataValue> changes) throws SQLException {
		String raw = journal.encode();
		changes.put(OfflineVoteJournal.KEY, new DataValueString(raw));
		scope.writeValues(changes);
		return new Step(pending, raw, journal.cursor);
	}

	private Step prepare() {
		return transaction(scope -> {
			Row row = Row.load(scope);
			var journal = row.journal();
			if (row.marker.isEmpty()) {
				if (row.queue.isEmpty()) return null;
				// Java split drops a trailing separator. Old readers see exactly the original
				// prefix, but a new legacy marker after downgrade cannot match this journal.
				String marker = row.queue + SEP;
				var pending = split(row.queue);
				journal.begin(marker, pending.size(), false);
				var changes = new HashMap<String, DataValue>();
				changes.put(PENDING, new DataValueString(marker));
				return save(scope, pending, journal, changes);
			}
			if (!row.prefix() || journal.phase != Phase.READY || !row.marker.endsWith(SEP)) {
				if (!OfflineVoteJournal.read(row.raw).matches(row.marker)) {
					var migrated = save(scope, row.pending(), journal, new HashMap<>());
					return new Step(migrated.pending, migrated.raw, -1);
				}
				return new Step(row.pending(), row.raw, -1);
			}
			return new Step(row.pending(), row.raw, journal.cursor);
		});
	}

	private static Row require(TransactionScope scope, Step step) throws SQLException {
		var row = Row.load(scope);
		if (!row.raw.equals(step.raw) || !row.pending().equals(step.pending) || !row.prefix()
				|| !OfflineVoteJournal.read(row.raw).matches(row.marker)) {
			throw new IllegalStateException("Offline vote batch changed");
		}
		return row;
	}

	void replay(Runnable beforeEffects, CompletableFuture<Void> owner) {
		Step step;
		try {
			step = prepare();
		} catch (RuntimeException failure) {
			throw OfflineVoteFailure.report(plugin, id.toString(), "prepare", Reason.PREPARE, true);
		}
		if (step == null) {
			owner.complete(null);
			return;
		}
		beforeEffects.run();
		if (step.cursor < 0) throw report(step, Reason.BLOCKED, false);
		dispatch(step, owner);
	}

	private Supplier<CompletionStage<Void>> reward(Step step) {
		if (step.cursor == 0) {
			var config = plugin.getSpecialRewardsConfig();
			var data = config.getData();
			var path = config.getAnySiteRewardsPath();
			var handler = plugin.getRewardHandler();
			var options = new RewardOptions().setOnline(false)
					.addPlaceholder("votes", Integer.toString(step.pending.size()));
			return () -> handler.giveRewardAsync(user, data, path, options);
		}
		var site = plugin.getVoteSiteManager().resolveVoteSite(step.pending.get((step.cursor - 1) / 2), true);
		if (site == null) throw new MissingSiteException();
		return step.cursor % 2 == 1 ? () -> site.giveEverySiteRewardsAsync(user, false, false)
				: () -> site.giveSiteRewardsAsync(user, false, false);
	}

	private static final class MissingSiteException extends IllegalStateException {
		private static final long serialVersionUID = 1L;
	}

	static void refreshSnapshot(VotingPluginMain plugin, UUID id) {
		var manager = plugin.getUserManager().getDataManager();
		manager.cacheUser(id);
		// A backend replacement can retire the generation during cacheUser
		// without throwing. Never start effects on an unpublished snapshot.
		var caches = manager.getUserDataCache();
		var cache = caches.get(id);
		if (cache == null || !cache.hasPublishedStorageSnapshot() || caches.get(id) != cache) {
			throw new IllegalStateException("Offline reward snapshot unavailable");
		}
	}

	private void dispatch(Step step, CompletableFuture<Void> owner) {
		if (step.cursor > 2 * step.pending.size()) {
			try {
				transaction(scope -> {
					Row row = require(scope, step);
					close(scope, row, row.journal(), "completed", true);
					return null;
				});
				owner.complete(null);
			} catch (RuntimeException | Error failure) {
				fail(step, failure, Reason.ACK, owner);
			}
			return;
		}
		Supplier<CompletionStage<Void>> effect;
		try {
			effect = reward(step);
		} catch (RuntimeException | Error failure) {
			fail(step, failure, failure instanceof MissingSiteException ? Reason.SITE : Reason.PREFLIGHT, owner);
			return;
		}
		Step started;
		try {
			started = transaction(scope -> {
				var journal = require(scope, step).journal();
				journal.start();
				return save(scope, step.pending, journal, new HashMap<>());
			});
		} catch (RuntimeException | Error failure) {
			fail(step, failure, Reason.CLAIM, owner);
			return;
		}
		// AdvancedCore retires the shared snapshot on transaction commit. Even
		// command-only rewards evaluate total placeholders on the player owner.
		// Republish the exact storage UUID on this worker before any dispatch.
		try {
			refreshSnapshot(plugin, id);
		} catch (RuntimeException | Error failure) {
			fail(started, failure, Reason.CACHE, owner);
			return;
		}
		try {
			effect.get().whenComplete((ignored, error) -> {
				try {
					plugin.getUserManager().getDataManager().getTimer()
							.execute(() -> checkpoint(started, error, owner));
				} catch (RuntimeException | Error rejected) {
					// This callback can be on an entity thread. The persisted STARTED
					// reference links to this warning even when the worker is gone.
					owner.completeExceptionally(report(started, Reason.SCHEDULE, true));
				}
			});
		} catch (RuntimeException | Error failure) {
			fail(started, failure, OfflineVoteFailure.rewardReason(failure), owner);
		}
	}

	private void checkpoint(Step started, Throwable error, CompletableFuture<Void> owner) {
		if (error != null) {
			fail(started, error, OfflineVoteFailure.rewardReason(error), owner);
			return;
		}
		Step next;
		try {
			next = transaction(scope -> {
				var journal = require(scope, started).journal();
				journal.advance();
				return save(scope, started.pending, journal, new HashMap<>());
			});
		} catch (RuntimeException | Error failure) {
			fail(started, failure, Reason.CHECKPOINT, owner);
			return;
		}
		dispatch(next, owner);
	}

	private OfflineVoteFailure report(Step step, Reason reason, boolean detailMissing) {
		return OfflineVoteFailure.report(plugin, id.toString(), OfflineVoteJournal.read(step.raw).reference(),
				reason, detailMissing);
	}

	private void fail(Step step, Throwable failure, Reason reason, CompletableFuture<Void> owner) {
		boolean recorded = false;
		try {
			transaction(scope -> {
				// A failed SQL response may follow a successful commit. Never roll back
				// a later checkpoint or recreate a closed batch to record diagnostics.
				var journal = require(scope, step).journal();
				if (journal.phase == Phase.STARTED) {
					// CACHE is the only post-claim failure known to precede effect.get().
					journal.phase = reason == Reason.CACHE ? Phase.READY : Phase.UNKNOWN;
				}
				String outcome = journal.phase == Phase.UNKNOWN ? "unknown"
						: journal.ackOnly() ? "ack-pending" : "not-started";
				journal.record(outcome, failure, reason);
				return save(scope, step.pending, journal, new HashMap<>());
			});
			recorded = true;
		} catch (RuntimeException | Error unavailable) {
			// Keep the last committed evidence and use its reference in the console.
		}
		owner.completeExceptionally(report(step, reason, !recorded));
	}

	private static void close(TransactionScope scope, Row row, OfflineVoteJournal journal,
			String outcome, boolean remove) throws SQLException {
		var changes = new HashMap<String, DataValue>();
		if (remove) changes.put(QUEUE, new DataValueString(row.remaining()));
		changes.put(PENDING, new DataValueString(""));
		journal.phase = Phase.CLOSED;
		if ("completed".equals(outcome)) journal.update(outcome);
		else journal.record(outcome, null);
		save(scope, row.pending(), journal, changes);
	}

	void resolve(List<String> pending, List<String> queued, String expected, String action) {
		transaction(scope -> {
			var row = Row.load(scope);
			if (row.marker.isEmpty() || !row.pending().equals(pending) || !split(row.queue).equals(queued)
					|| (expected != null && !row.revision().equals(expected))) {
				throw new IllegalStateException("Offline reward recovery state changed");
			}
			var journal = row.journal();
			switch (action) {
			case "partial", "unknown" -> {
				journal.phase = Phase.UNKNOWN;
				journal.record(action, null);
				save(scope, pending, journal, new HashMap<>());
			}
			case "delivered" -> close(scope, row, journal, action, true);
			case "retry", "already-cleared" -> {
				if (row.prefix() != action.equals("retry") || (action.equals("retry") && journal.cursor > 0)) {
					throw new IllegalStateException("Disposition conflicts with offline reward evidence");
				}
				close(scope, row, journal, action, false);
			}
			default -> throw new IllegalArgumentException("Unknown recovery resolution");
			}
			return null;
		});
	}
}
