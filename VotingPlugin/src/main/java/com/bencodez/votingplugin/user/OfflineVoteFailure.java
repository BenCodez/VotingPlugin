package com.bencodez.votingplugin.user;

import java.time.Duration;
import java.util.LinkedHashMap;
import java.util.Map;

import com.bencodez.votingplugin.VotingPluginMain;

/** Safe failure boundary for asynchronous observers, including debug loggers. */
final class OfflineVoteFailure extends IllegalStateException {
	private static final long serialVersionUID = 1L;
	private static final Map<String, Long> WARNINGS = new LinkedHashMap<>();

	enum Reason {
		PREPARE("Cannot load or prepare offline batch. Check user storage"),
		PREFLIGHT("Reward preparation failed before dispatch. Check configuration"),
		SITE("Site missing or disabled. Restore the queued site"),
		QUEUE_REFRESH("Queue saved but snapshot refresh failed. Check pending rewards"),
		CACHE("Snapshot refresh failed before dispatch. Check user storage"),
		CLAIM("Stage claim failed. Check for a concurrent change or storage failure"),
		REWARD("Reward execution failed. Verify external effects"),
		IO("Reward execution failed during I/O. Verify external effects"),
		SQL("Reward execution failed during database access. Check storage and verify effects"),
		TIMEOUT("Reward completion timed out. Check downstream availability and verify effects"),
		REJECTED("Reward task rejected. Check scheduler availability and verify effects"),
		CANCELLED("Reward completion cancelled. Verify external effects"),
		SCHEDULE("Checkpoint scheduling rejected. Check worker availability and verify effects"),
		CHECKPOINT("Completion checkpoint failed. Check storage and verify effects"),
		ACK("Queue acknowledgment failed. Check status before further action"),
		BLOCKED("Unresolved offline batch. Verify delivery before reconciliation"),
		ADMISSION("Offline replay admission failed. Check scheduling and storage"),
		CONTINUATION("Offline continuation rejected. Check worker availability");

		final String text;
		Reason(String text) {
			this.text = text;
		}
	}

	// Classify wrapped causes without reading throwable messages, SQL text or stack frames.
	static Reason rewardReason(Throwable failure) {
		for (int depth = 0; depth < 6 && failure != null; depth++, failure = failure.getCause()) {
			if (failure instanceof java.util.concurrent.CancellationException) return Reason.CANCELLED;
			if (failure instanceof java.util.concurrent.RejectedExecutionException) return Reason.REJECTED;
			if (failure instanceof java.util.concurrent.TimeoutException || failure instanceof java.sql.SQLTimeoutException
					|| failure instanceof java.net.SocketTimeoutException) return Reason.TIMEOUT;
			if (failure instanceof java.sql.SQLException) return Reason.SQL;
			if (failure instanceof java.io.IOException) return Reason.IO;
		}
		return Reason.REWARD;
	}

	private OfflineVoteFailure(String message) {
		super(message);
	}

	static OfflineVoteFailure report(VotingPluginMain plugin, String playerKey, String ref, Reason reason,
			boolean detailMissing) {
		String message = "Offline rewards: ref=" + ref + " " + reason.text
				+ (detailMissing ? ". Diagnostic write unconfirmed" : "") + ". See /av OfflineVoteRecovery list";
		var result = new OfflineVoteFailure(message);
		// A new batch or a different failure should be visible immediately. Never log
		// the player key, throwable, SQL, command, site name or reward arguments.
		String key = playerKey + "/" + ref + "/" + reason.name();
		long now = System.nanoTime();
		synchronized (WARNINGS) {
			Long last = WARNINGS.get(key);
			if (last != null && now - last < Duration.ofMinutes(5).toNanos()) return result;
			if (WARNINGS.size() >= 1024) WARNINGS.remove(WARNINGS.keySet().iterator().next());
			WARNINGS.put(key, now);
		}
		try {
			plugin.getLogger().warning(message);
		} catch (RuntimeException ignored) {
			// Logging cannot prevent releasing the replay owner.
		}
		return result;
	}
}
