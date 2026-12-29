package com.bencodez.votingplugin.user;

import java.util.ArrayList;
import java.util.Locale;
import java.util.Set;
import java.util.List;
import java.util.UUID;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.function.Consumer;

import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.user.OfflineVoteBatch.Row;
import com.bencodez.votingplugin.core.maintenance.MaintenanceConfirmation;

/**
 * Console-only, preview-confirmed recovery of ambiguously delivered offline
 * vote rewards. Never guesses whether nontransactional commands were executed.
 */
public final class OfflineVoteRewardRecoveryService {
	private static final long PREVIEW_TTL_MILLIS = 5 * 60 * 1000L;

	private final VotingPluginMain plugin;
	private final MaintenanceConfirmation confirmations =
			new MaintenanceConfirmation();
	private final ConcurrentMap<UUID, Preview> previews = new ConcurrentHashMap<>();

	public OfflineVoteRewardRecoveryService(VotingPluginMain plugin) {
		this.plugin = plugin;
	}

	/**
	 * Dispatch all inspection/mutation work to the shared user-data executor.
	 * Completion is a textual result that the caller must present on Bukkit's
	 * appropriate command-sender scheduler.
	 */
	public void handle(String actor, String rawUuid, String action, String token, Consumer<String> completion) {
		handle(actor, rawUuid, action, token, false, completion);
	}

	/**
	 * Shared SQL may span multiple backend JVMs. The local in-flight check is
	 * necessary but insufficient; a recovery operator must explicitly confirm
	 * quiescence across every connected backend before any mutation is allowed.
	 */
	public void handle(String actor, String rawUuid, String action, String token,
			boolean allBackendsQuiesced, Consumer<String> completion) {
		try {
			plugin.getUserManager().getDataManager().getTimer().execute(() -> {
				String response;
				try {
					response = inspect(actor, rawUuid, action.toLowerCase(Locale.ROOT), token, allBackendsQuiesced);
				} catch (RuntimeException | Error failure) {
					plugin.getLogger().warning("Offline vote recovery failed (" + failure.getClass().getSimpleName() + ")");
					response = "Recovery failed. Check storage, prefix and completed stages, then request status again.";
				}
				completion.accept(response);
			});
		} catch (RuntimeException failure) {
			completion.accept("The user-storage executor is unavailable. No recovery changes made.");
		}
	}

	private String inspect(String actor, String target, String action, String token, boolean quiesced) {
		if ("list".equals(action)) return list();
		if (!Set.of("status", "delivered", "retry", "already-cleared", "partial", "unknown").contains(action)) {
			return "Actions: status, delivered, retry, partial, unknown, already-cleared";
		}
		UUID uuid = lookup(target);
		if (uuid == null) return "Invalid UUID or missing/ambiguous stored name. Supply the exact stored UUID.";
		var user = plugin.getVotingPluginUserManager().getVotingPluginUser(uuid, false);
		if (user == null) return "No stored VotingPlugin user found for " + uuid;
		if (user.isOfflineVoteRewardReplayActive()) {
			return "Offline reward delivery is active. Recovery is blocked until it finishes.";
		}
		var manager = plugin.getUserManager().getDataManager();
		Row row = manager.withSharedSqlBackend(uuid, (type, storage) -> {
			var columns = storage.readRow(type);
			return columns.isEmpty() ? null : Row.from(columns);
		});
		if (row == null) return "No stored VotingPlugin user found for " + uuid;
		if ("status".equals(action)) return preview(actor, uuid, row);

		Preview preview = previews.get(uuid);
		boolean implicit = token == null || token.isEmpty();
		if (preview == null || preview.expiresAt <= System.currentTimeMillis()
				|| (implicit ? !preview.actor.equals(actor) : !preview.token.equals(token))) {
			return "Invalid or expired recovery token. No changes made. Request status again.";
		}
		if (!preview.revision.equals(row.revision())) {
			previews.remove(uuid, preview);
			return "Recovery state changed. Request status again.";
		}
		if (manager.hasSharedSqlBackend() && !quiesced) {
			String command = "/av OfflineVoteRecovery " + target + " " + action + (implicit ? "" : " " + token);
			var confirmation = confirmations.request(actor, command + " " + uuid + " " + preview.token);
			if (confirmation != MaintenanceConfirmation.Result.CONFIRMED) {
				return confirmation == MaintenanceConfirmation.Result.FULL
						? "Confirmation capacity reached. No changes made." : MaintenanceConfirmation.prompt(command);
			}
		}
		if (!previews.remove(uuid, preview)) return "Preview already used. Inspect again.";
		user.reconcileOfflineVoteRewardBatch(row.pending(), OfflineVoteBatch.split(row.queue()), action, preview.revision);
		plugin.getLogger().warning("Offline reward recovery applied: UUID=" + uuid + ", mode="
				+ action + ", operator=" + actor);
		return "Offline reward recovery applied (" + action + ") for " + uuid
				+ (action.equals("partial") || action.equals("unknown") ? GUIDANCE : ". Later votes retained.");
	}

	private UUID lookup(String target) {
		try {
			UUID id = UUID.fromString(target);
			return id.toString().equalsIgnoreCase(target) ? id : null;
		} catch (IllegalArgumentException invalid) {
			if (!target.matches("[A-Za-z0-9_]{1,16}")) return null;
		}
		List<UUID> matches = new ArrayList<>();
		plugin.getUserManager().forEachUserKeys((id, columns) -> {
			if (matches.size() < 2 && target.equalsIgnoreCase(Row.value(columns, "PlayerName"))) matches.add(id);
		}, ignored -> {});
		return matches.size() == 1 ? matches.get(0) : null;
	}

	private String list() {
		List<String> entries = new ArrayList<>();
		int[] total = {0};
		plugin.getUserManager().forEachUserKeys((id, columns) -> {
			String marker = Row.value(columns, "OfflineVotesRewardPending");
			if (!marker.isEmpty() && ++total[0] <= 50) {
				entries.add(id + " pending=" + OfflineVoteBatch.split(marker).size());
			}
		}, ignored -> {});
		return "Pending offline reward batches=" + total[0] + " (up to 50 shown) " + String.join(", ", entries);
	}

	private static final String GUIDANCE = " Quarantined. Audit command, economy and inventory records. "
			+ "Manually supply only verified missing effects, then preview and mark delivered. Keep unknowns fenced.";

	private String preview(String actor, UUID uuid, Row row) {
		var pending = row.pending();
		int count = OfflineVoteBatch.split(row.queue()).size();
		var journal = OfflineVoteJournal.read(row.raw());
		String details = journal.describe();
		if (pending.isEmpty()) {
			previews.remove(uuid);
			return "No pending offline reward batch for " + uuid + ". Queued votes=" + count + details;
		}
		String guidance = " Verify quiescence and confirm partial or unknown before any manual grants.";
		if (!journal.matches(row.marker())) {
			details = " legacy stage=unknown";
		} else if (journal.phase == OfflineVoteJournal.Phase.READY && row.prefix()
				&& row.marker().endsWith(OfflineVoteJournal.DELIMITER)) {
			guidance = journal.ackOnly() ? " Only queue acknowledgment remains. Do not grant again."
					: " Automatic resume at next replay. Do not grant manually.";
		}
		long now = System.currentTimeMillis();
		previews.entrySet().removeIf(entry -> entry.getValue().expiresAt <= now);
		if (previews.size() >= 128 && !previews.containsKey(uuid)) return "Preview capacity reached. Try again later.";
		String token = UUID.randomUUID().toString();
		previews.put(uuid, new Preview(actor, token, row.revision(), now + PREVIEW_TTL_MILLIS));
		return "Offline reward recovery for " + uuid + ": pending=" + pending.size() + ", queued=" + count
				+ ", prefixMatches=" + row.prefix() + details + guidance
				+ " Use /av OfflineVoteRecovery " + uuid + " delivered " + token
				+ " or omit the token from this console within 5 minutes. Actions: delivered, retry (no effects), "
				+ "partial, unknown, already-cleared.";
	}

	private record Preview(String actor, String token, String revision, long expiresAt) { }
}
