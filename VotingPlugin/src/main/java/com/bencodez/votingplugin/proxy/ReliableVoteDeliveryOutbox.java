package com.bencodez.votingplugin.proxy;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Optional;
import java.util.UUID;

import com.bencodez.simpleapi.servercomm.codec.JsonEnvelope;
import com.bencodez.simpleapi.servercomm.codec.JsonEnvelopeCodec;
import com.bencodez.votingplugin.util.DurableFiles;

/** Durable proxy outbox for reward-bearing votes awaiting backend completion. */
final class ReliableVoteDeliveryOutbox {
	static final int MAX_ENTRIES = 4096;
	/**
	 * Reward entries one backend may hold. A backend that never acknowledges (offline, or a
	 * plugin-messaging backend nobody joins) must not take the whole reward allowance and block
	 * delivery to every other backend.
	 */
	static final int MAX_ENTRIES_PER_SERVER = MAX_ENTRIES / 4;
	static final int MAX_UPDATE_ENTRIES = 1024;
	static final int MAX_DEFERRED_UPDATE_ENTRIES = 4096;
	private static final long MAX_FILE_BYTES = 16L * 1024L * 1024L;
	private static final String HEADER = "VP-VOTE-OUTBOX-2";
	private static final String ADD = "A";
	private static final String DEFERRED = "D";
	private static final String READY = "P";
	private static final String COMPLETED = "C";
	private static final String REMOVE = "R";
	private static final String LEGACY_FENCED = "F";
	private static final String LEGACY_UNFENCED = "U";
	private static final String LEGACY_REJECTED = "J";

	record Entry(String server, JsonEnvelope envelope, boolean awaitingReceiptRelease, boolean legacyDeliveryFenced,
			boolean legacyDeliveryRejected, boolean deferredUpdate) {
        Entry(String server, JsonEnvelope envelope, boolean release, boolean fenced, boolean rejected) {
            this(server, envelope, release, fenced, rejected, false);
        }
    }

	private final Path file;
	private final LinkedHashMap<String, Entry> entries = new LinkedHashMap<>();
	private int journalRecords;
	private boolean repairRequired;

	ReliableVoteDeliveryOutbox(Path file) throws IOException {
		this.file = file.toAbsolutePath().normalize();
		load();
	}

	synchronized boolean offer(String server, JsonEnvelope envelope) {
        return offer(server, envelope, false);
    }

    /** Retains an update independently of its current ready-window or carrier availability. */
    synchronized boolean retainUpdate(String server, JsonEnvelope envelope, boolean carrierAvailable) {
        if (key(server, envelope) == null || !VotingPluginWire.SUB_VOTE_UPDATE.equals(envelope.getSubChannel())) return false;
        boolean deferred = !carrierAvailable || readyUpdates() >= MAX_UPDATE_ENTRIES
                || entries.values().stream().anyMatch(entry -> entry.deferredUpdate()
                        && normalized(entry.server()).equals(normalized(server)));
        return offer(server, envelope, deferred);
    }

    private boolean offer(String server, JsonEnvelope envelope, boolean deferred) {
        String key = key(server, envelope);
        if (key == null) return false;
        if (entries.containsKey(key)) return true;
        boolean update = VotingPluginWire.SUB_VOTE_UPDATE.equals(envelope.getSubChannel());
        long updates = entries.values().stream().filter(entry ->
                VotingPluginWire.SUB_VOTE_UPDATE.equals(entry.envelope().getSubChannel())).count();
        long deferredCount = entries.values().stream().filter(Entry::deferredUpdate).count();
        if (deferred ? !update || deferredCount >= MAX_DEFERRED_UPDATE_ENTRIES
                : update ? readyUpdates() >= MAX_UPDATE_ENTRIES : entries.size() - updates >= MAX_ENTRIES) return false;
        if (!deferred && !update && rewardEntries(server) >= MAX_ENTRIES_PER_SERVER) return false;
        String record = addRecord(server, envelope, deferred);
        Entry entry = new Entry(server, envelope, false, false, false, deferred);
        long remainingReserve = terminalRecordReserve() + terminalRecordReserve(entry);
        if (!prepareAppend(record, remainingReserve) || !append(record)) return false;
        entries.put(key, entry);
        journalRecords++;
        return true;
    }

    private long rewardEntries(String server) {
        String target = normalized(server);
        return entries.values().stream().filter(entry -> !VotingPluginWire.SUB_VOTE_UPDATE.equals(entry.envelope().getSubChannel())
                && normalized(entry.server()).equals(target)).count();
    }

    private long readyUpdates() {
        return entries.values().stream().filter(entry -> !entry.deferredUpdate()
                && VotingPluginWire.SUB_VOTE_UPDATE.equals(entry.envelope().getSubChannel())).count();
    }

    synchronized boolean setUpdateReady(String server, UUID voteId, boolean ready) {
        if (server == null || voteId == null) return false;
        String key = normalized(server) + '|' + VotingPluginWire.SUB_VOTE_UPDATE + '|' + voteId;
        Entry entry = entries.get(key);
        if (entry == null || entry.legacyDeliveryFenced() || entry.awaitingReceiptRelease()) return false;
        if (entry.deferredUpdate() == !ready) return true;
        if (ready ? readyUpdates() >= MAX_UPDATE_ENTRIES
                : entries.values().stream().filter(Entry::deferredUpdate).count() >= MAX_DEFERRED_UPDATE_ENTRIES) return false;
        String record = (ready ? READY : DEFERRED) + '\t' + encode(key) + '\n';
        Entry replacement = new Entry(entry.server(), entry.envelope(), false, false,
                false, !ready);
        long reserve = terminalRecordReserve() - terminalRecordReserve(entry) + terminalRecordReserve(replacement);
        if (!prepareAppend(record, reserve) || !append(record)) return false;
        entries.put(key, replacement);
        journalRecords++;
        return true;
    }

    synchronized boolean isFirstPendingUpdate(String server, UUID voteId) {
        if (server == null || voteId == null) return false;
        for (Entry entry : entries.values()) {
            if (VotingPluginWire.SUB_VOTE_UPDATE.equals(entry.envelope().getSubChannel())
                    && normalized(entry.server()).equals(normalized(server))) {
                return voteId.equals(UUID.fromString(entry.envelope().getFields().get(VotingPluginWire.K_VOTE_ID)));
            }
        }
        return false;
    }

	synchronized boolean acknowledgeCompletion(String server, UUID voteId, String subChannel) {
		if (voteId == null || server == null || subChannel == null) return false;
		String key = normalized(server) + '|' + subChannel + '|' + voteId;
		Entry entry = entries.get(key);
		if (entry == null || entry.deferredUpdate()) return false;
		if (entry.awaitingReceiptRelease()) return true;
		String record = completionRecord(key);
		Entry completed = new Entry(entry.server(), entry.envelope(), true, false, false);
		long remainingReserve = terminalRecordReserve() - terminalRecordReserve(entry)
				+ terminalRecordReserve(completed);
		if (!prepareAppend(record, remainingReserve) || !append(record)) return false;
		entries.put(key, completed);
		journalRecords++;
		return true;
	}

	synchronized boolean beginLegacyDelivery(String server, UUID voteId, String subChannel) {
		return transitionLegacyDelivery(server, voteId, subChannel, LEGACY_FENCED);
	}

	synchronized boolean rejectLegacyDelivery(String server, UUID voteId, String subChannel) {
		return transitionLegacyDelivery(server, voteId, subChannel, LEGACY_REJECTED);
	}

	private boolean transitionLegacyDelivery(String server, UUID voteId, String subChannel, String transition) {
		if (voteId == null || server == null || subChannel == null) return false;
		String key = normalized(server) + '|' + subChannel + '|' + voteId;
		Entry entry = entries.get(key);
		if (entry == null || entry.awaitingReceiptRelease() || entry.deferredUpdate()) return false;
		boolean fenced = LEGACY_FENCED.equals(transition);
		boolean rejected = LEGACY_REJECTED.equals(transition);
		if (entry.legacyDeliveryFenced() == fenced && entry.legacyDeliveryRejected() == rejected) return true;
		Entry transitioned = new Entry(entry.server(), entry.envelope(), false, fenced, rejected);
		String record = transition + '\t' + encode(key) + '\n';
		long remainingReserve = terminalRecordReserve() - terminalRecordReserve(entry)
				+ terminalRecordReserve(transitioned);
		if (!prepareAppend(record, remainingReserve) || !append(record)) return false;
		entries.put(key, transitioned);
		journalRecords++;
		return true;
	}

	synchronized boolean acknowledgeReceiptRelease(String server, UUID voteId, String subChannel) {
		if (voteId == null || server == null || subChannel == null) return false;
		String key = normalized(server) + '|' + subChannel + '|' + voteId;
		Entry entry = entries.get(key);
		if (entry == null || !entry.awaitingReceiptRelease()) return false;
		return remove(key);
	}

	/**
	 * Retires a one-way legacy delivery after its durable pre-send fence has
	 * prevented any later resend. Completed entries from an earlier runtime are
	 * accepted as well so a backend capability downgrade cannot strand them
	 * waiting for a receipt-release acknowledgement the legacy backend cannot send.
	 */
	synchronized boolean retireLegacyDelivery(String server, UUID voteId, String subChannel) {
		if (voteId == null || server == null || subChannel == null) return false;
		String key = normalized(server) + '|' + subChannel + '|' + voteId;
		Entry entry = entries.get(key);
		if (entry == null || (!entry.legacyDeliveryFenced() && !entry.awaitingReceiptRelease())) return false;
		return remove(key);
	}

	private boolean remove(String key) {
		if (entries.size() == 1) {
			try {
				if (!DurableFiles.deleteIfExists(file) && Files.exists(file)) return false;
			} catch (IOException failure) {
				return false;
			}
			entries.clear();
			journalRecords = 0;
			return true;
		}
		String record = removalRecord(key);
		Entry entry = entries.get(key);
		if (!prepareAppend(record, terminalRecordReserve() - terminalRecordReserve(entry)) || !append(record)) return false;
		entries.remove(key);
		journalRecords++;
		return true;
	}

	synchronized List<Entry> snapshot() {
		return new ArrayList<>(entries.values());
	}

	synchronized Optional<Entry> find(String server, UUID voteId, String subChannel) {
		if (voteId == null || server == null || subChannel == null) return Optional.empty();
		return Optional.ofNullable(entries.get(normalized(server) + '|' + subChannel + '|' + voteId));
	}

	synchronized List<Entry> pendingVotes() {
		return entries.values().stream().filter(entry -> !entry.awaitingReceiptRelease()).toList();
	}

	synchronized List<Entry> pendingReceiptReleases() {
		return entries.values().stream().filter(Entry::awaitingReceiptRelease).toList();
	}

	synchronized int size() {
		return entries.size();
	}

	private void load() throws IOException {
		if (!Files.exists(file, LinkOption.NOFOLLOW_LINKS)) return;
		if (Files.isSymbolicLink(file) || !Files.isRegularFile(file, LinkOption.NOFOLLOW_LINKS)) {
			throw new IOException("Vote delivery outbox is not a regular file");
		}
		if (Files.size(file) > MAX_FILE_BYTES) throw new IOException("Vote delivery outbox exceeds size limit");
		String content = Files.readString(file, StandardCharsets.UTF_8);
		String[] lines = content.split("\\n", -1);
		if (lines.length == 0 || !HEADER.equals(lines[0])) throw new IOException("Unsupported vote delivery outbox");
		boolean unterminatedTail = !content.endsWith("\n");
		int completeLineLimit = unterminatedTail ? lines.length - 1 : lines.length;
		for (int index = 1; index < completeLineLimit; index++) {
			if (lines[index].isBlank()) continue;
			String[] parts = lines[index].split("\\t", 3);
			try {
				if (parts.length == 3 && (ADD.equals(parts[0]) || DEFERRED.equals(parts[0]))) {
					String server = decode(parts[1]);
					JsonEnvelope envelope = JsonEnvelopeCodec.decode(decode(parts[2]));
					String key = key(server, envelope);
					if (key == null) throw new IllegalArgumentException("Invalid vote envelope");
					boolean deferred = DEFERRED.equals(parts[0]);
                    if (deferred && !VotingPluginWire.SUB_VOTE_UPDATE.equals(envelope.getSubChannel()))
                        throw new IllegalArgumentException("Only updates may be deferred");
                    entries.put(key, new Entry(server, envelope, false, false, false, deferred));
				} else if (parts.length == 2 && (DEFERRED.equals(parts[0]) || READY.equals(parts[0]))) {
                    String key = decode(parts[1]);
                    Entry entry = entries.get(key);
                    if (entry == null || !VotingPluginWire.SUB_VOTE_UPDATE.equals(entry.envelope().getSubChannel())
                            || entry.legacyDeliveryFenced() || entry.awaitingReceiptRelease())
                        throw new IllegalArgumentException("Invalid deferred update transition");
                    entries.put(key, new Entry(entry.server(), entry.envelope(), false, false,
                            false, DEFERRED.equals(parts[0])));
                } else if (parts.length == 2 && COMPLETED.equals(parts[0])) {
					String key = decode(parts[1]);
					Entry entry = entries.get(key);
					if (entry == null || entry.deferredUpdate()) throw new IllegalArgumentException("Completion without ready vote");
					entries.put(key, new Entry(entry.server(), entry.envelope(), true, false, false));
				} else if (parts.length == 2
						&& (LEGACY_FENCED.equals(parts[0]) || LEGACY_UNFENCED.equals(parts[0])
								|| LEGACY_REJECTED.equals(parts[0]))) {
					String key = decode(parts[1]);
					Entry entry = entries.get(key);
					if (entry == null || entry.awaitingReceiptRelease() || entry.deferredUpdate()) {
						throw new IllegalArgumentException("Legacy transition without pending vote");
					}
					entries.put(key, new Entry(entry.server(), entry.envelope(), false,
							LEGACY_FENCED.equals(parts[0]), LEGACY_REJECTED.equals(parts[0])));
				} else if (parts.length == 2 && REMOVE.equals(parts[0])) {
					entries.remove(decode(parts[1]));
				} else throw new IllegalArgumentException("Unknown journal record");
			} catch (RuntimeException malformed) {
				throw new IOException("Malformed vote delivery outbox entry", malformed);
			}
			journalRecords++;
			if (entries.size() > MAX_ENTRIES + MAX_UPDATE_ENTRIES + MAX_DEFERRED_UPDATE_ENTRIES)
				throw new IOException("Vote delivery outbox exceeds entry limit");
		}
		long deferred = entries.values().stream().filter(Entry::deferredUpdate).count();
        long updates = entries.values().stream().filter(entry ->
                VotingPluginWire.SUB_VOTE_UPDATE.equals(entry.envelope().getSubChannel())).count();
        if (deferred > MAX_DEFERRED_UPDATE_ENTRIES || updates - deferred > MAX_UPDATE_ENTRIES
                || entries.size() - updates > MAX_ENTRIES) throw new IOException("Vote delivery outbox exceeds lane limit");
		if (unterminatedTail && !compact()) throw new IOException("Unable to repair vote delivery outbox");
	}

	private boolean prepareAppend(String record, long remainingReserve) {
		try {
			if ((repairRequired || DurableFiles.hasUnterminatedTail(file)) && !compact()) return false;
			repairRequired = false;
			long projectedBytes = projectedBytes(record, remainingReserve);
			boolean shouldCompact = journalRecords > entries.size() * 2 + 64;
			if ((projectedBytes > MAX_FILE_BYTES || shouldCompact) && compact()) {
				projectedBytes = projectedBytes(record, remainingReserve);
			}
			return projectedBytes <= MAX_FILE_BYTES;
		} catch (IOException failure) {
			repairRequired = true;
			return false;
		}
	}

	private long projectedBytes(String record, long remainingReserve) throws IOException {
		long existingBytes = Files.exists(file) ? Files.size(file) : utf8Length(HEADER + '\n');
		return existingBytes + utf8Length(record) + remainingReserve;
	}

	private long terminalRecordReserve() {
		return entries.values().stream().mapToLong(this::terminalRecordReserve).sum();
	}

	private long terminalRecordReserve(Entry entry) {
		String key = key(entry.server(), entry.envelope());
		long reserve = utf8Length(removalRecord(key));
        if (entry.deferredUpdate()) reserve += utf8Length(READY + '\t' + encode(key) + '\n');
		if (!entry.awaitingReceiptRelease()) {
			reserve += utf8Length(completionRecord(key));
			String fence = legacyFenceRecord(key, true);
			String rejected = legacyRejectedRecord(key);
			reserve += utf8Length(fence) * 2L + utf8Length(rejected);
		}
		return reserve;
	}

	private boolean append(String record) {
		try {
			Files.createDirectories(file.getParent());
			if (!Files.exists(file, LinkOption.NOFOLLOW_LINKS)) {
				Path staged = file.resolveSibling(file.getFileName() + ".tmp");
				Files.writeString(staged, HEADER + '\n' + record, StandardCharsets.UTF_8,
						StandardOpenOption.CREATE, StandardOpenOption.TRUNCATE_EXISTING, StandardOpenOption.WRITE);
				DurableFiles.publishStagedFile(staged, file);
			} else {
				Files.writeString(file, record, StandardCharsets.UTF_8, StandardOpenOption.APPEND,
						StandardOpenOption.WRITE, LinkOption.NOFOLLOW_LINKS);
				DurableFiles.forceFile(file);
			}
			return true;
		} catch (IOException failure) {
			repairRequired = true;
			return false;
		}
	}

	private boolean compact() {
		try {
			StringBuilder text = new StringBuilder(HEADER).append('\n');
			for (Entry entry : entries.values()) {
				text.append(addRecord(entry.server(), entry.envelope(), entry.deferredUpdate()));
				if (entry.awaitingReceiptRelease()) {
					text.append(COMPLETED).append('\t').append(encode(key(entry.server(), entry.envelope()))).append('\n');
				} else if (entry.legacyDeliveryFenced()) {
					text.append(legacyFenceRecord(key(entry.server(), entry.envelope()), true));
				} else if (entry.legacyDeliveryRejected()) {
					text.append(legacyRejectedRecord(key(entry.server(), entry.envelope())));
				}
			}
			Path staged = file.resolveSibling(file.getFileName() + ".tmp");
			Files.writeString(staged, text, StandardCharsets.UTF_8, StandardOpenOption.CREATE,
					StandardOpenOption.TRUNCATE_EXISTING, StandardOpenOption.WRITE);
			DurableFiles.publishStagedFile(staged, file);
			journalRecords = entries.size() + (int) entries.values().stream()
					.filter(entry -> entry.awaitingReceiptRelease() || entry.legacyDeliveryFenced()
							|| entry.legacyDeliveryRejected()).count();
			repairRequired = false;
			return true;
		} catch (IOException failure) {
			return false;
		}
	}

	private static String addRecord(String server, JsonEnvelope envelope, boolean deferred) {
		return (deferred ? DEFERRED : ADD) + '\t' + encode(server) + '\t' + encode(JsonEnvelopeCodec.encode(envelope)) + '\n';
	}

	private static String completionRecord(String key) {
		return COMPLETED + '\t' + encode(key) + '\n';
	}

	private static String removalRecord(String key) {
		return REMOVE + '\t' + encode(key) + '\n';
	}

	private static String legacyFenceRecord(String key, boolean fenced) {
		return (fenced ? LEGACY_FENCED : LEGACY_UNFENCED) + '\t' + encode(key) + '\n';
	}

	private static String legacyRejectedRecord(String key) {
		return LEGACY_REJECTED + '\t' + encode(key) + '\n';
	}

	private static int utf8Length(String value) {
		return value.getBytes(StandardCharsets.UTF_8).length;
	}

	private static String key(String server, JsonEnvelope envelope) {
		if (server == null || server.isBlank() || envelope == null) return null;
		String subChannel = envelope.getSubChannel();
		if (!VotingPluginWire.SUB_VOTE.equals(subChannel)
				&& !VotingPluginWire.SUB_VOTE_ONLINE.equals(subChannel)
				&& !VotingPluginWire.SUB_VOTE_UPDATE.equals(subChannel)
				&& !VotingPluginWire.SUB_VOTE_DELAY_REJECTED.equals(subChannel)) return null;
		String voteId = envelope.getFields().get(VotingPluginWire.K_VOTE_ID);
		try {
			return normalized(server) + '|' + subChannel + '|' + UUID.fromString(voteId);
		} catch (RuntimeException invalid) {
			return null;
		}
	}

	private static String normalized(String value) {
		return value.trim().toLowerCase(Locale.ROOT);
	}

	private static String encode(String value) {
		return Base64.getUrlEncoder().withoutPadding().encodeToString(value.getBytes(StandardCharsets.UTF_8));
	}

	private static String decode(String value) {
		return new String(Base64.getUrlDecoder().decode(value), StandardCharsets.UTF_8);
	}
}
