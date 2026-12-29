package com.bencodez.votingplugin.user;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.UUID;

import com.google.gson.Gson;

/** One sequential batch per player. Cursor 0 is AnySite, each occurrence has EverySite then its own reward. */
final class OfflineVoteJournal {
	static final String KEY = "OfflineVoteJournal";
	static final String DELIMITER = "%line%";
	private static final Gson JSON = new Gson();
	enum Phase { READY, STARTED, UNKNOWN, CLOSED }

	private int version;
	UUID batch;
	Phase phase;
	int cursor;
	private int count;
	private String fingerprint;
	private int attempts;
	private long created;
	private long updated;
	private String outcome;
	private final ArrayList<String> history = new ArrayList<>();

	static OfflineVoteJournal read(String raw) {
		if (raw == null || raw.isEmpty()) return new OfflineVoteJournal();
		if (raw.length() > 16384) throw new IllegalStateException("Oversized offline journal");
		var journal = JSON.fromJson(raw, OfflineVoteJournal.class);
		if (journal == null || journal.fingerprint == null || journal.created <= 0
				|| journal.version != 1 || journal.batch == null || journal.phase == null
				|| journal.count < 1 || journal.cursor < 0 || journal.cursor > 2L * journal.count + 1
				|| journal.history.size() > 12) throw new IllegalStateException("Invalid offline journal");
		return journal;
	}

	void begin(String marker, int size, boolean legacy) {
		version = 1;
		batch = UUID.randomUUID();
		created = System.currentTimeMillis();
		count = size;
		cursor = 0;
		attempts = 0;
		fingerprint = digest(marker);
		phase = legacy ? Phase.UNKNOWN : Phase.READY;
		if (legacy) record("legacy-unknown", null);
		else update("prepared");
	}

	boolean matches(String marker) {
		return phase != null && phase != Phase.CLOSED && count == OfflineVoteBatch.split(marker).size()
				&& digest(marker).equals(fingerprint);
	}

	static String digest(String marker) {
		try {
			return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256")
					.digest(marker.getBytes(StandardCharsets.UTF_8)));
		} catch (NoSuchAlgorithmException impossible) {
			throw new AssertionError(impossible);
		}
	}

	void start() {
		phase = Phase.STARTED;
		attempts++;
		update("Completion unconfirmed");
	}

	void advance() {
		cursor++;
		phase = Phase.READY;
		update("checkpoint");
	}

	void update(String result) {
		outcome = result;
		updated = System.currentTimeMillis();
	}

	void record(String result, Throwable failure) {
		record(result, failure, null);
	}

	void record(String result, Throwable failure, OfflineVoteFailure.Reason reason) {
		// Snapshot refresh follows start(), which already counted the claim.
		if (("not-started".equals(result) && reason != OfflineVoteFailure.Reason.CACHE)
				|| "ack-pending".equals(result)) attempts++;
		update(result);
		StringBuilder entry = new StringBuilder(updated + " " + reference() + " " + result);
		if (reason != null) entry.append(" ").append(reason.text);
		// Messages, arguments and stack data can contain commands and credentials.
		for (int depth = 0; failure != null && depth < 6; depth++, failure = failure.getCause()) {
			String type = failure.getClass().getSimpleName();
			entry.append(" <- ").append(type.substring(0, Math.min(type.length(), 72)));
		}
		if (history.size() == 12) history.remove(0);
		history.add(entry.toString());
	}

	String reference() {
		return batch + "/" + stage();
	}

	boolean ackOnly() {
		return cursor == 2 * count + 1;
	}

	private String stage() {
		if (cursor == 0) return "AnySite";
		if (cursor > 2 * count) return "ack";
		return (cursor % 2 == 1 ? "EverySite#" : "site#") + ((cursor + 1) / 2);
	}

	String encode() {
		return JSON.toJson(this);
	}

	String describe() {
		return batch == null ? "" : " ref=" + reference() + " stage=" + stage() + " completed=" + cursor
				+ "/" + (2 * count + 1) + " phase=" + phase + " attempts=" + attempts
				+ " first=" + created + " last=" + updated + " outcome=" + outcome + " history=" + history;
	}
}
