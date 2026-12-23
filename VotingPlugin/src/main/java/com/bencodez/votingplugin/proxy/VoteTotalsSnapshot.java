package com.bencodez.votingplugin.proxy;

import java.text.NumberFormat;
import java.util.LinkedHashMap;
import java.util.Locale;
import java.util.Map;
import java.util.UUID;
import java.util.regex.Pattern;

import lombok.Getter;
import lombok.Setter;

public class VoteTotalsSnapshot {

	private static final String SEP = "//";
	private static final Pattern SEP_PATTERN = Pattern.compile(Pattern.quote(SEP));

	// Current storage version
	private static final int CURRENT_VERSION = 2;
	private static final String LOCAL_ORIGIN = "local-proxy-origin-v1";
	private static final String COMMIT_REVISION = "commit:";
	/** Order in which the proxy committed these totals; zero when an older proxy did not record it. */
	@Getter
	@Setter
	private long commitRevision;
	/** Trusted cache provenance; shared ingress must clear it before admission. */
	@Getter
	@Setter
	private boolean localProxyOrigin;
	@Getter
	@Setter
	private String localOriginProof = "";
	public void setLocalProxyOrigin(boolean value) {
		localProxyOrigin = value;
		if (!value) localOriginProof = "";
	}

	@Getter
	@Setter
	private int allTimeTotal;
	@Getter
	@Setter
	private int monthTotal;
	@Getter
	@Setter
	private int weeklyTotal;
	@Getter
	@Setter
	private int dailyTotal;
	@Getter
	@Setter
	private int points;

	@Getter
	@Setter
	private int votePartyCurrent;
	@Getter
	@Setter
	private int votePartyRequired;

	@Getter
	@Setter
	private int dateMonthTotal;
	@Getter
	@Setter
	@Deprecated
	private UUID voteUUID;

	public VoteTotalsSnapshot() {
	}

	public VoteTotalsSnapshot(int allTimeTotal, int monthTotal, int weeklyTotal, int dailyTotal, int points,
			int votePartyCurrent, int votePartyRequired, int dateMonthTotal) {
		this.allTimeTotal = allTimeTotal;
		this.monthTotal = monthTotal;
		this.weeklyTotal = weeklyTotal;
		this.dailyTotal = dailyTotal;
		this.points = points;
		this.votePartyCurrent = votePartyCurrent;
		this.votePartyRequired = votePartyRequired;
		this.dateMonthTotal = dateMonthTotal;
	}

	@Deprecated
	public VoteTotalsSnapshot(int allTimeTotal, int monthTotal, int weeklyTotal, int dailyTotal, int points,
			int votePartyCurrent, int votePartyRequired, int dateMonthTotal, UUID voteUUID) {
		this.allTimeTotal = allTimeTotal;
		this.monthTotal = monthTotal;
		this.weeklyTotal = weeklyTotal;
		this.dailyTotal = dailyTotal;
		this.points = points;
		this.votePartyCurrent = votePartyCurrent;
		this.votePartyRequired = votePartyRequired;
		this.dateMonthTotal = dateMonthTotal;
		this.voteUUID = voteUUID;
	}

	public static VoteTotalsSnapshot parseStorage(String raw) {
		VoteTotalsSnapshot out = new VoteTotalsSnapshot();
		if (raw == null || raw.isEmpty()) {
			return out;
		}

		String[] t = SEP_PATTERN.split(VoteOccurrenceMetadata.stripCanonicalSuffix(raw), -1);
		if (t.length < 5) {
			return out;
		}

		int idx = 0;
		int version = 1; // legacy default

		// Versioned?
		if (t[0].startsWith("v")) {
			version = parseInt(t[0].substring(1), 1);
			idx = 1;
		}

		switch (version) {
		case 1:
			parseV1(out, t, idx);
			break;
		case 2:
			parseV2(out, t, idx);
			break;
		default:
			// Unknown future version → best-effort using v2 layout
			parseV2(out, t, idx);
			break;
		}

		if ("v2".equals(t[0]) && t.length > 9 && t[t.length - 1].startsWith(COMMIT_REVISION)) {
			String revision = t[t.length - 1].substring(COMMIT_REVISION.length());
			try { out.commitRevision = Math.max(0L, Long.parseLong(revision)); }
			catch (NumberFormatException malformed) { out.commitRevision = 0L; }
			// Only the exact written form is removed, so altered text cannot restore origin below.
			if (out.commitRevision > 0 && Long.toString(out.commitRevision).equals(revision))
				t = java.util.Arrays.copyOf(t, t.length - 1);
			else out.commitRevision = 0L;
		}

		// Old v2 readers ignore trailing fields. Missing/unknown/malformed markers
		// remain unclassified; never infer authority from totals or a current config.
		if ("v2".equals(t[0]) && t.length == 10 && t[9].length() <= 1024) {
			out.localProxyOrigin = LOCAL_ORIGIN.equals(t[9]) || t[9].startsWith(LOCAL_ORIGIN + ":");
			if (out.localProxyOrigin && t[9].startsWith(LOCAL_ORIGIN + ":"))
				out.localOriginProof = t[9].substring(LOCAL_ORIGIN.length() + 1);
		}
		return out;
	}

	/*
	 * ========================= Writers (always v2) =========================
	 */

	public String toStorageString() {
		return "v" + CURRENT_VERSION + SEP + allTimeTotal + SEP + monthTotal + SEP + weeklyTotal + SEP + dailyTotal
				+ SEP + points + SEP + votePartyCurrent + SEP + votePartyRequired + SEP + dateMonthTotal
				+ (localProxyOrigin ? SEP + LOCAL_ORIGIN + (localOriginProof.isEmpty() ? "" : ":" + localOriginProof) : "")
				+ (commitRevision > 0 ? SEP + COMMIT_REVISION + commitRevision : "");
	}

	@Override
	public String toString() {
		return toStorageString();
	}

	/**
	 * Applies this snapshot to total placeholders used in a vote broadcast.
	 *
	 * The backend may receive a standalone broadcast before rollover totals are
	 * committed. Replacing these placeholders before PlaceholderAPI runs lets that
	 * one message use the proxy's projected values without mutating player storage.
	 *
	 * @param input broadcast line
	 * @return line with VotingPlugin total placeholders replaced
	 */
	public String applyBroadcastPlaceholders(String input) {
		return applyBroadcastPlaceholders(input, false);
	}

	/**
	 * Applies this snapshot using the configured primary monthly total.
	 *
	 * @param input broadcast line
	 * @param useDateMonthTotal whether dated monthly totals are primary
	 * @return line with VotingPlugin total placeholders replaced
	 */
	public String applyBroadcastPlaceholders(String input, boolean useDateMonthTotal) {
		if (input == null || input.isEmpty()) {
			return input;
		}

		NumberFormat numberFormat = NumberFormat.getNumberInstance(Locale.US);
		int primaryMonthTotal = useDateMonthTotal && dateMonthTotal >= 0 ? dateMonthTotal : monthTotal;
		Map<String, String> placeholders = new LinkedHashMap<>();
		placeholders.put("AllTimeTotal", Integer.toString(allTimeTotal));
		placeholders.put("MonthTotal", Integer.toString(monthTotal));
		placeholders.put("WeeklyTotal", Integer.toString(weeklyTotal));
		placeholders.put("DailyTotal", Integer.toString(dailyTotal));
		placeholders.put("Points", Integer.toString(points));
		placeholders.put("Points_Format", numberFormat.format(points));
		placeholders.put("VotingPlugin_alltimetotal", Integer.toString(allTimeTotal));
		placeholders.put("VotingPlugin_total", Integer.toString(primaryMonthTotal));
		placeholders.put("VotingPlugin_total_alltime", Integer.toString(allTimeTotal));
		placeholders.put("VotingPlugin_total_monthly", Integer.toString(primaryMonthTotal));
		placeholders.put("VotingPlugin_total_weekly", Integer.toString(weeklyTotal));
		placeholders.put("VotingPlugin_total_daily", Integer.toString(dailyTotal));
		placeholders.put("VotingPlugin_points", Integer.toString(points));
		placeholders.put("VotingPlugin_points_format", numberFormat.format(points));
		placeholders.put("VotingPlugin_BungeeVotePartyVotesCurrent", Integer.toString(votePartyCurrent));
		placeholders.put("VotingPlugin_BungeeVotePartyVotesNeeded",
				Integer.toString(votePartyRequired - votePartyCurrent));
		placeholders.put("VotingPlugin_BungeeVotePartyVotesRequired", Integer.toString(votePartyRequired));

		String output = input;
		for (Map.Entry<String, String> placeholder : placeholders.entrySet()) {
			output = output.replaceAll("(?i)" + Pattern.quote("%" + placeholder.getKey() + "%"),
					java.util.regex.Matcher.quoteReplacement(placeholder.getValue()));
		}
		return output;
	}

	// Legacy (milestoneCount exists, but ignored)
	private static void parseV1(VoteTotalsSnapshot out, String[] t, int i) {
		out.allTimeTotal = parseInt(t, i++, 0);
		out.monthTotal = parseInt(t, i++, 0);
		out.weeklyTotal = parseInt(t, i++, 0);
		out.dailyTotal = parseInt(t, i++, 0);
		out.points = parseInt(t, i++, 0);

		i++; // skip milestoneCount

		out.votePartyCurrent = parseInt(t, i++, 0);
		out.votePartyRequired = parseInt(t, i++, 0);
		out.dateMonthTotal = parseInt(t, i++, 0);
		out.voteUUID = parseUUID(t, i);
	}

	// Current (no milestoneCount)
	private static void parseV2(VoteTotalsSnapshot out, String[] t, int i) {
		out.allTimeTotal = parseInt(t, i++, 0);
		out.monthTotal = parseInt(t, i++, 0);
		out.weeklyTotal = parseInt(t, i++, 0);
		out.dailyTotal = parseInt(t, i++, 0);
		out.points = parseInt(t, i++, 0);

		out.votePartyCurrent = parseInt(t, i++, 0);
		out.votePartyRequired = parseInt(t, i++, 0);
		out.dateMonthTotal = parseInt(t, i++, 0);
		out.voteUUID = parseUUID(t, i);
	}

	/*
	 * ========================= Helpers =========================
	 */

	private static int parseInt(String[] t, int idx, int def) {
		if (idx < 0 || idx >= t.length)
			return def;
		try {
			return Integer.parseInt(t[idx].trim());
		} catch (Exception e) {
			return def;
		}
	}

	private static int parseInt(String s, int def) {
		try {
			return Integer.parseInt(s);
		} catch (Exception e) {
			return def;
		}
	}

	private static UUID parseUUID(String[] t, int idx) {
		if (idx < 0 || idx >= t.length)
			return null;
		String s = t[idx].trim();
		if (s.isEmpty() || "null".equalsIgnoreCase(s))
			return null;
		try {
			return UUID.fromString(s);
		} catch (Exception e) {
			return null;
		}
	}
}
