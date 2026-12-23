package com.bencodez.votingplugin.neoforge;

import java.util.Optional;

import com.bencodez.votingplugin.proxy.VoteOccurrenceMetadata;
import com.bencodez.votingplugin.proxy.VoteTotalsSnapshot;

/** Absolute player totals the proxy committed for one vote while BungeeManageTotals is enabled. */
public record NeoForgeProxyTotals(int allTime, int month, int weekly, int daily, int points,
        long revision) {
    public NeoForgeProxyTotals {
        // The proxy counts the vote before forwarding it, so a committed snapshot is never empty.
        if (allTime < 1 || month < 0 || weekly < 0 || daily < 0 || revision < 0) {
            throw new IllegalArgumentException("Proxy totals do not describe a counted vote");
        }
    }

    /** Proxies that do not record a commit revision are ordered by vote time instead. */
    long orderFor(long voteTime) {
        return revision > 0 ? revision : voteTime;
    }

    /**
     * Empty when the proxy did not attach committed totals, which must never clear stored values.
     * The shared snapshot parser turns unreadable numbers into zero, so the fields are read strictly here.
     */
    static Optional<NeoForgeProxyTotals> read(String raw) {
        if (raw == null) return Optional.empty();
        String[] fields = VoteOccurrenceMetadata.stripCanonicalSuffix(raw).split("//", -1);
        // Every known layout starts with these five totals, after an optional version.
        int first = fields[0].equals("v1") || fields[0].equals("v2") ? 1 : 0;
        if (fields.length < first + 5) return Optional.empty();
        try {
            return Optional.of(new NeoForgeProxyTotals(Integer.parseInt(fields[first].trim()),
                    Integer.parseInt(fields[first + 1].trim()), Integer.parseInt(fields[first + 2].trim()),
                    Integer.parseInt(fields[first + 3].trim()), Integer.parseInt(fields[first + 4].trim()),
                    VoteTotalsSnapshot.parseStorage(raw).getCommitRevision()));
        } catch (IllegalArgumentException unusable) {
            return Optional.empty();
        }
    }
}
