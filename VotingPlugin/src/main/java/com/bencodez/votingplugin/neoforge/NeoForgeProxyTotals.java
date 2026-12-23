package com.bencodez.votingplugin.neoforge;

import java.util.Optional;

import com.bencodez.votingplugin.proxy.VoteTotalsSnapshot;

/** Absolute player totals the proxy committed for one vote while BungeeManageTotals is enabled. */
public record NeoForgeProxyTotals(int allTime, int month, int weekly, int daily, int points) {
    public NeoForgeProxyTotals {
        // The proxy counts the vote before forwarding it, so a committed snapshot is never empty.
        if (allTime < 1 || month < 0 || weekly < 0 || daily < 0) {
            throw new IllegalArgumentException("Proxy totals do not describe a counted vote");
        }
    }

    /** Empty when the proxy did not attach committed totals, which must never clear stored values. */
    static Optional<NeoForgeProxyTotals> read(String raw) {
        VoteTotalsSnapshot totals = VoteTotalsSnapshot.parseStorage(raw);
        try {
            return Optional.of(new NeoForgeProxyTotals(totals.getAllTimeTotal(), totals.getMonthTotal(),
                    totals.getWeeklyTotal(), totals.getDailyTotal(), totals.getPoints()));
        } catch (IllegalArgumentException missing) {
            return Optional.empty();
        }
    }
}
