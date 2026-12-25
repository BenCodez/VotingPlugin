package com.bencodez.votingplugin.neoforge;

import java.util.Objects;
import java.util.UUID;

/** Trusted internal vote input. This is not a network or public ingress API. */
public record NeoForgeVoteRequest(UUID voteId, UUID playerId, String playerName, String serviceSite,
        long voteTime, boolean realVote, boolean addTotals, boolean online, boolean wasOnline, Scope scope,
        NeoForgeProxyTotals proxyTotals) {
    public NeoForgeVoteRequest {
        Objects.requireNonNull(voteId, "voteId");
        Objects.requireNonNull(playerId, "playerId");
        Objects.requireNonNull(playerName, "playerName");
        Objects.requireNonNull(serviceSite, "serviceSite");
        Objects.requireNonNull(scope, "scope");
        if (proxyTotals != null && (addTotals || scope != Scope.COMPLETE)) {
            throw new IllegalArgumentException("Proxy totals require a complete vote without local increments");
        }
    }

    public NeoForgeVoteRequest(UUID voteId, UUID playerId, String playerName, String serviceSite,
            long voteTime, boolean realVote, boolean addTotals, boolean online, boolean wasOnline, Scope scope) {
        this(voteId, playerId, playerName, serviceSite, voteTime, realVote, addTotals,
                online, wasOnline, scope, null);
    }

    public NeoForgeVoteRequest(UUID voteId, UUID playerId, String playerName, String serviceSite,
            long voteTime, boolean realVote, boolean addTotals, boolean online, Scope scope) {
        this(voteId, playerId, playerName, serviceSite, voteTime, realVote, addTotals,
                online, online, scope);
    }

    /**
     * ACCOUNTING_ONLY is deliberately test/internal. COMPLETE is durably
     * retained without accounting mutation until its full pipeline exists.
     */
    public enum Scope { ACCOUNTING_ONLY, COMPLETE }
}
