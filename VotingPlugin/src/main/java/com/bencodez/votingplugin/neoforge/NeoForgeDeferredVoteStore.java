package com.bencodez.votingplugin.neoforge;

import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.ArrayList;
import java.util.Base64;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.LinkedHashSet;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.TimeUnit;
import java.util.logging.Logger;

import com.bencodez.advancedcore.api.user.usercache.keys.UserDataKey;
import com.bencodez.advancedcore.api.user.usercache.keys.UserDataKeyString;
import com.bencodez.advancedcore.core.user.storage.SqlUserStorage;
import com.bencodez.advancedcore.core.user.storage.sql.SqlUserBackend;
import com.bencodez.advancedcore.core.user.storage.sql.SqliteUserBackend;
import com.bencodez.simpleapi.sql.Column;
import com.bencodez.simpleapi.sql.data.DataValue;
import com.bencodez.simpleapi.sql.data.DataValueString;
import com.bencodez.votingplugin.core.vote.SharedVoteIdentity;
import com.bencodez.votingplugin.core.vote.SharedVoteInput;

/** Ordered, bounded storage for complete votes and their completion receipts. */
public final class NeoForgeDeferredVoteStore {
    private static final Logger LOGGER = Logger.getLogger(NeoForgeDeferredVoteStore.class.getName());
    static final String DEFERRED_VOTES = "DeferredVotes";
    static final String COMPLETED_DEFERRED_VOTES = "CompletedDeferredVotes";
    static final int MAX_DEFERRED_PER_USER = 64;
    static final int MAX_DEFERRED_TOTAL = 4_096;
    static final int MAX_COMPLETED_PER_USER = 4_096;
    static final int MAX_COMPLETED_TOTAL = 262_144;
    private static final String VERSION = "v1";
    private static final String RELEASED_VERSION = "v2";
    private static final int MAX_RELEASED_PER_USER = 4_096;
    private static final int MAX_RELEASED_TOTAL = 262_144;
    private static final long RELEASED_RETENTION_MILLIS = TimeUnit.DAYS.toMillis(7);
    private static final String PENDING_VERSION = "v2";
    private static final String QUARANTINED_PENDING_VERSION = "v3";
    private static final String RELEASE_REQUESTED_PENDING_VERSION = "v4";
    private static final String PROXY_TOTALS_PENDING_VERSION = "v5";
    private static final String PENDING_INDEX = "VotingPlugin_NeoForgeDeferredPending";
    private static final String COMPLETED_INDEX = "VotingPlugin_NeoForgeDeferredCompleted";
    private static final Base64.Encoder ENCODER = Base64.getUrlEncoder().withoutPadding();
    private static final Base64.Decoder DECODER = Base64.getUrlDecoder();

    private final SqlUserBackend backend;
    private final int perUserLimit;
    private final int totalLimit;
    private final int completedPerUserLimit;
    private final int completedTotalLimit;
    private final int releasedPerUserLimit;
    private final int releasedTotalLimit;
    private final Set<OccurrenceKey> activeClaims = new HashSet<>();
    private final Set<UUID> replayCandidates = new LinkedHashSet<>();
    private final Map<UUID, Integer> receiptReservationsByUser = new HashMap<>();
    private int receiptReservationsTotal;
    private final Map<UUID, Integer> releasedReservationsByUser = new HashMap<>();
    private int releasedReservationsTotal;
    private int retainedCount = -1;
    private int completedCount = -1;
    private int releasedCount = -1;
    private boolean replayCandidatesInitialized;
    private volatile boolean rowIndexesInitialized;

    NeoForgeDeferredVoteStore(SqlUserBackend backend) {
        this(backend, MAX_DEFERRED_PER_USER, MAX_DEFERRED_TOTAL,
                MAX_COMPLETED_PER_USER, MAX_COMPLETED_TOTAL);
    }

    NeoForgeDeferredVoteStore(SqlUserBackend backend, int perUserLimit, int totalLimit) {
        this(backend, perUserLimit, totalLimit,
                MAX_COMPLETED_PER_USER, MAX_COMPLETED_TOTAL);
    }

    NeoForgeDeferredVoteStore(SqlUserBackend backend, int perUserLimit, int totalLimit,
            int completedPerUserLimit, int completedTotalLimit) {
        this(backend, perUserLimit, totalLimit, completedPerUserLimit, completedTotalLimit,
                MAX_RELEASED_PER_USER);
    }

    NeoForgeDeferredVoteStore(SqlUserBackend backend, int perUserLimit, int totalLimit,
            int completedPerUserLimit, int completedTotalLimit, int releasedPerUserLimit) {
        this(backend, perUserLimit, totalLimit, completedPerUserLimit, completedTotalLimit,
                releasedPerUserLimit, MAX_RELEASED_TOTAL);
    }

    NeoForgeDeferredVoteStore(SqlUserBackend backend, int perUserLimit, int totalLimit,
            int completedPerUserLimit, int completedTotalLimit, int releasedPerUserLimit,
            int releasedTotalLimit) {
        this.backend = Objects.requireNonNull(backend, "backend");
        if (perUserLimit <= 0 || totalLimit <= 0
                || completedPerUserLimit <= 0 || completedTotalLimit <= 0
                || releasedPerUserLimit <= 0 || releasedTotalLimit <= 0) {
            throw new IllegalArgumentException("limits must be positive");
        }
        this.perUserLimit = perUserLimit;
        this.totalLimit = totalLimit;
        this.completedPerUserLimit = completedPerUserLimit;
        this.completedTotalLimit = completedTotalLimit;
        this.releasedPerUserLimit = releasedPerUserLimit;
        this.releasedTotalLimit = releasedTotalLimit;
    }

    static List<UserDataKey> storageKeys() {
        return List.of(new UserDataKeyString(DEFERRED_VOTES).setColumnType("MEDIUMTEXT"),
                new UserDataKeyString(COMPLETED_DEFERRED_VOTES).setColumnType("MEDIUMTEXT"));
    }

    synchronized DeferralResult defer(SharedVoteIdentity identity, SharedVoteInput input, NeoForgeVoteSite site,
            NeoForgeVoteAccountingDecision accountingDecision) {
        Objects.requireNonNull(identity, "identity");
        Objects.requireNonNull(input, "input");
        Objects.requireNonNull(site, "site");
        Objects.requireNonNull(accountingDecision, "accountingDecision");
        NeoForgeDeferredVote vote = new NeoForgeDeferredVote(input.voteId(), identity.uuid(), identity.playerName(),
                input.serviceSite(), site.key(), input.voteTime(), input.realVote(), input.addTotals(), input.wasOnline(),
                accountingDecision);
        SqlUserStorage user = backend.user(identity.uuid());
        Map<String, DataValue> existingRow = row(user.readRow(backend.storageType()));
        List<CompletionReceipt> existingCompleted = parseCompleted(value(existingRow, COMPLETED_DEFERRED_VOTES));
        if (containsReceipt(existingCompleted, vote.voteId())) {
            reconcileCompleted(identity.uuid(), vote.voteId());
            return new DeferralResult(Status.ALREADY_COMPLETED, List.of());
        }
        List<NeoForgeDeferredVote> existingPending = parsePending(value(existingRow, DEFERRED_VOTES), identity.uuid());
        if (existingPending.stream().anyMatch(queued -> queued.voteId().equals(vote.voteId()))) {
            return new DeferralResult(Status.ALREADY_RETAINED, List.copyOf(existingPending));
        }
        ensureCounts();
        if (existingPending.size() >= perUserLimit || retainedCount >= totalLimit) {
            return new DeferralResult(Status.CAPACITY_REACHED, List.copyOf(existingPending));
        }
        Mutation<DeferralResult> mutation = user.transaction(backend.storageType(), Map.of(), scope -> {
            Map<String, DataValue> row = row(scope.readRow());
            List<CompletionReceipt> completed = parseCompleted(value(row, COMPLETED_DEFERRED_VOTES));
            if (containsReceipt(completed, vote.voteId())) {
                return new Mutation<>(new DeferralResult(Status.ALREADY_COMPLETED, List.of()), 0, 0);
            }
            List<NeoForgeDeferredVote> pending = parsePending(value(row, DEFERRED_VOTES), identity.uuid());
            if (pending.stream().anyMatch(queued -> queued.voteId().equals(vote.voteId()))) {
                return new Mutation<>(new DeferralResult(Status.ALREADY_RETAINED, List.copyOf(pending)), 0, 0);
            }
            if (pending.size() >= perUserLimit || retainedCount >= totalLimit) {
                return new Mutation<>(new DeferralResult(Status.CAPACITY_REACHED, List.copyOf(pending)), 0, 0);
            }
            pending.add(vote);
            scope.writeValues(Map.of(
                    NeoForgeVoteAccountingStore.PLAYER_NAME, new DataValueString(identity.playerName()),
                    DEFERRED_VOTES, new DataValueString(serializePending(pending)),
                    COMPLETED_DEFERRED_VOTES, new DataValueString(serializeCompleted(completed))));
            return new Mutation<>(new DeferralResult(Status.RETAINED, List.copyOf(pending)), 1, 0);
        });
        applyCounts(mutation);
        if (mutation.value().status() == Status.RETAINED
                || mutation.value().status() == Status.ALREADY_RETAINED) {
            replayCandidates.add(identity.uuid());
        }
        if (mutation.value().status() == Status.ALREADY_COMPLETED) {
            reconcileCompleted(identity.uuid(), vote.voteId());
        }
        return mutation.value();
    }

    /** Returns the retained votes in admission order for one player. */
    public synchronized List<NeoForgeDeferredVote> pending(UUID playerId) {
        Objects.requireNonNull(playerId, "playerId");
        List<NeoForgeDeferredVote> pending = readState(backend.user(playerId), playerId).pending();
        if (pending.isEmpty()) replayCandidates.remove(playerId);
        else replayCandidates.add(playerId);
        return List.copyOf(pending);
    }

    /** Returns the cached replay candidates, discovering only durable replay rows after restart. */
    public synchronized List<UUID> users() {
        initializeDurableState();
        return List.copyOf(replayCandidates);
    }

    public synchronized OccurrenceState state(UUID playerId, UUID voteId) {
        Objects.requireNonNull(playerId, "playerId");
        Objects.requireNonNull(voteId, "voteId");
        Map<String, DataValue> row = row(backend.user(playerId).readRow(backend.storageType()));
        if (containsReceipt(parseCompleted(value(row, COMPLETED_DEFERRED_VOTES)), voteId)) {
            reconcileCompleted(playerId, voteId);
            return OccurrenceState.COMPLETED;
        }
        return parsePending(value(row, DEFERRED_VOTES), playerId).stream()
                .anyMatch(vote -> vote.voteId().equals(voteId))
                ? OccurrenceState.PENDING : OccurrenceState.UNKNOWN;
    }

    /**
     * Claims one pending occurrence only when its completion receipt has capacity.
     * A process crash releases the in-memory reservation while leaving the durable
     * pending payload unchanged; the next claim checks durable capacity again.
     */
    public synchronized Optional<Claim> claim(UUID playerId, UUID voteId) {
        return claimForReplay(playerId, voteId).optionalClaim();
    }

    synchronized ClaimAttempt claimForReplay(UUID playerId, UUID voteId) {
        Objects.requireNonNull(playerId, "playerId");
        Objects.requireNonNull(voteId, "voteId");
        OccurrenceKey key = new OccurrenceKey(playerId, voteId);
        if (activeClaims.contains(key)) return new ClaimAttempt(ClaimStatus.ACTIVE, null);
        Map<String, DataValue> row = row(backend.user(playerId).readRow(backend.storageType()));
        List<CompletionReceipt> completed = parseCompleted(value(row, COMPLETED_DEFERRED_VOTES));
        if (containsReceipt(completed, voteId)) {
            reconcileCompleted(playerId, voteId);
            return new ClaimAttempt(ClaimStatus.ALREADY_COMPLETED, null);
        }
        Optional<NeoForgeDeferredVote> vote = parsePending(value(row, DEFERRED_VOTES), playerId).stream()
                .filter(candidate -> candidate.voteId().equals(voteId)).findFirst();
        if (vote.isEmpty()) return new ClaimAttempt(ClaimStatus.NOT_PENDING, null);
        if (vote.get().quarantined()) return new ClaimAttempt(ClaimStatus.QUARANTINED, null);
        ensureCounts();
        boolean released = vote.get().releaseRequested();
        if (released) {
            if (releasedCount >= releasedTotalLimit) refreshReleasedReceiptCountAndPrune();
            if (releasedReceiptCount(completed) + releasedReservationsByUser.getOrDefault(playerId, 0)
                    >= releasedPerUserLimit || releasedCount + releasedReservationsTotal >= releasedTotalLimit)
                return new ClaimAttempt(ClaimStatus.RECEIPT_CAPACITY_REACHED, null);
        } else if (activeReceiptCount(completed) + receiptReservationsByUser.getOrDefault(playerId, 0)
                >= completedPerUserLimit || completedCount + receiptReservationsTotal >= completedTotalLimit) {
            return new ClaimAttempt(ClaimStatus.RECEIPT_CAPACITY_REACHED, null);
        }
        activeClaims.add(key);
        if (released) {
            releasedReservationsByUser.merge(playerId, 1, Integer::sum);
            releasedReservationsTotal++;
        } else {
            receiptReservationsByUser.merge(playerId, 1, Integer::sum);
            receiptReservationsTotal++;
        }
        return new ClaimAttempt(ClaimStatus.CLAIMED, new Claim(key, vote.get()));
    }

    /** Durably prevents automatic replay after an external effect may have happened. */
    synchronized QuarantineResult quarantine(UUID playerId, UUID voteId) {
        Objects.requireNonNull(playerId, "playerId");
        Objects.requireNonNull(voteId, "voteId");
        OccurrenceKey key = new OccurrenceKey(playerId, voteId);
        if (activeClaims.contains(key)) {
            throw new IllegalStateException("Cannot quarantine an active deferred vote claim");
        }
        QuarantineResult result = backend.user(playerId).transaction(backend.storageType(), Map.of(), scope -> {
            Map<String, DataValue> row = row(scope.readRow());
            if (containsReceipt(parseCompleted(value(row, COMPLETED_DEFERRED_VOTES)), voteId)) {
                return QuarantineResult.ALREADY_COMPLETED;
            }
            List<NeoForgeDeferredVote> pending = parsePending(value(row, DEFERRED_VOTES), playerId);
            for (int index = 0; index < pending.size(); index++) {
                NeoForgeDeferredVote vote = pending.get(index);
                if (!vote.voteId().equals(voteId)) continue;
                if (vote.quarantined()) return QuarantineResult.ALREADY_QUARANTINED;
                pending.set(index, vote.quarantinedCopy());
                scope.writeValues(Map.of(DEFERRED_VOTES, new DataValueString(serializePending(pending))));
                return QuarantineResult.QUARANTINED;
            }
            return QuarantineResult.NOT_PENDING;
        });
        if (result == QuarantineResult.ALREADY_COMPLETED) reconcileCompleted(playerId, voteId);
        return result;
    }

    private synchronized FenceResult setExternalEffectFence(Claim claim, boolean fenced) {
        Objects.requireNonNull(claim, "claim");
        if (claim.owner != this || claim.closed || !activeClaims.contains(claim.key)) {
            throw new IllegalStateException("Deferred vote claim is no longer active");
        }
        return backend.user(claim.key.playerId()).transaction(backend.storageType(), Map.of(), scope -> {
            Map<String, DataValue> row = row(scope.readRow());
            if (containsReceipt(parseCompleted(value(row, COMPLETED_DEFERRED_VOTES)), claim.key.voteId())) {
                return FenceResult.ALREADY_COMPLETED;
            }
            List<NeoForgeDeferredVote> pending = parsePending(value(row, DEFERRED_VOTES), claim.key.playerId());
            for (int index = 0; index < pending.size(); index++) {
                NeoForgeDeferredVote vote = pending.get(index);
                if (!vote.voteId().equals(claim.key.voteId())) continue;
                if (vote.quarantined() == fenced) {
                    return fenced ? FenceResult.ALREADY_FENCED : FenceResult.ALREADY_REPLAYABLE;
                }
                pending.set(index, fenced ? vote.quarantinedCopy() : vote.replayableCopy());
                scope.writeValues(Map.of(DEFERRED_VOTES, new DataValueString(serializePending(pending))));
                return fenced ? FenceResult.FENCED : FenceResult.REPLAYABLE;
            }
            return FenceResult.NOT_PENDING;
        });
    }

    private synchronized CompletionOutcome complete(Claim claim, NeoForgeVoteAccountingStore accounting,
            NeoForgeVoteSite site, boolean currentlyOnline, String currentPlayerName) {
        Objects.requireNonNull(claim, "claim");
        if (claim.owner != this || claim.closed || !activeClaims.contains(claim.key)) {
            throw new IllegalStateException("Deferred vote claim is no longer active");
        }
        ensureCounts();
        Mutation<CompletionOutcome> mutation = backend.user(claim.key.playerId()).transaction(
                backend.storageType(), Map.of(), scope -> {
                    List<Column> lockedRow = scope.readRow();
                    Map<String, DataValue> row = row(lockedRow);
                    List<CompletionReceipt> completed = parseCompleted(value(row, COMPLETED_DEFERRED_VOTES));
                    if (containsReceipt(completed, claim.key.voteId())) {
                        List<NeoForgeDeferredVote> pending;
                        try {
                            pending = parsePending(value(row, DEFERRED_VOTES), claim.key.playerId());
                        } catch (MalformedDeferredVoteData malformedPending) {
                            return new Mutation<>(new CompletionOutcome(CompletionResult.ALREADY_COMPLETED, null), 0, 0);
                        }
                        int removed = removePending(pending, claim.key.voteId());
                        if (removed > 0) {
                            scope.writeValues(Map.of(DEFERRED_VOTES, new DataValueString(serializePending(pending))));
                        }
                        return new Mutation<>(new CompletionOutcome(CompletionResult.ALREADY_COMPLETED, null), -removed, 0);
                    }
                    List<NeoForgeDeferredVote> pending = parsePending(value(row, DEFERRED_VOTES), claim.key.playerId());
                    boolean isPending = pending.stream().anyMatch(vote -> vote.voteId().equals(claim.key.voteId()));
                    if (!isPending) {
                        return new Mutation<>(new CompletionOutcome(CompletionResult.NOT_PENDING, null), 0, 0);
                    }
                    if (claim.vote.releaseRequested()
                            ? releasedReceiptCount(completed) >= releasedPerUserLimit || releasedCount >= releasedTotalLimit
                            : activeReceiptCount(completed) >= completedPerUserLimit || completedCount >= completedTotalLimit) {
                        return new Mutation<>(new CompletionOutcome(CompletionResult.RECEIPT_CAPACITY_REACHED, null), 0, 0);
                    }
                    NeoForgeVoteAccountingStore.PreparedAccounting prepared = accounting == null ? null
                            : accounting.prepareDeferred(claim.vote, site, lockedRow, currentlyOnline,
                                    currentPlayerName);
                    completed.add(new CompletionReceipt(claim.key.voteId(),
                            claim.vote.releaseRequested() ? System.currentTimeMillis() : 0L));
                    int removed = removePending(pending, claim.key.voteId());
                    HashMap<String, DataValue> updates = new HashMap<>();
                    if (prepared != null) updates.putAll(prepared.updates());
                    updates.put(DEFERRED_VOTES, new DataValueString(serializePending(pending)));
                    updates.put(COMPLETED_DEFERRED_VOTES, new DataValueString(serializeCompleted(completed)));
                    scope.writeValues(updates);
                    return new Mutation<>(new CompletionOutcome(CompletionResult.COMPLETED,
                            prepared == null ? null : prepared.account()), -removed,
                            claim.vote.releaseRequested() ? 0 : 1, claim.vote.releaseRequested() ? 1 : 0);
                });
        applyCounts(mutation);
        if (mutation.value().result() != CompletionResult.RECEIPT_CAPACITY_REACHED) {
            releaseReservation(claim);
        }
        return mutation.value();
    }

    synchronized ReleaseResult release(UUID playerId, UUID voteId) {
        Objects.requireNonNull(playerId, "playerId");
        Objects.requireNonNull(voteId, "voteId");
        boolean expiredTarget = parseCompleted(value(row(backend.user(playerId)
                .readRow(backend.storageType())), COMPLETED_DEFERRED_VOTES)).stream()
                .anyMatch(receipt -> receipt.voteId().equals(voteId) && receipt.released() && receipt.expired());
        ensureCounts();
        if (releasedCount >= releasedTotalLimit) refreshReleasedReceiptCountAndPrune();
        ReleaseMutation mutation = backend.user(playerId).transaction(
                backend.storageType(), Map.of(), scope -> {
                    Map<String, DataValue> lockedRow = row(scope.readRow());
                    List<CompletionReceipt> completed = parseCompleted(value(lockedRow, COMPLETED_DEFERRED_VOTES));
                    for (int index = 0; index < completed.size(); index++) {
                        CompletionReceipt receipt = completed.get(index);
                        if (!receipt.voteId().equals(voteId)) continue;
                        if (receipt.released()) {
                            if (receipt.expired()) {
                                completed.removeIf(candidate -> candidate.released() && candidate.expired());
                                if (releasedReceiptCount(completed) + releasedReservationsByUser.getOrDefault(playerId, 0) >= releasedPerUserLimit
                                        || releasedCount + releasedReservationsTotal >= releasedTotalLimit) {
                                    scope.writeValues(Map.of(COMPLETED_DEFERRED_VOTES,
                                            new DataValueString(serializeCompleted(completed))));
                                    return new ReleaseMutation(ReleaseResult.RELEASE_CAPACITY_REACHED, 0, 0);
                                }
                                completed.add(new CompletionReceipt(voteId, System.currentTimeMillis()));
                                scope.writeValues(Map.of(COMPLETED_DEFERRED_VOTES,
                                        new DataValueString(serializeCompleted(completed))));
                                return new ReleaseMutation(ReleaseResult.ALREADY_RELEASED, 0, 1);
                            }
                            return new ReleaseMutation(ReleaseResult.ALREADY_RELEASED, 0, 0);
                        }
                        completed.removeIf(candidate -> candidate.released() && candidate.expired());
                        if (releasedReceiptCount(completed) + releasedReservationsByUser.getOrDefault(playerId, 0) >= releasedPerUserLimit
                                || releasedCount + releasedReservationsTotal >= releasedTotalLimit) {
                            scope.writeValues(Map.of(COMPLETED_DEFERRED_VOTES,
                                    new DataValueString(serializeCompleted(completed))));
                            return new ReleaseMutation(ReleaseResult.RELEASE_CAPACITY_REACHED, 0, 0);
                        }
                        index = completed.indexOf(receipt);
                        completed.set(index, new CompletionReceipt(voteId, System.currentTimeMillis()));
                        scope.writeValues(Map.of(COMPLETED_DEFERRED_VOTES,
                                new DataValueString(serializeCompleted(completed))));
                        return new ReleaseMutation(ReleaseResult.RELEASED, -1, 1);
                    }
                    if (expiredTarget) {
                        if (releasedReceiptCount(completed) + releasedReservationsByUser.getOrDefault(playerId, 0) >= releasedPerUserLimit
                                || releasedCount + releasedReservationsTotal >= releasedTotalLimit) {
                            return new ReleaseMutation(ReleaseResult.RELEASE_CAPACITY_REACHED, 0, 0);
                        }
                        completed.add(new CompletionReceipt(voteId, System.currentTimeMillis()));
                        scope.writeValues(Map.of(COMPLETED_DEFERRED_VOTES,
                                new DataValueString(serializeCompleted(completed))));
                        return new ReleaseMutation(ReleaseResult.ALREADY_RELEASED, 0, 1);
                    }
                    // Durable acceptance already transferred ownership to this inbox.
                    // Acknowledge retirement without falsely marking effects completed.
                    if (!activeClaims.contains(new OccurrenceKey(playerId, voteId))) {
                        List<NeoForgeDeferredVote> pending = parsePending(value(lockedRow, DEFERRED_VOTES), playerId);
                        for (int i = 0; i < pending.size(); i++) {
                            NeoForgeDeferredVote vote = pending.get(i);
                            if (!vote.voteId().equals(voteId)) continue;
                            if (vote.releaseRequested()) return new ReleaseMutation(ReleaseResult.ALREADY_RELEASED, 0, 0);
                            pending.set(i, vote.releaseRequestedCopy());
                            scope.writeValues(Map.of(DEFERRED_VOTES, new DataValueString(serializePending(pending))));
                            return new ReleaseMutation(ReleaseResult.RELEASED, 0, 0);
                        }
                    }
                    return new ReleaseMutation(ReleaseResult.NOT_COMPLETED, 0, 0);
                });
        completedCount = Math.max(0, completedCount + mutation.completedDelta());
        releasedCount = Math.max(0, releasedCount + mutation.releasedDelta());
        return mutation.result();
    }

    private void releaseReservation(Claim claim) {
        if (!claim.receiptReserved) return;
        claim.receiptReserved = false;
        if (claim.vote.releaseRequested()) {
            releasedReservationsTotal--;
            releasedReservationsByUser.compute(claim.key.playerId(), (playerId, reserved) ->
                    reserved == 1 ? null : reserved - 1);
        } else {
            receiptReservationsTotal--;
            receiptReservationsByUser.compute(claim.key.playerId(), (playerId, reserved) ->
                    reserved == 1 ? null : reserved - 1);
        }
    }

    private void reconcileCompleted(UUID playerId, UUID voteId) {
        int removed = backend.user(playerId).transaction(backend.storageType(), Map.of(), scope -> {
            Map<String, DataValue> row = row(scope.readRow());
            List<CompletionReceipt> completed = parseCompleted(value(row, COMPLETED_DEFERRED_VOTES));
            if (!containsReceipt(completed, voteId)) return 0;
            List<NeoForgeDeferredVote> pending;
            try {
                pending = parsePending(value(row, DEFERRED_VOTES), playerId);
            } catch (MalformedDeferredVoteData malformedPending) {
                return 0;
            }
            int removedPending = removePending(pending, voteId);
            if (removedPending > 0) {
                scope.writeValues(Map.of(DEFERRED_VOTES, new DataValueString(serializePending(pending))));
            }
            return removedPending;
        });
        if (removed > 0) {
            if (retainedCount >= 0) retainedCount = Math.max(0, retainedCount - removed);
            else retainedCount = -1;
        }
    }

    private static int removePending(List<NeoForgeDeferredVote> pending, UUID voteId) {
        int before = pending.size();
        pending.removeIf(vote -> vote.voteId().equals(voteId));
        return before - pending.size();
    }

    private void applyCounts(Mutation<?> mutation) {
        retainedCount = Math.max(0, retainedCount + mutation.pendingDelta());
        completedCount = Math.max(0, completedCount + mutation.completedDelta());
        releasedCount = Math.max(0, releasedCount + mutation.releasedDelta());
    }

    private void ensureCounts() {
        if (retainedCount >= 0 && completedCount >= 0 && releasedCount >= 0) return;
        initializeDurableState();
    }

    /**
     * Loads only rows that can affect deferred replay or receipt capacity. NeoForge
     * currently supports SQLite only, so this read-only query deliberately stays in
     * the loader adapter instead of widening the shared SQL API for one consumer.
     */
    private void initializeDurableState() {
        if (replayCandidatesInitialized && retainedCount >= 0 && completedCount >= 0 && releasedCount >= 0) return;
        if (!(backend instanceof SqliteUserBackend sqlite)) {
            throw new IllegalStateException("NeoForge deferred votes require the SQLite user backend");
        }
        LinkedHashSet<UUID> discovered = new LinkedHashSet<>();
        int pending = 0;
        int completed = 0;
        int malformedIdentityRows = 0;
        String columns = "`UUID`, `" + DEFERRED_VOTES + "`, `" + COMPLETED_DEFERRED_VOTES + "`";
        String table = "`" + NeoForgeRuntime.USER_TABLE_NAME + "`";
        String pendingRows = "`" + DEFERRED_VOTES + "` IS NOT NULL AND `" + DEFERRED_VOTES + "` <> ''";
        String completedRows = "`" + COMPLETED_DEFERRED_VOTES + "` IS NOT NULL AND `"
                + COMPLETED_DEFERRED_VOTES + "` <> ''";
        String sql = "SELECT " + columns + " FROM " + table + " WHERE " + pendingRows
                + " UNION ALL SELECT " + columns + " FROM " + table + " WHERE " + completedRows
                + " AND (`" + DEFERRED_VOTES + "` IS NULL OR `" + DEFERRED_VOTES + "` = '') ORDER BY 1 ASC";
        try (Connection connection = DriverManager.getConnection(
                "jdbc:sqlite:" + sqlite.databaseFile().toAbsolutePath());
                PreparedStatement statement = connection.prepareStatement(sql);
                ResultSet result = statement.executeQuery()) {
            while (result.next()) {
                UUID playerId;
                try {
                    playerId = parseCanonicalUuid(result.getString(1));
                } catch (IllegalStateException malformedIdentity) {
                    malformedIdentityRows++;
                    if (result.getString(2) != null && !result.getString(2).isEmpty()) {
                        pending = cappedAdd(pending, perUserLimit, totalLimit);
                    }
                    if (result.getString(3) != null && !result.getString(3).isEmpty()) {
                        completed = cappedAdd(completed, completedPerUserLimit, completedTotalLimit);
                    }
                    continue;
                }
                String pendingData = result.getString(2);
                String completedData = result.getString(3);
                if (pendingData != null && !pendingData.isEmpty()) {
                    discovered.add(playerId);
                }
                try {
                    pending = cappedAdd(pending, parsePending(pendingData, playerId).size(), totalLimit);
                } catch (MalformedDeferredVoteData malformedPending) {
                    pending = cappedAdd(pending, perUserLimit, totalLimit);
                }
                try {
                    completed = cappedAdd(completed, activeReceiptCount(parseCompleted(completedData)),
                            completedTotalLimit);
                } catch (MalformedDeferredVoteData malformedReceipts) {
                    completed = cappedAdd(completed, completedPerUserLimit, completedTotalLimit);
                }
            }
        } catch (SQLException failure) {
            throw new IllegalStateException("Failed to discover deferred NeoForge vote rows", failure);
        }
        if (malformedIdentityRows > 0) {
            LOGGER.warning("Skipped " + malformedIdentityRows
                    + " deferred NeoForge vote row(s) with malformed UUID identities");
        }
        replayCandidates.addAll(discovered);
        replayCandidatesInitialized = true;
        retainedCount = pending;
        completedCount = completed;
        releasedCount = refreshReleasedReceiptCountAndPrune();
    }

    private int refreshReleasedReceiptCountAndPrune() {
        if (!(backend instanceof SqliteUserBackend sqlite)) {
            throw new IllegalStateException("NeoForge deferred votes require the SQLite user backend");
        }
        ArrayList<UUID> expiredRows = new ArrayList<>();
        int released = 0;
        String table = "`" + NeoForgeRuntime.USER_TABLE_NAME + "`";
        String sql = "SELECT `UUID`, `" + COMPLETED_DEFERRED_VOTES + "` FROM " + table
                + " WHERE `" + COMPLETED_DEFERRED_VOTES + "` IS NOT NULL AND `"
                + COMPLETED_DEFERRED_VOTES + "` <> ''";
        try (Connection connection = DriverManager.getConnection(
                "jdbc:sqlite:" + sqlite.databaseFile().toAbsolutePath());
                PreparedStatement statement = connection.prepareStatement(sql);
                ResultSet result = statement.executeQuery()) {
            while (result.next()) {
                UUID playerId;
                try {
                    playerId = parseCanonicalUuid(result.getString(1));
                    List<CompletionReceipt> receipts = parseCompleted(result.getString(2));
                    int before = receipts.size();
                    receipts.removeIf(receipt -> receipt.released() && receipt.expired());
                    int live = releasedReceiptCount(receipts);
                    released = cappedAdd(released, Math.min(live, releasedPerUserLimit), releasedTotalLimit);
                    if (before != receipts.size() && live <= releasedPerUserLimit) expiredRows.add(playerId);
                } catch (IllegalStateException malformed) {
                    released = cappedAdd(released, releasedPerUserLimit, releasedTotalLimit);
                }
            }
        } catch (SQLException failure) {
            throw new IllegalStateException("Failed to discover released NeoForge vote receipts", failure);
        }
        for (UUID playerId : expiredRows) {
            backend.user(playerId).transaction(backend.storageType(), Map.of(), scope -> {
                List<CompletionReceipt> receipts = parseCompleted(
                        value(row(scope.readRow()), COMPLETED_DEFERRED_VOTES));
                int before = receipts.size();
                receipts.removeIf(receipt -> receipt.released() && receipt.expired());
                if (before != receipts.size()) {
                    scope.writeValues(Map.of(COMPLETED_DEFERRED_VOTES,
                            new DataValueString(serializeCompleted(receipts))));
                }
                return null;
            });
        }
        releasedCount = released;
        return released;
    }

    void initializeRelevantRowIndexes() {
        if (rowIndexesInitialized) return;
        if (!(backend instanceof SqliteUserBackend sqlite)) {
            throw new IllegalStateException("NeoForge deferred votes require the SQLite user backend");
        }
        String table = "`" + NeoForgeRuntime.USER_TABLE_NAME + "`";
        String pendingSql = "CREATE INDEX IF NOT EXISTS `" + PENDING_INDEX + "` ON " + table
                + " (`UUID`) WHERE `" + DEFERRED_VOTES + "` IS NOT NULL AND `" + DEFERRED_VOTES + "` <> ''";
        String completedSql = "CREATE INDEX IF NOT EXISTS `" + COMPLETED_INDEX + "` ON " + table
                + " (`UUID`) WHERE `" + COMPLETED_DEFERRED_VOTES + "` IS NOT NULL AND `"
                + COMPLETED_DEFERRED_VOTES + "` <> ''";
        try (Connection connection = DriverManager.getConnection(
                "jdbc:sqlite:" + sqlite.databaseFile().toAbsolutePath());
                PreparedStatement pending = connection.prepareStatement(pendingSql);
                PreparedStatement completed = connection.prepareStatement(completedSql)) {
            pending.executeUpdate();
            completed.executeUpdate();
            rowIndexesInitialized = true;
        } catch (SQLException failure) {
            throw new IllegalStateException("Failed to index deferred NeoForge vote rows", failure);
        }
    }

    private static UUID parseCanonicalUuid(String stored) {
        try {
            UUID parsed = UUID.fromString(stored);
            if (!parsed.toString().equals(stored)) throw new IllegalArgumentException("Non-canonical UUID");
            return parsed;
        } catch (IllegalArgumentException | NullPointerException invalid) {
            throw new IllegalStateException("Malformed UUID in deferred NeoForge vote row", invalid);
        }
    }

    private static int cappedAdd(int current, int added, int limit) {
        return (int) Math.min(limit, (long) current + added);
    }

    private StoredState readState(SqlUserStorage user, UUID playerId) {
        List<Column> columns = user.readRow(backend.storageType());
        if (columns.isEmpty()) return new StoredState(new ArrayList<>(), new ArrayList<>());
        Map<String, DataValue> row = row(columns);
        return new StoredState(parsePending(value(row, DEFERRED_VOTES), playerId),
                parseCompleted(value(row, COMPLETED_DEFERRED_VOTES)));
    }

    private static String serializePending(List<NeoForgeDeferredVote> votes) {
        ArrayList<String> lines = new ArrayList<>(votes.size());
        for (NeoForgeDeferredVote vote : votes) {
            NeoForgeVoteAccountingDecision decision = vote.accountingDecision();
            NeoForgeProxyTotals totals = decision == null ? null : decision.proxyTotals();
            if (totals != null || vote.quarantined() || vote.releaseRequested()) {
                String line = String.join("|", totals != null ? PROXY_TOTALS_PENDING_VERSION
                        : vote.releaseRequested() ? RELEASE_REQUESTED_PENDING_VERSION : QUARANTINED_PENDING_VERSION, vote.voteId().toString(),
                        encode(vote.playerName()), encode(vote.serviceSite()), encode(vote.siteKey()),
                        Long.toString(vote.voteTime()), Boolean.toString(vote.realVote()),
                        Boolean.toString(vote.addTotals()), Boolean.toString(vote.wasOnline()),
                        Boolean.toString(vote.quarantined()), Boolean.toString(decision != null),
                        decision == null ? "" : Integer.toString(decision.total()),
                        decision == null ? "" : Integer.toString(decision.daily()),
                        decision == null ? "" : Integer.toString(decision.weekly()),
                        decision == null ? "" : Integer.toString(decision.points()),
                        decision == null ? "" : Boolean.toString(decision.pointsApplied()),
                        decision == null ? "" : Integer.toString(decision.pointLimit()));
                if (totals != null) {
                    lines.add(String.join("|", line, Boolean.toString(vote.releaseRequested()),
                            Integer.toString(totals.allTime()), Integer.toString(totals.month()),
                            Integer.toString(totals.weekly()), Integer.toString(totals.daily()),
                            Integer.toString(totals.points()), Long.toString(totals.revision())));
                } else lines.add(vote.releaseRequested() ? line + "|true" : line);
            } else if (decision == null) {
                lines.add(String.join("|", VERSION, vote.voteId().toString(), encode(vote.playerName()),
                        encode(vote.serviceSite()), encode(vote.siteKey()), Long.toString(vote.voteTime()),
                        Boolean.toString(vote.realVote()), Boolean.toString(vote.addTotals()),
                        Boolean.toString(vote.wasOnline())));
            } else {
                lines.add(String.join("|", PENDING_VERSION, vote.voteId().toString(), encode(vote.playerName()),
                        encode(vote.serviceSite()), encode(vote.siteKey()), Long.toString(vote.voteTime()),
                        Boolean.toString(vote.realVote()), Boolean.toString(vote.addTotals()),
                        Boolean.toString(vote.wasOnline()), Integer.toString(decision.total()),
                        Integer.toString(decision.daily()), Integer.toString(decision.weekly()),
                        Integer.toString(decision.points()), Boolean.toString(decision.pointsApplied()),
                        Integer.toString(decision.pointLimit())));
            }
        }
        return String.join("\n", lines);
    }

    private static List<NeoForgeDeferredVote> parsePending(String stored, UUID playerId) {
        ArrayList<NeoForgeDeferredVote> votes = new ArrayList<>();
        if (stored == null || stored.isEmpty()) return votes;
        for (String line : stored.split("\\n", -1)) {
            String[] fields = line.split("\\|", -1);
            boolean legacy = fields.length == 9 && VERSION.equals(fields[0]);
            boolean versionTwo = fields.length == 15 && PENDING_VERSION.equals(fields[0]);
            boolean versionFour = fields.length == 18 && RELEASE_REQUESTED_PENDING_VERSION.equals(fields[0]);
            boolean versionFive = (fields.length == 23 || fields.length == 24)
                    && PROXY_TOTALS_PENDING_VERSION.equals(fields[0]);
            boolean versionThree = (fields.length == 17 && QUARANTINED_PENDING_VERSION.equals(fields[0]))
                    || versionFour || versionFive;
            if (!legacy && !versionTwo && !versionThree) {
                throw new MalformedDeferredVoteData("Unsupported or malformed deferred NeoForge vote data");
            }
            try {
                if (versionFour && !parseBoolean(fields[17]))
                    throw new IllegalArgumentException("Missing pending receipt release flag");
                boolean hasDecision = versionTwo || versionThree && parseBoolean(fields[10]);
                if (versionFive && !hasDecision)
                    throw new IllegalArgumentException("Missing accounting for proxy totals");
                NeoForgeProxyTotals totals = !versionFive ? null : new NeoForgeProxyTotals(
                        Integer.parseInt(fields[18]), Integer.parseInt(fields[19]), Integer.parseInt(fields[20]),
                        Integer.parseInt(fields[21]), Integer.parseInt(fields[22]),
                        // Early v5 rows have no revision and are ordered by vote time.
                        fields.length == 24 ? Long.parseLong(fields[23]) : 0L);
                int decisionOffset = versionThree ? 11 : 9;
                NeoForgeVoteAccountingDecision decision = !hasDecision ? null
                        : new NeoForgeVoteAccountingDecision(Integer.parseInt(fields[decisionOffset]),
                                Integer.parseInt(fields[decisionOffset + 1]), Integer.parseInt(fields[decisionOffset + 2]),
                                Integer.parseInt(fields[decisionOffset + 3]), parseBoolean(fields[decisionOffset + 4]),
                                Integer.parseInt(fields[decisionOffset + 5]), totals);
                votes.add(new NeoForgeDeferredVote(UUID.fromString(fields[1]), playerId,
                        decode(fields[2]), decode(fields[3]), decode(fields[4]), Long.parseLong(fields[5]),
                        parseBoolean(fields[6]), parseBoolean(fields[7]), parseBoolean(fields[8]), decision,
                        versionThree && parseBoolean(fields[9]), (versionFour || versionFive) && parseBoolean(fields[17])));
            } catch (IllegalArgumentException failure) {
                throw new MalformedDeferredVoteData("Malformed deferred NeoForge vote data", failure);
            }
        }
        return votes;
    }

    private String serializeCompleted(List<CompletionReceipt> receipts) {
        ArrayList<CompletionReceipt> bounded = new ArrayList<>(receipts);
        bounded.removeIf(receipt -> receipt.released() && receipt.expired());
        if (releasedReceiptCount(bounded) > releasedPerUserLimit) {
            throw new IllegalStateException("Released NeoForge vote receipt capacity exceeded");
        }
        ArrayList<String> lines = new ArrayList<>(bounded.size());
        for (CompletionReceipt receipt : bounded) {
            lines.add(receipt.released()
                    ? String.join("|", RELEASED_VERSION, receipt.voteId().toString(),
                            Long.toString(receipt.releasedAt()))
                    : String.join("|", VERSION, receipt.voteId().toString()));
        }
        return String.join("\n", lines);
    }

    private static List<CompletionReceipt> parseCompleted(String stored) {
        ArrayList<CompletionReceipt> receipts = new ArrayList<>();
        if (stored == null || stored.isEmpty()) return receipts;
        for (String line : stored.split("\\n", -1)) {
            String[] fields = line.split("\\|", -1);
            boolean active = fields.length == 2 && VERSION.equals(fields[0]);
            boolean released = fields.length == 3 && RELEASED_VERSION.equals(fields[0]);
            if (!active && !released) {
                throw new MalformedDeferredVoteData("Unsupported or malformed completed NeoForge vote data");
            }
            try {
                receipts.add(new CompletionReceipt(UUID.fromString(fields[1]),
                        released ? Long.parseLong(fields[2]) : 0L));
            } catch (IllegalArgumentException failure) {
                throw new MalformedDeferredVoteData("Malformed completed NeoForge vote data", failure);
            }
        }
        return receipts;
    }

    private static boolean containsReceipt(List<CompletionReceipt> receipts, UUID voteId) {
        return receipts.stream().anyMatch(receipt -> receipt.voteId().equals(voteId) && !receipt.expired());
    }

    private static int activeReceiptCount(List<CompletionReceipt> receipts) {
        return (int) receipts.stream().filter(receipt -> !receipt.released()).count();
    }

    private static int releasedReceiptCount(List<CompletionReceipt> receipts) {
        return (int) receipts.stream().filter(receipt -> receipt.released() && !receipt.expired()).count();
    }

    private static boolean parseBoolean(String value) {
        if ("true".equals(value)) return true;
        if ("false".equals(value)) return false;
        throw new IllegalArgumentException("Invalid boolean");
    }

    private static String encode(String value) {
        return ENCODER.encodeToString(value.getBytes(StandardCharsets.UTF_8));
    }

    private static String decode(String value) {
        byte[] bytes = DECODER.decode(value);
        try {
            return StandardCharsets.UTF_8.newDecoder()
                    .onMalformedInput(CodingErrorAction.REPORT)
                    .onUnmappableCharacter(CodingErrorAction.REPORT)
                    .decode(ByteBuffer.wrap(bytes)).toString();
        } catch (CharacterCodingException failure) {
            throw new IllegalArgumentException("Invalid UTF-8 field", failure);
        }
    }

    private static Map<String, DataValue> row(List<Column> columns) {
        HashMap<String, DataValue> values = new HashMap<>();
        for (Column column : columns) values.put(column.getName().toLowerCase(Locale.ROOT), column.getValue());
        return values;
    }

    private static String value(Map<String, DataValue> row, String key) {
        DataValue value = row.get(key.toLowerCase(Locale.ROOT));
        return value == null ? "" : value.getString();
    }

    public enum OccurrenceState { UNKNOWN, PENDING, COMPLETED }
    enum QuarantineResult { QUARANTINED, ALREADY_QUARANTINED, ALREADY_COMPLETED, NOT_PENDING }
    enum FenceResult { FENCED, ALREADY_FENCED, REPLAYABLE, ALREADY_REPLAYABLE, ALREADY_COMPLETED, NOT_PENDING }
    enum Status { RETAINED, ALREADY_RETAINED, ALREADY_COMPLETED, CAPACITY_REACHED }
    public enum CompletionResult { COMPLETED, ALREADY_COMPLETED, NOT_PENDING, RECEIPT_CAPACITY_REACHED }
    enum ReleaseResult { RELEASED, ALREADY_RELEASED, NOT_COMPLETED, RELEASE_CAPACITY_REACHED }
    enum ClaimStatus { CLAIMED, ACTIVE, ALREADY_COMPLETED, NOT_PENDING, QUARANTINED, RECEIPT_CAPACITY_REACHED }
    record ClaimAttempt(ClaimStatus status, Claim claim) {
        Optional<Claim> optionalClaim() { return Optional.ofNullable(claim); }
    }
    public record CompletionOutcome(CompletionResult result, NeoForgeVoteAccount account) { }
    record DeferralResult(Status status, List<NeoForgeDeferredVote> pending) { }
    private record CompletionReceipt(UUID voteId, long releasedAt) {
        boolean released() { return releasedAt > 0L; }
        boolean expired() { return released() && releasedAt < System.currentTimeMillis() - RELEASED_RETENTION_MILLIS; }
    }
    private record StoredState(List<NeoForgeDeferredVote> pending, List<CompletionReceipt> completed) { }
    private record OccurrenceKey(UUID playerId, UUID voteId) { }
    private record Mutation<T>(T value, int pendingDelta, int completedDelta, int releasedDelta) {
        Mutation(T value, int pendingDelta, int completedDelta) { this(value, pendingDelta, completedDelta, 0); }
    }
    private record ReleaseMutation(ReleaseResult result, int completedDelta, int releasedDelta) { }

    public final class Claim implements AutoCloseable {
        private final NeoForgeDeferredVoteStore owner = NeoForgeDeferredVoteStore.this;
        private final OccurrenceKey key;
        private final NeoForgeDeferredVote vote;
        private boolean receiptReserved = true;
        private boolean closed;

        private Claim(OccurrenceKey key, NeoForgeDeferredVote vote) {
            this.key = key;
            this.vote = vote;
        }

        public NeoForgeDeferredVote vote() { return vote; }
        FenceResult fenceExternalEffects() { return owner.setExternalEffectFence(this, true); }
        FenceResult makeReplayable() { return owner.setExternalEffectFence(this, false); }
        public CompletionResult complete() {
            return owner.complete(this, null, null, vote.wasOnline(), vote.playerName()).result();
        }
        public CompletionOutcome completeWithAccounting(NeoForgeVoteAccountingStore accounting,
                NeoForgeVoteSite site, boolean currentlyOnline) {
            return completeWithAccounting(accounting, site, currentlyOnline, vote.playerName());
        }
        public CompletionOutcome completeWithAccounting(NeoForgeVoteAccountingStore accounting,
                NeoForgeVoteSite site, boolean currentlyOnline, String currentPlayerName) {
            return owner.complete(this, Objects.requireNonNull(accounting, "accounting"),
                    Objects.requireNonNull(site, "site"), currentlyOnline,
                    Objects.requireNonNull(currentPlayerName, "currentPlayerName"));
        }

        @Override public void close() {
            synchronized (owner) {
                if (closed) return;
                closed = true;
                owner.releaseReservation(this);
                owner.activeClaims.remove(key);
            }
        }
    }

    static final class MalformedDeferredVoteData extends IllegalStateException {
        private static final long serialVersionUID = 1L;
        private MalformedDeferredVoteData(String message) { super(message); }
        private MalformedDeferredVoteData(String message, Throwable cause) { super(message, cause); }
    }
}
