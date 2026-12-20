package com.bencodez.votingplugin.proxy.cache;

import java.io.IOException;
import java.sql.SQLException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.LocalDateTime;
import java.time.ZoneId;
import java.util.ArrayList;
import java.util.Collection;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Objects;
import java.util.Queue;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentLinkedQueue;

import com.bencodez.simpleapi.sql.mysql.MySQL;
import com.bencodez.simpleapi.sql.mysql.config.MysqlConfig;
import com.bencodez.votingplugin.proxy.OfflineBungeeVote;
import com.bencodez.votingplugin.proxy.VoteTotalsSnapshot;
import com.bencodez.votingplugin.proxy.VoteOccurrenceMetadata;
import com.bencodez.votingplugin.proxy.VotingPluginProxy;
import com.bencodez.votingplugin.timequeue.VoteTimeQueue;
import com.bencodez.votingplugin.util.DurableFiles;

import lombok.Getter;

/**
 * Handles caching of votes for proxy servers.
 */
public abstract class VoteCacheHandler {
	private static int delayValidation(OfflineBungeeVote vote) {
		if (!vote.isQueueClassificationKnown()) return -1;
		return vote.isDelayValidationKnown() && vote.isDelayValidated() ? 1 : 0;
	}
	private static final int MAX_PENDING_PERSISTENCE_VOTES = 1024;

	/**
	 * Queue of timed votes for time change processing.
	 */
	@Getter
	private Queue<VoteTimeQueue> timeChangeQueue = new ConcurrentLinkedQueue<>();

	// uuid based
	private ConcurrentHashMap<String, ArrayList<OfflineBungeeVote>> cachedOnlineVotes = new ConcurrentHashMap<>();

	// server based
	private ConcurrentHashMap<String, ArrayList<OfflineBungeeVote>> cachedVotes = new ConcurrentHashMap<>();

	// Entries whose durable insert failed remain isolated from delivery until a
	// retry succeeds. This prevents both silent loss and dispatch from memory
	// before the cache/outbox record is durable.
	private final ConcurrentHashMap<String, ArrayList<OfflineBungeeVote>> pendingOnlineVotePersistence =
			new ConcurrentHashMap<>();
	private final ConcurrentHashMap<String, ArrayList<OfflineBungeeVote>> pendingServerVotePersistence =
			new ConcurrentHashMap<>();
	private int pendingPersistenceVoteCount;

    /** Read-only bounded count of votes parked for persistence retry, not all queued deliveries. */
    public synchronized int diagnosticPendingPersistenceVoteCount() {
        return pendingPersistenceVoteCount;
    }

	private boolean jsonStorageQuarantined;
	// Only a complete handler recovery may clear uncertain SQL/journal ownership.
	private boolean unresolvedSqlBatchIdentity;

	/** Read-only health state; quarantined JSON mutations still require successful recovery. */
	public synchronized boolean isJsonStorageQuarantined() {
		return jsonStorageQuarantined;
	}

	/** Returns the immutable plugin-message party snapshot using handler-before-store locking. */
	public synchronized PendingPluginMessageVotePartyRewards getPluginMessageVotePartyRewards() {
		IVoteCache storage = requireVotePartyJsonStorage();
		synchronized (storage) {
			PendingPluginMessageVotePartyRewards rewards = storage.getPluginMessageVotePartyRewards();
			if (rewards == null) throw new IllegalStateException("Missing plugin-message vote-party snapshot");
			return rewards;
		}
	}

	public synchronized void setPluginMessageVotePartyRewards(PendingPluginMessageVotePartyRewards rewards) {
		if (rewards == null) throw new IllegalArgumentException("Missing plugin-message vote-party backlog");
		IVoteCache storage = requireVotePartyJsonStorage();
		synchronized (storage) { storage.setPluginMessageVotePartyRewards(rewards); }
	}

	/**
	 * Holds the handler and JSON-store monitors through party staging, durable save,
	 * and any rollback. The callback must remain limited to this cache transaction.
	 */
	public synchronized void runVotePartyCacheTransaction(Runnable operation) {
		Objects.requireNonNull(operation, "Vote-party transaction is required");
		IVoteCache storage = requireVotePartyJsonStorage();
		synchronized (storage) { operation.run(); }
	}

	private IVoteCache requireVotePartyJsonStorage() {
		if (jsonStorage == null || jsonStorageQuarantined)
			throw new IllegalStateException("Vote-party JSON storage is unavailable or quarantined");
		return jsonStorage;
	}

	/**
	 * Checks if a server has cached votes.
	 * @param server the server name
	 * @return true if the server has cached votes
	 */
	public boolean hasVotes(String server) {
		return cachedVotes.containsKey(server);
	}

	/**
	 * Gets cached votes for a server.
	 * @param server the server name
	 * @return list of cached votes
	 */
	public ArrayList<OfflineBungeeVote> getVotes(String server) {
		return cachedVotes.getOrDefault(server, new ArrayList<>());
	}

	/**
	 * Get total cached votes for a UUID across: - UUID-based online vote cache -
	 * Server-based vote cache
	 *
	 * @param uuid player UUID (string form)
	 * @return total cached votes across all proxy caches
	 */
	public int getProxyCachedTotal(String uuid) {
		if (uuid == null || uuid.isEmpty()) {
			return 0;
		}
		int total = 0;

		// 1) UUID-based cache (fast lookup)
		ArrayList<OfflineBungeeVote> onlineVotes = cachedOnlineVotes.get(uuid);
		if (onlineVotes != null) {
			total += onlineVotes.size();
		}

		// 2) Server-based caches (scan)
		for (ArrayList<OfflineBungeeVote> serverVotes : cachedVotes.values()) {
			for (OfflineBungeeVote vote : serverVotes) {
				if (vote != null && vote.getUuid() != null && vote.getUuid().equalsIgnoreCase(uuid)) {
					total++;
				}
			}
		}

		return total;
	}

	/**
	 * Adds a vote to the server cache.
	 * @param server the server name
	 * @param vote the vote to add
	 */
	public synchronized void addServerVote(String server, OfflineBungeeVote vote) {
		addServerVoteDurably(server, vote);
	}

	/**
	 * Adds a server vote only when it has been durably stored. MySQL failures use
	 * the JSON cache as an emergency journal when it is available.
	 *
	 * @param server the server name
	 * @param vote the vote to add
	 * @return true when the vote is durable (including an already cached vote)
	 */
	public synchronized boolean addServerVoteDurably(String server, OfflineBungeeVote vote) {
		if (server == null || vote == null) {
			return false;
		}
		if (containsServerVote(server, vote)) {
			debug1("Not caching duplicate vote " + vote.getVoteId() + " for server " + server);
			return true;
		}

		boolean stored;
		if (useMySQL) {
			int rowId = voteCacheTable.tryInsertVoteAndGetId(vote.getVoteId(), vote.getUuid(), vote.getPlayerName(), vote.getService(),
					vote.getTime(), vote.isRealVote(), vote.isWasOnline(), vote.isWasOnlineKnown(), delayValidation(vote), vote.getText(), vote.isBroadcastForwarded(),
					vote.isProxyBroadcastHandled(), vote.encodeBroadcastTargets(),
					vote.encodeBroadcastForwardedServers(), vote.isRewardDelivered(), vote.encodeHttpDeliveryIds(),
					vote.encodeHttpBroadcastDeliveryIds(), server);
			stored = rowId > 0;
			if (stored) {
				vote.setServerVoteCacheRowId(rowId);
			} else {
				stored = persistServerVoteToJson(server, vote);
			}
		} else {
			stored = persistServerVoteToJson(server, vote);
		}
		if (stored) {
			cachedVotes.putIfAbsent(server, new ArrayList<>());
			cachedVotes.get(server).add(vote);
		}
		return stored;
	}

	/** Journals replay positions before any transport can consume this cache snapshot. */
	public synchronized boolean prepareCachedVoteBatch(String owner, boolean online,
			Collection<OfflineBungeeVote> eligible, int size) {
		if (owner == null || eligible == null || size < 0)
			return false;
		Map<OfflineBungeeVote, OfflineBungeeVote> staged = new LinkedHashMap<>();
		Collection<OfflineBungeeVote> owned = online ? getOnlineVotes(owner) : getVotes(owner);
		int unassigned = 0;
		boolean hasAssigned = false;
		for (OfflineBungeeVote vote : eligible) {
			if (vote == null || !owned.contains(vote) || !vote.isCachedVoteBatchValid()) return false;
			if (vote.hasCachedVoteBatch()) hasAssigned = true;
			else unassigned++;
		}
		// A surviving batch keeps its original positions; newly cached votes form a complete new batch.
		int assignedSize = hasAssigned ? unassigned : size;
		int next = 0;
		for (OfflineBungeeVote vote : eligible) {
			if (vote.hasCachedVoteBatch() && vote.isCachedBatchDurable() && vote.getVoteId() != null) continue;
			OfflineBungeeVote copy = copyForBatch(vote);
			if (!copy.hasCachedVoteBatch()) copy.setCachedVoteBatch(++next, assignedSize);
			if (!copy.isCachedVoteBatchValid() || !copy.hasCachedVoteBatch()) return false;
			int row = online ? vote.getOnlineVoteCacheRowId() : vote.getServerVoteCacheRowId();
			if (row > 0) copy.setCachedBatchSourceRowId(row);
			staged.put(vote, copy);
		}
		if (staged.isEmpty()) return true;
		if (jsonStorage == null || jsonStorageQuarantined || unresolvedSqlBatchIdentity) return false;
		synchronized (jsonStorage) {
			if (!ensureEmergencyJournalMarker()) return false;
			try {
				for (Entry<OfflineBungeeVote, OfflineBungeeVote> entry : staged.entrySet()) {
					OfflineBungeeVote copy = entry.getValue();
					Collection<String> keys = online ? jsonStorage.getOnlineVotes(owner) : jsonStorage.getServerVotes(owner);
					String key = online ? entry.getKey().getOnlineVoteCacheJsonKey()
							: entry.getKey().getServerVoteCacheJsonKey();
					if (key != null) {
						DataNode stored = online ? jsonStorage.getOnlineVotes(owner, key) : jsonStorage.getServerVotes(owner, key);
						if (stored == null || !stored.isObject() || !matchesStoredVote(stored, entry.getKey())
								&& !(entry.getKey().getVoteId() == null && sameStoredLegacyPayload(stored, entry.getKey())))
							throw new IllegalStateException("Cached replay no longer owns its JSON entry");
					} else if (keys != null) {
						for (String candidateKey : keys) {
							DataNode data = online ? jsonStorage.getOnlineVotes(owner, candidateKey)
									: jsonStorage.getServerVotes(owner, candidateKey);
							OfflineBungeeVote stored = decodeJsonVote(data);
							if (stored != null && matchesSqlBatchTwin(stored, entry.getKey(), copy.getCachedBatchSourceRowId())) {
								key = candidateKey;
								break;
							}
						}
					}
					if (copy.getVoteId() == null) {
						OfflineBungeeVote prior = key == null ? null : decodeJsonVote(online
								? jsonStorage.getOnlineVotes(owner, key) : jsonStorage.getServerVotes(owner, key));
						copy.assignCachedVoteId(prior != null && prior.getVoteId() != null ? prior.getVoteId() : UUID.randomUUID());
					}
					int index = key == null ? nextCacheIndex(keys) : Integer.parseInt(key);
					if (online) {
						copy.setOnlineVoteCacheJsonKey(String.valueOf(index));
						jsonStorage.addVoteOnline(owner, index, copy);
					} else {
						copy.setServerVoteCacheJsonKey(String.valueOf(index));
						jsonStorage.addVote(owner, index, copy);
					}
				}
				if (!VoteCacheDurability.saveAndVerifyCachedBatch(jsonStorage, owner, online, staged.values())) return false;
			} catch (VoteCacheDurability.ReloadFailedException failure) {
				jsonStorageQuarantined = true;
				debug1(failure);
				return false;
			} catch (RuntimeException failure) {
				debug1(failure);
				try { jsonStorage.reload(); }
				catch (RuntimeException reloadFailure) { jsonStorageQuarantined = true; debug1(reloadFailure); }
				return false;
			}
			for (Entry<OfflineBungeeVote, OfflineBungeeVote> entry : staged.entrySet()) {
				OfflineBungeeVote copy = entry.getValue();
				copy.setCachedBatchDurable(true);
				entry.getKey().assignCachedVoteId(copy.getVoteId());
				entry.getKey().copyCachedVoteBatch(copy);
				if (online) entry.getKey().setOnlineVoteCacheJsonKey(copy.getOnlineVoteCacheJsonKey());
				else entry.getKey().setServerVoteCacheJsonKey(copy.getServerVoteCacheJsonKey());
			}
		}
		return true;
	}

	private OfflineBungeeVote copyForBatch(OfflineBungeeVote vote) {
		OfflineBungeeVote copy = new OfflineBungeeVote(vote.getVoteId(), vote.getPlayerName(), vote.getUuid(),
				vote.getService(), vote.getTime(), vote.isRealVote(), vote.getText(), vote.isBroadcastForwarded(),
				vote.isProxyBroadcastHandled(), vote.getBroadcastTargets(), vote.getBroadcastForwardedServers(),
				vote.isRewardDelivered(), vote.getHttpDeliveryIds(), vote.getHttpBroadcastDeliveryIds());
		if (vote.isWasOnlineKnown()) copy.setWasOnline(vote.isWasOnline());
		if (vote.isDelayValidationKnown()) copy.setDelayValidated(vote.isDelayValidated());
		else if (!vote.isQueueClassificationKnown()) copy.clearDelayValidation();
		copy.copyCachedVoteBatch(vote);
		return copy;
	}

	/** Retains a failed server-cache insert for a later durability retry. */
	public synchronized boolean retainServerVoteForPersistenceRetry(String server, OfflineBungeeVote vote) {
		if (server == null || vote == null) return false;
		ArrayList<OfflineBungeeVote> pending = pendingServerVotePersistence.get(server);
		if (containsVoteId(pending, vote.getVoteId())) return true;
		if (pendingPersistenceVoteCount >= MAX_PENDING_PERSISTENCE_VOTES) return false;
		pendingServerVotePersistence.putIfAbsent(server, new ArrayList<>());
		pending = pendingServerVotePersistence.get(server);
		pending.add(vote);
		pendingPersistenceVoteCount++;
		return true;
	}

	/**
	 * Persists updated delivery state for an existing server-cached vote.
	 *
	 * @param server backend server owning the cached reward
	 * @param vote cached vote with updated delivery state
	 */
	public synchronized boolean updateServerVote(String server, OfflineBungeeVote vote) {
		if (useMySQL) {
			if (vote.getServerVoteCacheRowId() <= 0 && vote.getCachedBatchSourceRowId() > 0)
				return updateServerVoteJson(server, vote);
			if (voteCacheTable.updateProxyBroadcastState(vote, server)) {
				// SQL rows can have an emergency JSON twin after a mixed-version or
				// recovery path. Keep that exact twin current before publishing again.
				return !hasJsonServerVote(vote, server) || updateServerVoteJson(server, vote);
			}
			// Do not advance only an emergency JSON twin once this vote has a known
			// SQL row. A later SQL retry could otherwise replay stale delivery state.
			if (vote.getServerVoteCacheRowId() > 0) return false;
			return updateServerVoteJson(server, vote);
		}
		return updateServerVoteJson(server, vote);
	}

	/**
	 * Removes a vote for a specific player from a server cache.
	 * @param server the server name
	 * @param uuid the player UUID
	 */
	public void removeVote(String server, String uuid) {
		if (cachedVotes.containsKey(server)) {
			ArrayList<OfflineBungeeVote> votes = cachedVotes.get(server);
			votes.removeIf(vote -> vote.getUuid().equals(uuid));
		}
		if (useMySQL) {
			voteCacheTable.removeVotesByServerAndUUID(server, uuid);
		}
		if (jsonStorage != null && !jsonStorageQuarantined) {
			jsonStorage.removeServerVote(server, uuid);
			jsonStorage.save();
		}
	}

	/**
	 * Removes all cached votes for a server.
	 * @param server the server name
	 */
	public void removeVotes(String server) {
		cachedVotes.remove(server);
		if (useMySQL) {
			voteCacheTable.removeVotesByServer(server);
		}
		if (jsonStorage != null && !jsonStorageQuarantined) {
			jsonStorage.removeServerVotes(server);
			jsonStorage.save();
		}
	}

	/**
	 * Checks if a player has cached online votes.
	 * @param uuid the player UUID
	 * @return true if the player has cached online votes
	 */
	public boolean hasOnlineVotes(String uuid) {
		return cachedOnlineVotes.containsKey(uuid);
	}

	/**
	 * Gets cached online votes for a player.
	 * @param uuid the player UUID
	 * @return list of cached online votes
	 */
	public ArrayList<OfflineBungeeVote> getOnlineVotes(String uuid) {
		return cachedOnlineVotes.getOrDefault(uuid, new ArrayList<>());
	}

	/**
	 * Gets a snapshot of player UUID keys that have voter-keyed cached votes.
	 *
	 * @return cached player UUIDs
	 */
	public Set<String> getOnlineVoteUUIDs() {
		return new LinkedHashSet<>(cachedOnlineVotes.keySet());
	}

	/**
	 * Adds a vote to the online vote cache for a player.
	 * @param uuid the player UUID
	 * @param vote the vote to add
	 */
	public synchronized void addOnlineVote(String uuid, OfflineBungeeVote vote) {
		addOnlineVoteDurably(uuid, vote);
	}

	/**
	 * Adds an online vote only when it has been durably stored. MySQL failures use
	 * the JSON cache as an emergency journal when it is available.
	 *
	 * @param uuid voter UUID
	 * @param vote the vote to add
	 * @return true when the vote is durable (including an already cached vote)
	 */
	public synchronized boolean addOnlineVoteDurably(String uuid, OfflineBungeeVote vote) {
		if (uuid == null || vote == null) {
			return false;
		}
		if (containsOnlineVote(uuid, vote)) {
			debug1("Not caching duplicate online vote " + vote.getVoteId() + " for " + uuid);
			return true;
		}

		boolean stored;
		if (useMySQL) {
			int rowId = onlineVoteCacheTable.tryInsertVoteAndGetId(vote.getVoteId(), vote.getUuid(), vote.getPlayerName(), vote.getService(),
					vote.getTime(), vote.isRealVote(), vote.isWasOnline(), vote.isWasOnlineKnown(), delayValidation(vote), vote.getText(), vote.isBroadcastForwarded(),
					vote.isProxyBroadcastHandled(), vote.encodeBroadcastTargets(),
					vote.encodeBroadcastForwardedServers(), vote.isRewardDelivered(), vote.encodeHttpDeliveryIds(),
					vote.encodeHttpBroadcastDeliveryIds());
			stored = rowId > 0;
			if (stored) {
				vote.setOnlineVoteCacheRowId(rowId);
			} else {
				stored = persistOnlineVoteToJson(uuid, vote);
			}
		} else {
			stored = persistOnlineVoteToJson(uuid, vote);
		}
		if (stored) {
			cachedOnlineVotes.putIfAbsent(uuid, new ArrayList<>());
			cachedOnlineVotes.get(uuid).add(vote);
		}
		return stored;
	}

	/** Retains a failed online-cache insert for a later durability retry. */
	public synchronized boolean retainOnlineVoteForPersistenceRetry(String uuid, OfflineBungeeVote vote) {
		if (uuid == null || vote == null) return false;
		ArrayList<OfflineBungeeVote> pending = pendingOnlineVotePersistence.get(uuid);
		if (containsVoteId(pending, vote.getVoteId())) return true;
		if (pendingPersistenceVoteCount >= MAX_PENDING_PERSISTENCE_VOTES) return false;
		pendingOnlineVotePersistence.putIfAbsent(uuid, new ArrayList<>());
		pending = pendingOnlineVotePersistence.get(uuid);
		pending.add(vote);
		pendingPersistenceVoteCount++;
		return true;
	}

	/**
	 * Retries failed cache inserts. Entries become visible to normal delivery only
	 * after their ordinary durable insert succeeds.
	 */
	public synchronized boolean retryPendingVotePersistence() {
		for (Map.Entry<String, ArrayList<OfflineBungeeVote>> entry
				: new ArrayList<>(pendingServerVotePersistence.entrySet())) {
			for (OfflineBungeeVote vote : new ArrayList<>(entry.getValue())) {
				if (addServerVoteDurably(entry.getKey(), vote) && entry.getValue().remove(vote)) {
					pendingPersistenceVoteCount--;
				}
			}
			if (entry.getValue().isEmpty()) pendingServerVotePersistence.remove(entry.getKey());
		}
		for (Map.Entry<String, ArrayList<OfflineBungeeVote>> entry
				: new ArrayList<>(pendingOnlineVotePersistence.entrySet())) {
			for (OfflineBungeeVote vote : new ArrayList<>(entry.getValue())) {
				if (addOnlineVoteDurably(entry.getKey(), vote) && entry.getValue().remove(vote)) {
					pendingPersistenceVoteCount--;
				}
			}
			if (entry.getValue().isEmpty()) pendingOnlineVotePersistence.remove(entry.getKey());
		}
		return pendingServerVotePersistence.isEmpty() && pendingOnlineVotePersistence.isEmpty();
	}

	private boolean containsVoteId(Collection<OfflineBungeeVote> votes, UUID voteId) {
		if (votes == null || voteId == null) return false;
		for (OfflineBungeeVote candidate : votes) {
			if (candidate != null && voteId.equals(candidate.getVoteId())) return true;
		}
		return false;
	}

	/**
	 * Persists updated delivery state for an existing voter-keyed cached vote.
	 *
	 * @param uuid voter cache key
	 * @param vote cached vote with updated delivery state
	 */
	public synchronized boolean updateOnlineVote(String uuid, OfflineBungeeVote vote) {
		if (useMySQL) {
			if (vote.getOnlineVoteCacheRowId() <= 0 && vote.getCachedBatchSourceRowId() > 0)
				return updateOnlineVoteJson(uuid, vote);
			if (onlineVoteCacheTable.updateProxyBroadcastState(vote)) {
				return !hasJsonOnlineVote(vote, uuid) || updateOnlineVoteJson(uuid, vote);
			}
			// Do not advance only an emergency JSON twin once this vote has a known
			// SQL row. A later SQL retry could otherwise replay stale delivery state.
			if (vote.getOnlineVoteCacheRowId() > 0) return false;
			return updateOnlineVoteJson(uuid, vote);
		}
		return updateOnlineVoteJson(uuid, vote);
	}

	/**
	 * Clears voter-keyed reward eligibility while retaining entries that still have
	 * standalone proxy broadcast targets to deliver.
	 *
	 * @param uuid player UUID whose global reward was delivered by another proxy
	 */
	public synchronized void clearOnlineVoteRewards(String uuid) {
		ArrayList<OfflineBungeeVote> votes = cachedOnlineVotes.get(uuid);
		if (votes == null || votes.isEmpty()) {
			return;
		}

		for (OfflineBungeeVote vote : new ArrayList<>(votes)) {
			if (vote.isProxyBroadcastHandled() && !vote.isProxyBroadcastComplete()) {
				if (!vote.isRewardDelivered()) {
					vote.setRewardDelivered(true);
					vote.setDeliveryStateDirty(true);
				}
				if (vote.isDeliveryStateDirty() && updateOnlineVote(uuid, vote)) vote.setDeliveryStateDirty(false);
				continue;
			}
			// Another proxy has already delivered this reward. Persist that monotonic
			// ineligible state before attempting deletion, so a transient delete
			// failure cannot leave the retained row eligible for local delivery.
			if (!vote.isRewardDelivered()) {
				vote.setRewardDelivered(true);
				vote.setDeliveryStateDirty(true);
			}
			if (vote.isDeliveryStateDirty()) {
				if (!updateOnlineVote(uuid, vote)) continue;
				vote.setDeliveryStateDirty(false);
			}
			tryRemoveOnlineVote(uuid, vote);
		}
	}

	/**
	 * Removes one voter-keyed cached vote by its stable vote identity.
	 *
	 * @param uuid voter cache key
	 * @param removedVote vote to remove
	 */
	public synchronized void removeOnlineVote(String uuid, OfflineBungeeVote removedVote) {
		tryRemoveOnlineVote(uuid, removedVote);
	}

	/** Removes one voter-keyed cached vote after every configured store confirms deletion. */
	public synchronized boolean tryRemoveOnlineVote(String uuid, OfflineBungeeVote removedVote) {
		ArrayList<OfflineBungeeVote> votes = cachedOnlineVotes.get(uuid);
		if (votes == null || votes.isEmpty()) {
			return true;
		}
		boolean mysqlRemoved = !useMySQL
				|| removedVote.getOnlineVoteCacheRowId() <= 0 && removedVote.getCachedBatchSourceRowId() > 0
				|| onlineVoteCacheTable.tryRemoveVote(removedVote);
        if (!mysqlRemoved) return false;
        // SQL deletion is committed even if paired JSON cleanup later fails.
        // Preserve the recovery bytes, but do not offer that removed owner again.
        if (useMySQL && removedVote.getOnlineVoteCacheRowId() > 0) {
            retireOnlineReplayOwner(uuid, removedVote);
        }
		boolean jsonRemoved = jsonStorage == null;
		if (jsonStorage != null && !jsonStorageQuarantined
				&& (!useMySQL || removedVote.getOnlineVoteCacheRowId() <= 0
						|| removedVote.getOnlineVoteCacheJsonKey() != null)) {
			jsonRemoved = removeJsonOnlineVoteDurably(uuid, removedVote);
		} else if (jsonStorage != null && !jsonStorageQuarantined) {
			// An unpaired SQL row has no exact JSON identity. Equal legacy fields do
			// not prove that a JSON row is its emergency twin.
			jsonRemoved = true;
		}
		boolean removedDurably = mysqlRemoved && jsonRemoved;
		if (!removedDurably) return false;
        retireOnlineReplayOwner(uuid, removedVote);
		return true;
	}

    private void retireOnlineReplayOwner(String uuid, OfflineBungeeVote removedVote) {
        ArrayList<OfflineBungeeVote> votes = cachedOnlineVotes.get(uuid);
        if (votes == null) return;
        votes.removeIf(vote -> sameVoteIdentity(vote, removedVote));
        if (votes.isEmpty()) cachedOnlineVotes.remove(uuid);
    }

	protected boolean removeJsonOnlineVoteDurably(String uuid, OfflineBungeeVote removedVote) {
		if (jsonStorage == null || jsonStorageQuarantined) return false;
		synchronized (jsonStorage) { return removeJsonOnlineVoteDurablyLocked(uuid, removedVote); }
	}

	private boolean removeJsonOnlineVoteDurablyLocked(String uuid, OfflineBungeeVote removedVote) {
		jsonStorage.removeOnlineVote(removedVote);
		try {
			return VoteCacheDurability.saveAndVerifyRemoval(jsonStorage,
					() -> !containsStoredOnlineVote(uuid, removedVote));
		} catch (VoteCacheDurability.ReloadFailedException failure) {
			jsonStorageQuarantined = true;
			debug1(failure);
			return false;
		}
	}

	/** Returns whether this vote has an exact voter-cache JSON emergency twin. */
	private boolean hasJsonOnlineVote(OfflineBungeeVote vote, String uuid) {
		if (jsonStorage == null) return false;
		if (jsonStorageQuarantined) return true;
		try {
			Collection<String> keys = jsonStorage.getOnlineVotes(uuid);
			if (keys == null) return false;
			for (String key : keys) {
				DataNode data = jsonStorage.getOnlineVotes(uuid, key);
				if (data != null && data.isObject() && matchesStoredOnlineVote(key, data, vote)) return true;
			}
			return false;
		} catch (RuntimeException failure) {
			debug1(failure);
			// A JSON journal we cannot inspect may be the only stale twin after a
			// restart. Do not claim a delivery-state update is durable.
			return true;
		}
	}

	private boolean containsStoredOnlineVote(String uuid, OfflineBungeeVote expected) {
		Collection<String> keys = jsonStorage.getOnlineVotes(uuid);
		if (keys == null) return false;
		for (String key : keys) {
			DataNode data = jsonStorage.getOnlineVotes(uuid, key);
			if (data != null && matchesStoredOnlineVote(key, data, expected)) return true;
		}
		return false;
	}

	/**
	 * Removes all cached online votes for a player.
	 * @param uuid the player UUID
	 */
	public void removeOnlineVotes(String uuid) {
		cachedOnlineVotes.remove(uuid);
		if (useMySQL) {
			onlineVoteCacheTable.removeVotesByUuid(uuid);
		}
		if (jsonStorage != null && !jsonStorageQuarantined) {
			jsonStorage.removeOnlineVotes(uuid);
			jsonStorage.save();
		}
	}

	/**
	 * Checks and removes expired votes from cache.
	 * @param voteCacheTime cache time in days
	 */
	public void checkVoteCacheTime(int voteCacheTime) {
		long cTime = LocalDateTime.now().atZone(ZoneId.systemDefault()).toInstant().toEpochMilli();

		// Collect expired online votes
		ArrayList<OfflineBungeeVote> expiredOnlineVotes = new ArrayList<>();
		for (Entry<String, ArrayList<OfflineBungeeVote>> entry : cachedOnlineVotes.entrySet()) {
			ArrayList<OfflineBungeeVote> votes = entry.getValue();
			for (OfflineBungeeVote vote : votes) {
				if (vote.getTime() + (voteCacheTime * 24 * 60 * 60 * 1000L) < cTime) {
					debug1("Removing vote from cache: " + vote.toString());
					expiredOnlineVotes.add(vote);
				}
			}
		}
		removeOnlineVotes(expiredOnlineVotes);

		// Keep JSON entry keys scoped to their owning server. Numeric keys are reused
		// independently below every VoteCache.<server> node, so a combined removal
		// list can otherwise delete an unrelated row with the same key.
		Map<String, ArrayList<OfflineBungeeVote>> expiredServerVotes = new LinkedHashMap<>();
		for (Entry<String, ArrayList<OfflineBungeeVote>> entry : cachedVotes.entrySet()) {
			for (OfflineBungeeVote vote : entry.getValue()) {
				if (vote.getTime() + (voteCacheTime * 24 * 60 * 60 * 1000L) < cTime) {
					debug1("Removing vote from cache: " + vote.toString());
					expiredServerVotes.computeIfAbsent(entry.getKey(), ignored -> new ArrayList<>()).add(vote);
				}
			}
		}

		for (Entry<String, ArrayList<OfflineBungeeVote>> entry : expiredServerVotes.entrySet()) {
			removeServerVotes(entry.getKey(), entry.getValue());
		}
	}

	private boolean containsServerVote(String server, OfflineBungeeVote candidate) {
		for (OfflineBungeeVote vote : getVotes(server)) {
			if (sameVoteIdentity(vote, candidate)) {
				return true;
			}
		}
		return false;
	}

	private boolean containsOnlineVote(String uuid, OfflineBungeeVote candidate) {
		for (OfflineBungeeVote vote : getOnlineVotes(uuid)) {
			if (sameVoteIdentity(vote, candidate)) {
				return true;
			}
		}
		return false;
	}

	private OfflineBungeeVote findServerVoteSqlTwin(String server, OfflineBungeeVote emergency) {
		for (OfflineBungeeVote candidate : getVotes(server)) {
			if (candidate.getServerVoteCacheRowId() > 0 && candidate.getServerVoteCacheJsonKey() == null
					&& matchesSqlBatchTwin(emergency, candidate, candidate.getServerVoteCacheRowId())) return candidate;
		}
		return null;
	}

	private OfflineBungeeVote findOnlineVoteSqlTwin(String uuid, OfflineBungeeVote emergency) {
		for (OfflineBungeeVote candidate : getOnlineVotes(uuid)) {
			if (candidate.getOnlineVoteCacheRowId() > 0 && candidate.getOnlineVoteCacheJsonKey() == null
					&& matchesSqlBatchTwin(emergency, candidate, candidate.getOnlineVoteCacheRowId())) return candidate;
		}
		return null;
	}

	private boolean matchesSqlBatchTwin(OfflineBungeeVote emergency, OfflineBungeeVote sql, int rowId) {
		if (emergency.getVoteId() != null && sql.getVoteId() != null)
			return emergency.getVoteId().equals(sql.getVoteId());
		return rowId > 0 && emergency.getCachedBatchSourceRowId() == rowId
				&& Objects.equals(emergency.getPlayerName(), sql.getPlayerName())
				&& Objects.equals(emergency.getUuid(), sql.getUuid())
				&& Objects.equals(emergency.getService(), sql.getService()) && emergency.getTime() == sql.getTime()
				&& emergency.isRealVote() == sql.isRealVote() && Objects.equals(
						withoutSharedAdmissionAuthority(emergency.getText()), withoutSharedAdmissionAuthority(sql.getText()));
	}

	private boolean sameStoredLegacyPayload(DataNode data, OfflineBungeeVote vote) {
		return data.has("UUID") && data.has("Service") && data.has("Time")
				&& Objects.equals(vote.getUuid(), data.get("UUID").asString())
				&& Objects.equals(vote.getService(), data.get("Service").asString())
				&& vote.getTime() == data.get("Time").asLong()
				&& Objects.equals(vote.getPlayerName(), data.has("Name") ? data.get("Name").asString() : "")
				&& Objects.equals(vote.getText(), data.has("Text") ? data.get("Text").asString() : "")
				&& vote.isRealVote() == (data.has("Real") && data.get("Real").asBoolean());
	}

	/**
	 * Reads a vote identifier using the current key and the legacy key.
	 *
	 * @param data cached vote data
	 * @return stored vote identifier or an empty string
	 */
	private String readVoteId(DataNode data) {
		if (data.has("VoteId")) {
			return data.get("VoteId").asString();
		}
		if (data.has("VoteID")) {
			return data.get("VoteID").asString();
		}
		return "";
	}

	/**
	 * Reads an optional UUID from cached data.
	 *
	 * @param data cached data
	 * @param key value key
	 * @return parsed UUID or null
	 */
	private UUID readUuid(DataNode data, String key) {
		if (!data.has(key)) {
			return null;
		}
		String value = data.get(key).asString();
		if (value == null || value.isEmpty()) {
			return null;
		}
		try {
			return UUID.fromString(value);
		} catch (IllegalArgumentException ignored) {
			return null;
		}
	}

	private boolean matchesStoredVote(DataNode data, OfflineBungeeVote vote) {
		String storedVoteId = readVoteId(data);
		if (vote.getVoteId() != null) return vote.getVoteId().toString().equals(storedVoteId);
		return (storedVoteId == null || storedVoteId.isEmpty())
				&& Objects.equals(vote.getPlayerName(), data.has("Name") ? data.get("Name").asString() : "")
				&& Objects.equals(vote.getText(), data.has("Text") ? data.get("Text").asString() : "")
				&& vote.isRealVote() == (data.has("Real") && data.get("Real").asBoolean())
				&& vote.getUuid().equals(data.get("UUID").asString())
				&& vote.getService().equals(data.get("Service").asString())
				&& vote.getTime() == data.get("Time").asLong();
	}

	private boolean matchesStoredServerVote(String key, DataNode data, OfflineBungeeVote vote) {
		if (vote.getServerVoteCacheJsonKey() != null) return vote.getServerVoteCacheJsonKey().equals(key);
		String storedVoteId = readVoteId(data);
		if (vote.getVoteId() != null && !storedVoteId.isEmpty()) {
			return vote.getVoteId().toString().equals(storedVoteId);
		}
		// A SQL row is not a JSON emergency twin merely because a legacy tuple
		// matches. Pre-ID rows are not unique by those fields.
		if (vote.getServerVoteCacheRowId() > 0) return false;
		return matchesStoredVote(data, vote);
	}

	private boolean matchesStoredOnlineVote(String key, DataNode data, OfflineBungeeVote vote) {
		if (vote.getOnlineVoteCacheJsonKey() != null) return vote.getOnlineVoteCacheJsonKey().equals(key);
		String storedVoteId = readVoteId(data);
		if (vote.getVoteId() != null && !storedVoteId.isEmpty()) {
			return vote.getVoteId().toString().equals(storedVoteId);
		}
		if (vote.getOnlineVoteCacheRowId() > 0) return false;
		return matchesStoredVote(data, vote);
	}

	/** Persists a server vote in the JSON emergency journal. */
	private boolean persistServerVoteToJson(String server, OfflineBungeeVote vote) {
		if (jsonStorage == null || jsonStorageQuarantined) return false;
		synchronized (jsonStorage) { return persistServerVoteToJsonLocked(server, vote); }
	}

	private boolean persistServerVoteToJsonLocked(String server, OfflineBungeeVote vote) {
		if (jsonStorage == null || jsonStorageQuarantined) {
			return false;
		}
		if (!ensureEmergencyJournalMarker()) {
			return false;
		}
		try {
			Collection<String> keys = reservedJournalKeys(server, false);
			int index = nextCacheIndex(keys);
			vote.setServerVoteCacheJsonKey(String.valueOf(index));
			jsonStorage.addVote(server, index, vote);
			return verifyJsonServerVote(server, index, vote);
		} catch (RuntimeException e) {
			debug1(e);
			return false;
		}
	}

	/** Persists an online vote in the JSON emergency journal. */
	private boolean persistOnlineVoteToJson(String uuid, OfflineBungeeVote vote) {
		if (jsonStorage == null || jsonStorageQuarantined) return false;
		synchronized (jsonStorage) { return persistOnlineVoteToJsonLocked(uuid, vote); }
	}

	private boolean persistOnlineVoteToJsonLocked(String uuid, OfflineBungeeVote vote) {
		if (jsonStorage == null || jsonStorageQuarantined) {
			return false;
		}
		if (!ensureEmergencyJournalMarker()) {
			return false;
		}
		try {
			Collection<String> keys = reservedJournalKeys(uuid, true);
			int index = nextCacheIndex(keys);
			vote.setOnlineVoteCacheJsonKey(String.valueOf(index));
			jsonStorage.addVoteOnline(uuid, index, vote);
			return verifyJsonOnlineVote(uuid, index, vote);
		} catch (RuntimeException e) {
			debug1(e);
			return false;
		}
	}

	private Collection<String> reservedJournalKeys(String owner, boolean online) {
		Collection<String> loaded = online ? jsonStorage.getOnlineVotes(owner) : jsonStorage.getServerVotes(owner);
		Set<String> keys = new LinkedHashSet<>();
		if (loaded != null) keys.addAll(loaded);
		Path path = jsonStorage.getStoragePath();
		if (path == null) return keys;
		try {
			var document = VoteCacheDurability.readJournal(path);
			String lane = online ? "OnlineCache" : "VoteCache";
			if (!document.has(lane)) return keys;
			var owners = document.get(lane);
			if (!owners.isJsonObject()) throw new IllegalStateException("Unresolved cache lane structure");
			if (!owners.getAsJsonObject().has(owner)) return keys;
			var rows = owners.getAsJsonObject().get(owner);
			if (!rows.isJsonObject()) throw new IllegalStateException("Unresolved cache owner structure");
			for (var entry : rows.getAsJsonObject().entrySet()) keys.add(entry.getKey());
			return keys;
		} catch (IOException failure) {
			throw new IllegalStateException("Unable to reserve persisted vote journal keys", failure);
		}
	}

	protected boolean verifyJsonServerVote(String server, int index, OfflineBungeeVote vote) {
		try {
			return VoteCacheDurability.saveAndVerifyServerVote(jsonStorage, server, index, vote);
		} catch (VoteCacheDurability.ReloadFailedException failure) {
			jsonStorageQuarantined = true;
			debug1(failure);
			return false;
		}
	}

	protected boolean verifyJsonOnlineVote(String uuid, int index, OfflineBungeeVote vote) {
		try {
			return VoteCacheDurability.saveAndVerifyOnlineVote(jsonStorage, uuid, index, vote);
		} catch (VoteCacheDurability.ReloadFailedException failure) {
			jsonStorageQuarantined = true;
			debug1(failure);
			return false;
		}
	}

	protected boolean verifyJsonTimeVote(int index, VoteTimeQueue vote) {
		try {
			return VoteCacheDurability.saveAndVerifyTimeVote(jsonStorage, index, vote);
		} catch (VoteCacheDurability.ReloadFailedException failure) {
			jsonStorageQuarantined = true;
			debug1(failure);
			return false;
		}
	}

	private int nextCacheIndex(Collection<String> keys) {
		int index = 0;
		while (keys != null && keys.contains(String.valueOf(index))) {
			index++;
		}
		return index;
	}

	private boolean updateServerVoteJson(String server, OfflineBungeeVote vote) {
		if (jsonStorage == null || jsonStorageQuarantined) return false;
		synchronized (jsonStorage) { return updateServerVoteJsonLocked(server, vote); }
	}

	private boolean updateServerVoteJsonLocked(String server, OfflineBungeeVote vote) {
		if (jsonStorage == null || jsonStorageQuarantined) {
			return false;
		}
		Collection<String> keys = jsonStorage.getServerVotes(server);
		if (keys == null) {
			return false;
		}
		for (String key : keys) {
			DataNode data = jsonStorage.getServerVotes(server, key);
			if (data != null && data.isObject() && matchesStoredServerVote(key, data, vote)) {
				try {
					int index = Integer.parseInt(key);
					vote.setServerVoteCacheJsonKey(key);
					jsonStorage.addVote(server, index, vote);
					return verifyJsonServerVote(server, index, vote);
				} catch (RuntimeException e) {
					debug1(e);
					return false;
				}
			}
		}
		return false;
	}

	private boolean updateOnlineVoteJson(String uuid, OfflineBungeeVote vote) {
		if (jsonStorage == null || jsonStorageQuarantined) return false;
		synchronized (jsonStorage) { return updateOnlineVoteJsonLocked(uuid, vote); }
	}

	private boolean updateOnlineVoteJsonLocked(String uuid, OfflineBungeeVote vote) {
		if (jsonStorage == null || jsonStorageQuarantined) {
			return false;
		}
		Collection<String> keys = jsonStorage.getOnlineVotes(uuid);
		if (keys == null) {
			return false;
		}
		for (String key : keys) {
			DataNode data = jsonStorage.getOnlineVotes(uuid, key);
			if (data != null && data.isObject() && matchesStoredOnlineVote(key, data, vote)) {
				try {
					int index = Integer.parseInt(key);
					vote.setOnlineVoteCacheJsonKey(key);
					jsonStorage.addVoteOnline(uuid, index, vote);
					return verifyJsonOnlineVote(uuid, index, vote);
				} catch (RuntimeException e) {
					debug1(e);
					return false;
				}
			}
		}
		return false;
	}

	private boolean sameVoteIdentity(OfflineBungeeVote first, OfflineBungeeVote second) {
		if (first.getVoteId() != null || second.getVoteId() != null) {
			return first.getVoteId() != null && first.getVoteId().equals(second.getVoteId());
		}
		if (first.getServerVoteCacheRowId() > 0 || second.getServerVoteCacheRowId() > 0) {
			return first.getServerVoteCacheRowId() > 0
					&& first.getServerVoteCacheRowId() == second.getServerVoteCacheRowId();
		}
		if (first.getOnlineVoteCacheRowId() > 0 || second.getOnlineVoteCacheRowId() > 0) {
			return first.getOnlineVoteCacheRowId() > 0
					&& first.getOnlineVoteCacheRowId() == second.getOnlineVoteCacheRowId();
		}
		if (first.getServerVoteCacheJsonKey() != null || second.getServerVoteCacheJsonKey() != null) {
			return Objects.equals(first.getServerVoteCacheJsonKey(), second.getServerVoteCacheJsonKey());
		}
		if (first.getOnlineVoteCacheJsonKey() != null || second.getOnlineVoteCacheJsonKey() != null) {
			return Objects.equals(first.getOnlineVoteCacheJsonKey(), second.getOnlineVoteCacheJsonKey());
		}
		return first.getUuid().equals(second.getUuid()) && first.getService().equals(second.getService())
				&& first.getTime() == second.getTime();
	}

	private boolean matchesStoredTimeVote(String key, DataNode data, VoteTimeQueue vote) {
		if (vote.getTimedVoteCacheJsonKey() != null) {
			return vote.getTimedVoteCacheJsonKey().equals(key);
		}
		String storedVoteId = readVoteId(data);
		if (vote.getVoteId() != null && storedVoteId != null && !storedVoteId.isEmpty()) {
			return vote.getVoteId().toString().equals(storedVoteId);
		}
		// A SQL row is not an emergency JSON entry merely because its legacy
		// fields happen to match. Without a JSON entry key, leave it alone.
		if (vote.getTimedVoteCacheRowId() > 0) return false;
		return data.has("Name") && data.has("Service") && data.has("Time")
				&& vote.getName().equals(data.get("Name").asString())
				&& vote.getService().equals(data.get("Service").asString())
				&& vote.getTime() == data.get("Time").asLong();
	}

	/**
	 * Saves the vote cache to storage.
	 */
	public void saveVoteCache() {
		if (jsonStorage != null && !jsonStorageQuarantined) {
			jsonStorage.save();
		}
	}

	/**
	 * Adds a timed vote to the cache queue.
	 * @param vote the timed vote to add
	 * @return true when the vote was durably stored
	 */
	public synchronized boolean addTimeVoteToCache(VoteTimeQueue vote) {
		if (vote == null) {
			return false;
		}
		if (containsTimeVote(vote)) {
			debug1("Not caching duplicate timed vote " + vote.getVoteId());
			return true;
		}
		timeChangeQueue.add(vote);
		if (useMySQL) {
			boolean stored = timedVoteCacheTable.insertTimedVote(vote);
			if (!stored) {
				// Keep the ACK outbox durable even while SQL is unavailable. The JSON
				// store is the same emergency journal used by the other cache lanes and
				// is loaded again by loadJsonEmergencyVotes() after a restart.
				stored = persistTimeVoteToJson(vote);
				if (!stored) timeChangeQueue.remove(vote);
			}
			return stored;
		}
		if (jsonStorage == null || jsonStorageQuarantined) {
			timeChangeQueue.remove(vote);
			return false;
		}

		try {
			Collection<String> keys = jsonStorage.getTimedVoteCache();
			int index = 0;
			while (keys != null && keys.contains(String.valueOf(index))) {
				index++;
			}
			vote.setTimedVoteCacheJsonKey(String.valueOf(index));
			jsonStorage.addTimedVote(index, vote);
			if (verifyJsonTimeVote(index, vote)) return true;
			timeChangeQueue.remove(vote);
			return false;
		} catch (RuntimeException e) {
			timeChangeQueue.remove(vote);
			debug1(e);
			return false;
		}
	}

	private boolean containsTimeVote(VoteTimeQueue expected) {
		for (VoteTimeQueue candidate : timeChangeQueue) {
			if (candidate == null) continue;
			if (expected.getVoteId() != null && expected.getVoteId().equals(candidate.getVoteId())) return true;
			if (expected.getVoteId() == null && candidate.getVoteId() == null
					&& expected.getUuid().equals(candidate.getUuid())
					&& expected.getService().equals(candidate.getService())
					&& expected.getTime() == candidate.getTime()) return true;
		}
		return false;
	}

	private VoteTimeQueue findSqlEmergencyTwin(VoteTimeQueue emergency) {
		if (emergency.getVoteId() == null) return null;
		for (VoteTimeQueue candidate : timeChangeQueue) {
			if (candidate == null || candidate.getTimedVoteCacheRowId() <= 0
					|| candidate.getTimedVoteCacheJsonKey() != null) continue;
			if (emergency.getVoteId().equals(candidate.getVoteId())) return candidate;
		}
		return null;
	}

	/** Persists a timed vote in the JSON emergency journal. */
	private boolean persistTimeVoteToJson(VoteTimeQueue vote) {
		if (jsonStorage == null || jsonStorageQuarantined) return false;
		synchronized (jsonStorage) { return persistTimeVoteToJsonLocked(vote); }
	}

	private boolean persistTimeVoteToJsonLocked(VoteTimeQueue vote) {
		if (jsonStorage == null || jsonStorageQuarantined) return false;
		if (!ensureEmergencyJournalMarker()) {
			return false;
		}
		try {
			int index = nextCacheIndex(jsonStorage.getTimedVoteCache());
			vote.setTimedVoteCacheJsonKey(String.valueOf(index));
			jsonStorage.addTimedVote(index, vote);
			return verifyJsonTimeVote(index, vote);
		} catch (RuntimeException failure) {
			debug1(failure);
			return false;
		}
	}

	/**
	 * Persists changed delivery state for a queued rollover vote.
	 *
	 * @param vote queued vote to update
	 * @return true when the durable state update completed
	 */
	public synchronized boolean updateTimeVote(VoteTimeQueue vote) {
		if (useMySQL) {
			if (timedVoteCacheTable.updateTimedVote(vote)) {
				return !hasJsonTimeVote(vote) || updateTimeVoteJson(vote);
			}
			if (vote.getTimedVoteCacheRowId() > 0) {
				// Rejection is monotonic and has no reward side effects. A durable JSON
				// rejection fence may safely override a stale SQL timed row on recovery.
				// Ordinary reward-bearing rows still require their SQL update.
				if (!vote.isDelayRejected()) return false;
				return hasJsonTimeVote(vote) ? updateTimeVoteJson(vote) : persistTimeVoteToJson(vote);
			}
			// A timed vote can have been admitted to the JSON emergency journal when
			// its initial SQL insert failed. Keep delivery-state ACKs durable there
			// until the SQL row is available again.
			return updateTimeVoteJson(vote);
		}
		return updateTimeVoteJson(vote);
	}

	/**
	 * Durably upgrades a legacy timed row with the stable ID required by reliable
	 * multi-proxy delivery. The in-memory object is restored on failure so callers
	 * cannot mistake an unpersisted identifier for a durable one.
	 */
	public synchronized boolean assignLegacyTimeVoteId(VoteTimeQueue vote, UUID voteId) {
		if (vote == null || voteId == null) return false;
		if (vote.getVoteId() != null) return voteId.equals(vote.getVoteId());
		if (vote.getTimedVoteCacheRowId() <= 0 && vote.getTimedVoteCacheJsonKey() == null) return false;
		vote.setVoteId(voteId);
		boolean jsonPresent = vote.getTimedVoteCacheJsonKey() != null || hasJsonTimeVote(vote);
		boolean jsonStored = !jsonPresent || updateTimeVoteJson(vote);
		boolean primaryStored = !useMySQL || vote.getTimedVoteCacheRowId() <= 0
				|| timedVoteCacheTable.assignLegacyTimedVoteId(vote, voteId);
		if (primaryStored && jsonStored) return true;
		vote.setVoteId(null);
		return false;
	}

	private boolean updateTimeVoteJson(VoteTimeQueue vote) {
		if (jsonStorage == null || jsonStorageQuarantined) return false;

		Collection<String> keys = jsonStorage.getTimedVoteCache();
		if (keys == null) {
			return false;
		}
		for (String key : keys) {
			DataNode data = jsonStorage.getTimedVoteCache(key);
			if (data != null && data.isObject() && matchesStoredTimeVote(key, data, vote)) {
				try {
					int index = Integer.parseInt(key);
					vote.setTimedVoteCacheJsonKey(key);
					jsonStorage.addTimedVote(index, vote);
					return verifyJsonTimeVote(index, vote);
				} catch (NumberFormatException e) {
					debug1(e);
					return false;
				} catch (RuntimeException e) {
					debug1(e);
					return false;
				}
			}
		}
		return false;
	}

	/**
	 * Removes a queued rollover vote after its normal processing completes.
	 *
	 * @param vote processed queued vote
	 * @return true when durable storage and the in-memory queue were updated
	 */
	public synchronized boolean removeTimeVote(VoteTimeQueue vote) {
		if (useMySQL) {
			if (timedVoteCacheTable.removeVote(vote)) {
				if (hasJsonTimeVote(vote) && !removeEmergencyTimeVoteJson(vote)) return false;
				timeChangeQueue.remove(vote);
				return true;
			}
			if (vote.getTimedVoteCacheRowId() > 0) return false;
			// The SQL row may never have existed when this vote was admitted to the
			// JSON emergency journal. Remove that durable fallback before dropping the
			// in-memory ACK outbox.
			return removeEmergencyTimeVoteJson(vote);
		}
		return removeTimeVoteJson(vote);
	}

	private boolean hasJsonTimeVote(VoteTimeQueue vote) {
		if (jsonStorage == null) return false;
		try {
			Collection<String> keys = jsonStorage.getTimedVoteCache();
			if (keys == null) return false;
			for (String key : keys) {
				DataNode data = jsonStorage.getTimedVoteCache(key);
				if (data != null && data.isObject() && matchesStoredTimeVote(key, data, vote)) return true;
			}
			return false;
		} catch (RuntimeException failure) {
			debug1(failure);
			// An unreadable emergency journal may contain the same vote. Fail closed
			// instead of removing the only in-memory reference and replaying it later.
			return true;
		}
	}

	private boolean removeEmergencyTimeVoteJson(VoteTimeQueue vote) {
		if (jsonStorage == null || jsonStorageQuarantined) return false;
		Collection<String> keys = jsonStorage.getTimedVoteCache();
		if (keys == null) return false;
		ArrayList<VoteTimeQueue> remaining = new ArrayList<>();
		boolean found = false;
		for (String key : keys) {
			DataNode data = jsonStorage.getTimedVoteCache(key);
			if (data == null || !data.isObject()) return false;
			if (matchesStoredTimeVote(key, data, vote)) {
				found = true;
				continue;
			}
			VoteTimeQueue queued = decodeJsonTimedVote(key, data);
			if (queued == null) return false;
			remaining.add(queued);
		}
		if (!found) return false;
		return rewriteJsonTimeVotesAndRemove(vote, remaining);
	}

	private boolean removeTimeVoteJson(VoteTimeQueue vote) {
		ArrayList<VoteTimeQueue> remaining = new ArrayList<>(timeChangeQueue);
		remaining.remove(vote);
		if (jsonStorage == null || jsonStorageQuarantined) return false;
		return rewriteJsonTimeVotesAndRemove(vote, remaining);
	}

	private boolean rewriteJsonTimeVotesAndRemove(VoteTimeQueue vote, Collection<VoteTimeQueue> remaining) {
		try {
			jsonStorage.removeTimedVotes();
			int index = 0;
			Set<String> usedKeys = new LinkedHashSet<>();
			for (VoteTimeQueue queued : remaining) {
				String key = queued.getTimedVoteCacheJsonKey();
				if (key == null || !key.matches("\\d+") || !usedKeys.add(key)) {
					while (usedKeys.contains(String.valueOf(index))) index++;
					key = String.valueOf(index);
					usedKeys.add(key);
				}
				int entryIndex = Integer.parseInt(key);
				queued.setTimedVoteCacheJsonKey(key);
				jsonStorage.addTimedVote(entryIndex, queued);
				index = Math.max(index, entryIndex + 1);
			}
			boolean removedDurably = VoteCacheDurability.saveAndVerifyRemoval(jsonStorage, () -> {
				Collection<String> keys = jsonStorage.getTimedVoteCache();
				if (keys == null) return true;
				for (String key : keys) {
					DataNode data = jsonStorage.getTimedVoteCache(key);
					if (data != null && data.isObject() && matchesStoredTimeVote(key, data, vote)) return false;
				}
				return true;
			});
			if (!removedDurably) return false;
			timeChangeQueue.remove(vote);
			return true;
		} catch (VoteCacheDurability.ReloadFailedException failure) {
			jsonStorageQuarantined = true;
			debug1(failure);
			return false;
		} catch (RuntimeException e) {
			debug1(e);
			return false;
		}
	}

	/**
	 * Records completed timed-vote side effects outside the mutable queue file.
	 * This tombstone closes the crash window where both updating and deleting the
	 * queue row fail after those side effects have already committed.
	 */
	public synchronized boolean markTimeVoteCompletedDurably(VoteTimeQueue vote) {
		Path target = timeVoteCompletionPath(vote);
		if (target == null) return false;
		Path staged = null;
		try {
			Files.createDirectories(target.getParent());
			staged = Files.createTempFile(target.getParent(), ".completion-", ".tmp");
			Files.writeString(staged, timeVoteCompletionIdentity(vote), StandardCharsets.UTF_8);
			try {
				DurableFiles.publishStagedFile(staged, target);
			} catch (DurableFiles.PublishedException published) {
				// The tombstone is already visible; the read-back below is authoritative.
			}
			return hasTimeVoteCompletion(vote);
		} catch (IOException | RuntimeException failure) {
			debug1(failure);
			return false;
		} finally {
			if (staged != null) {
				try { Files.deleteIfExists(staged); } catch (IOException ignored) { }
			}
		}
	}

	public synchronized boolean hasTimeVoteCompletion(VoteTimeQueue vote) {
		Path target = timeVoteCompletionPath(vote);
		if (target == null || !Files.isRegularFile(target)) return false;
		try {
			return timeVoteCompletionIdentity(vote).equals(Files.readString(target, StandardCharsets.UTF_8));
		} catch (IOException | RuntimeException failure) {
			debug1(failure);
			return false;
		}
	}

	public synchronized void clearTimeVoteCompletion(VoteTimeQueue vote) {
		Path target = timeVoteCompletionPath(vote);
		if (target == null) return;
		try {
			DurableFiles.deleteIfExists(target);
		} catch (IOException | RuntimeException failure) {
			debug1(failure);
		}
	}

	/**
	 * Records a consumed multi-proxy vote before the receiver drops its in-memory
	 * retry fence. This deliberately uses the JSON cache's sibling directory even
	 * when SQL is the primary cache, so it remains available during SQL recovery.
	 *
	 * @param voteId stable multi-proxy vote identity
	 * @return true when the completion record is durably readable
	 */
	public synchronized boolean markMultiProxyVoteCompletedDurably(UUID voteId) {
		Path target = multiProxyVoteCompletionPath(voteId);
		if (target == null) return false;
		Path staged = null;
		try {
			Files.createDirectories(target.getParent());
			if (hasMultiProxyVoteCompletion(voteId)) return true;
			staged = Files.createTempFile(target.getParent(), ".multiproxy-completion-", ".tmp");
			Files.writeString(staged, voteId.toString(), StandardCharsets.UTF_8);
			try {
				DurableFiles.publishStagedFile(staged, target);
			} catch (DurableFiles.PublishedException published) {
				// The record is visible; the read-back below decides whether it is usable.
			}
			if (!hasMultiProxyVoteCompletion(voteId)) return false;
			// Sender outboxes have no expiry, so their matching receiver fences must
			// remain for the same lifetime. Pruning by count can turn a late retry into
			// a second reward after enough newer votes complete.
			return true;
		} catch (IOException | RuntimeException failure) {
			debug1(failure);
			return false;
		} finally {
			if (staged != null) {
				try { Files.deleteIfExists(staged); } catch (IOException ignored) { }
			}
		}
	}

	/** Checks whether a multi-proxy receiver completion survived this runtime. */
	public synchronized boolean hasMultiProxyVoteCompletion(UUID voteId) {
		Path target = multiProxyVoteCompletionPath(voteId);
		if (target == null || !Files.isRegularFile(target)) return false;
		try {
			return voteId.toString().equals(Files.readString(target, StandardCharsets.UTF_8));
		} catch (IOException | RuntimeException failure) {
			debug1(failure);
			return false;
		}
	}

	/** Idempotently removes a completion fence after its origin retired the outbox. */
	public synchronized boolean removeMultiProxyVoteCompletion(UUID voteId) {
		Path target = multiProxyVoteCompletionPath(voteId);
		if (target == null) return false;
		try {
			DurableFiles.deleteIfExists(target);
			return !Files.exists(target);
		} catch (IOException | RuntimeException failure) {
			debug1(failure);
			return false;
		}
	}

	private Path timeVoteCompletionPath(VoteTimeQueue vote) {
		if (vote == null || jsonStorage == null || jsonStorage.getStoragePath() == null) return null;
		Path storage = jsonStorage.getStoragePath().toAbsolutePath().normalize();
		Path name = storage.getFileName();
		if (name == null) return null;
		UUID key = vote.getVoteId() != null ? vote.getVoteId()
				: UUID.nameUUIDFromBytes(timeVoteCompletionIdentity(vote).getBytes(StandardCharsets.UTF_8));
		return storage.resolveSibling(name + ".completed-timed-votes").resolve(key.toString());
	}

	private Path multiProxyVoteCompletionPath(UUID voteId) {
		if (voteId == null || jsonStorage == null || jsonStorage.getStoragePath() == null) return null;
		Path storage = jsonStorage.getStoragePath().toAbsolutePath().normalize();
		Path name = storage.getFileName();
		if (name == null) return null;
		return storage.resolveSibling(name + ".completed-multiproxy-votes").resolve(voteId.toString());
	}

	private String timeVoteCompletionIdentity(VoteTimeQueue vote) {
		return (vote.getVoteId() == null ? "" : vote.getVoteId()) + "\n" + vote.getUuid() + "\n"
				+ vote.getName() + "\n" + vote.getService() + "\n" + vote.getTime();
	}

	/**
	 * Loads vote cache from storage.
	 */
	public synchronized void load() {
		if (useMySQL) unresolvedSqlBatchIdentity = true;
		if (jsonStorage != null) {
			try { jsonStorage.reload(); jsonStorageQuarantined = false; }
			catch (RuntimeException failure) { jsonStorageQuarantined = true; throw failure; }
		}
		if (useMySQL) {
			final List<ProxyVoteCacheTable.VoteRow> serverRows;
			final List<ProxyOnlineVoteCacheTable.VoteRow> onlineRows;
			final List<ProxyTimedVoteCacheTable.TimedVoteRow> timedRows;
			try {
				serverRows = voteCacheTable.getAllVotesChecked();
				onlineRows = onlineVoteCacheTable.getAllVotesChecked();
				timedRows = timedVoteCacheTable.getAllVotesChecked();
			} catch (SQLException failure) {
				throw new IllegalStateException("Unable to read proxy vote cache snapshot", failure);
			}
			ConcurrentHashMap<String, ArrayList<OfflineBungeeVote>> previousVotes = cachedVotes;
			ConcurrentHashMap<String, ArrayList<OfflineBungeeVote>> previousOnlineVotes = cachedOnlineVotes;
			Queue<VoteTimeQueue> previousTimedVotes = timeChangeQueue;
			cachedVotes = new ConcurrentHashMap<>();
			cachedOnlineVotes = new ConcurrentHashMap<>();
			timeChangeQueue = new ConcurrentLinkedQueue<>();
			try {
				Set<Integer> serverSourceRows = new LinkedHashSet<>();
				Set<Integer> onlineSourceRows = new LinkedHashSet<>();
				for (ProxyVoteCacheTable.VoteRow row : serverRows) serverSourceRows.add(row.getId());
				for (ProxyOnlineVoteCacheTable.VoteRow row : onlineRows) onlineSourceRows.add(row.getId());
				// Load votes from MySQL
				serverRows.forEach(voteRow -> {
					OfflineBungeeVote vote = new OfflineBungeeVote(voteRow.getVoteId(), voteRow.getPlayerName(),
							voteRow.getUuid(), voteRow.getService(), voteRow.getTime(), voteRow.isRealVote(),
							withoutSharedAdmissionAuthority(voteRow.getText()), voteRow.isBroadcastForwarded(), voteRow.isProxyBroadcastHandled(),
							VoteTimeQueue.decodeBroadcastForwardedServers(voteRow.getBroadcastTargets()),
							VoteTimeQueue.decodeBroadcastForwardedServers(voteRow.getBroadcastForwardedServers()),
							voteRow.isRewardDelivered(), OfflineBungeeVote.decodeHttpDeliveryIds(voteRow.getHttpDeliveryIds()),
							OfflineBungeeVote.decodeHttpBroadcastDeliveryIds(voteRow.getHttpBroadcastDeliveryIds()));
					if (voteRow.isWasOnlineKnown()) vote.setWasOnline(voteRow.isWasOnline());
					if (voteRow.getDelayValidation() >= 0) vote.setDelayValidated(voteRow.getDelayValidation() == 1);
					else vote.clearDelayValidation();
					vote.setServerVoteCacheRowId(voteRow.getId());
					String server = voteRow.getServer();
					cachedVotes.putIfAbsent(server, new ArrayList<>());
					cachedVotes.get(server).add(vote);
				});

				// Load online votes from MySQL
				onlineRows.forEach(voteRow -> {
					OfflineBungeeVote vote = new OfflineBungeeVote(voteRow.getVoteId(), voteRow.getPlayerName(),
							voteRow.getUuid(), voteRow.getService(), voteRow.getTime(), voteRow.isRealVote(),
							withoutSharedAdmissionAuthority(voteRow.getText()), voteRow.isBroadcastForwarded(), voteRow.isProxyBroadcastHandled(),
							VoteTimeQueue.decodeBroadcastForwardedServers(voteRow.getBroadcastTargets()),
							VoteTimeQueue.decodeBroadcastForwardedServers(voteRow.getBroadcastForwardedServers()),
							voteRow.isRewardDelivered(), OfflineBungeeVote.decodeHttpDeliveryIds(voteRow.getHttpDeliveryIds()),
							OfflineBungeeVote.decodeHttpBroadcastDeliveryIds(voteRow.getHttpBroadcastDeliveryIds()));
					if (voteRow.isWasOnlineKnown()) vote.setWasOnline(voteRow.isWasOnline());
					if (voteRow.getDelayValidation() >= 0) vote.setDelayValidated(voteRow.getDelayValidation() == 1);
					else vote.clearDelayValidation();
					vote.setOnlineVoteCacheRowId(voteRow.getId());
					String player = vote.getUuid();
					cachedOnlineVotes.putIfAbsent(player, new ArrayList<>());
					cachedOnlineVotes.get(player).add(vote);
				});

				// Load timed votes from MySQL
				ArrayList<VoteTimeQueue> timedVotes = new ArrayList<>();
				timedRows.forEach(timedVoteRow -> {
					VoteTimeQueue voteTimeQueue = new VoteTimeQueue(timedVoteRow.getVoteId(), timedVoteRow.getPlayerName(),
							timedVoteRow.getService(), timedVoteRow.getTime(), timedVoteRow.isProxyBroadcastHandled(),
							VoteTimeQueue.decodeBroadcastForwardedServers(timedVoteRow.getBroadcastTargets()),
							VoteTimeQueue.decodeBroadcastForwardedServers(timedVoteRow.getBroadcastForwardedServers()),
							withoutSharedAdmissionAuthority(timedVoteRow.getTotals()), timedVoteRow.isProcessed(),
							timedVoteRow.isMultiProxyForwardingHandled(), timedVoteRow.getUuid(),
							VoteTimeQueue.decodeHttpBroadcastDeliveryIds(timedVoteRow.getHttpBroadcastDeliveryIds()));
					voteTimeQueue.setMultiProxyForwardingRequired(timedVoteRow.isMultiProxyForwardingRequired());
					voteTimeQueue.setMultiProxyCapabilityDiscoveryPending(
							timedVoteRow.isMultiProxyCapabilityDiscoveryPending());
					voteTimeQueue.setVotePartyApplied(timedVoteRow.isVotePartyApplied());
					voteTimeQueue.setTotalsApplied(timedVoteRow.isTotalsApplied());
					voteTimeQueue.setRealVote(timedVoteRow.isRealVote());
					if (timedVoteRow.isWasOnlineKnown()) voteTimeQueue.setWasOnline(timedVoteRow.isWasOnline());
					if (timedVoteRow.getDelayValidation() >= 0) {
						voteTimeQueue.setDelayValidated(timedVoteRow.getDelayValidation() == 1);
					} else voteTimeQueue.clearDelayValidation();
					voteTimeQueue.setMultiProxyOrigin(timedVoteRow.getMultiProxyOrigin() == null ? ""
							: timedVoteRow.getMultiProxyOrigin());
					voteTimeQueue.setMultiProxyCompletionPending(timedVoteRow.isMultiProxyCompletionPending());
					voteTimeQueue.setMultiProxyRecipients(
							VoteTimeQueue.decodeBroadcastForwardedServers(timedVoteRow.getMultiProxyRecipients()));
					voteTimeQueue.setMultiProxyAcknowledgedServers(
							VoteTimeQueue.decodeBroadcastForwardedServers(timedVoteRow.getMultiProxyAcknowledgedServers()));
					voteTimeQueue.setMultiProxyLegacyPendingRecipients(
							VoteTimeQueue.decodeBroadcastForwardedServers(
									timedVoteRow.getMultiProxyLegacyPendingRecipients()));
					voteTimeQueue.setTimedVoteCacheRowId(timedVoteRow.getId());
					timedVotes.add(voteTimeQueue);
				});
				timeChangeQueue.addAll(timedVotes);
				unresolvedSqlBatchIdentity = !loadJsonEmergencyVotes(serverSourceRows, onlineSourceRows);
			} catch (RuntimeException failure) {
				cachedVotes = previousVotes;
				cachedOnlineVotes = previousOnlineVotes;
				timeChangeQueue = previousTimedVotes;
				throw failure;
			}

		} else {
			cachedVotes.clear();
			cachedOnlineVotes.clear();
			timeChangeQueue.clear();
			try {
				for (String key : jsonStorage.getTimedVoteCache()) {
					DataNode data = jsonStorage.getTimedVoteCache(key);

					VoteTimeQueue queuedVote = decodeJsonTimedVote(key, data);
					if (queuedVote != null) getTimeChangeQueue().add(queuedVote);
				}

			} catch (Exception e) {
				e.printStackTrace();
			}

			try {
				for (String server : jsonStorage.getServers()) {
					ArrayList<OfflineBungeeVote> votes = new ArrayList<>();
					for (String num : jsonStorage.getServerVotes(server)) {
						DataNode data = jsonStorage.getServerVotes(server, num);

						if (data != null && data.isObject()) {

							String name = data.has("Name") ? data.get("Name").asString() : "";
							String uuid = data.has("UUID") ? data.get("UUID").asString() : "";
							String service = data.has("Service") ? data.get("Service").asString() : "";
							long time = data.has("Time") ? data.get("Time").asLong() : 0L;
							boolean real = data.has("Real") && data.get("Real").asBoolean();
							String text = data.has("Text") ? data.get("Text").asString() : "";
							String voteId = readVoteId(data);
							boolean broadcastForwarded = data.has("BroadcastForwarded")
									&& data.get("BroadcastForwarded").asBoolean();
							boolean proxyBroadcastHandled = data.has("ProxyBroadcastHandled")
									&& data.get("ProxyBroadcastHandled").asBoolean();
							String broadcastTargets = data.has("BroadcastTargets")
									? data.get("BroadcastTargets").asString()
									: "";
							String broadcastForwardedServers = data.has("BroadcastForwardedServers")
									? data.get("BroadcastForwardedServers").asString()
									: "";
							String httpDeliveryIds = data.has("HttpDeliveryIds")
									? data.get("HttpDeliveryIds").asString() : "";
							String httpBroadcastDeliveryIds = data.has("HttpBroadcastDeliveryIds")
									? data.get("HttpBroadcastDeliveryIds").asString() : "";
							boolean rewardDelivered = data.has("RewardDelivered")
									&& data.get("RewardDelivered").asBoolean();
							boolean wasOnlineKnown = data.has("WasOnlineKnown")
									&& data.get("WasOnlineKnown").asBoolean();

							OfflineBungeeVote vote = new OfflineBungeeVote(voteId, name, uuid, service, time, real, text,
									broadcastForwarded, proxyBroadcastHandled,
									VoteTimeQueue.decodeBroadcastForwardedServers(broadcastTargets),
									VoteTimeQueue.decodeBroadcastForwardedServers(broadcastForwardedServers),
								rewardDelivered, OfflineBungeeVote.decodeHttpDeliveryIds(httpDeliveryIds),
								OfflineBungeeVote.decodeHttpBroadcastDeliveryIds(httpBroadcastDeliveryIds));
							if (wasOnlineKnown) vote.setWasOnline(data.get("WasOnline").asBoolean());
							if (data.has("DelayValidationKnown") && data.get("DelayValidationKnown").asBoolean())
								vote.setDelayValidated(data.has("DelayValidated") && data.get("DelayValidated").asBoolean());
							else vote.clearDelayValidation();
							restoreCachedVoteBatch(vote, data);
							vote.setServerVoteCacheJsonKey(num);
							votes.add(vote);
						}
					}
					cachedVotes.put(server, votes);
				}
			} catch (Exception e) {
				e.printStackTrace();
			}

			try {
				for (String player : jsonStorage.getPlayers()) {
					ArrayList<OfflineBungeeVote> votes = new ArrayList<>();
					for (String num : jsonStorage.getOnlineVotes(player)) {
						DataNode data = jsonStorage.getOnlineVotes(player, num);

						if (data != null && data.isObject()) {

							String name = data.has("Name") ? data.get("Name").asString() : "";
							String uuid = data.has("UUID") ? data.get("UUID").asString() : "";
							String service = data.has("Service") ? data.get("Service").asString() : "";
							long time = data.has("Time") ? data.get("Time").asLong() : 0L;
							boolean real = data.has("Real") && data.get("Real").asBoolean();
							String text = data.has("Text") ? data.get("Text").asString() : "";
							String voteId = readVoteId(data);
							boolean broadcastForwarded = data.has("BroadcastForwarded")
									&& data.get("BroadcastForwarded").asBoolean();
							boolean proxyBroadcastHandled = data.has("ProxyBroadcastHandled")
									&& data.get("ProxyBroadcastHandled").asBoolean();
							String broadcastTargets = data.has("BroadcastTargets")
									? data.get("BroadcastTargets").asString()
									: "";
							String broadcastForwardedServers = data.has("BroadcastForwardedServers")
									? data.get("BroadcastForwardedServers").asString()
									: "";
							String httpDeliveryIds = data.has("HttpDeliveryIds")
									? data.get("HttpDeliveryIds").asString() : "";
							String httpBroadcastDeliveryIds = data.has("HttpBroadcastDeliveryIds")
									? data.get("HttpBroadcastDeliveryIds").asString() : "";
							boolean rewardDelivered = data.has("RewardDelivered")
									&& data.get("RewardDelivered").asBoolean();
							boolean wasOnlineKnown = data.has("WasOnlineKnown")
									&& data.get("WasOnlineKnown").asBoolean();

							OfflineBungeeVote vote = new OfflineBungeeVote(voteId, name, uuid, service, time, real, text,
									broadcastForwarded, proxyBroadcastHandled,
									VoteTimeQueue.decodeBroadcastForwardedServers(broadcastTargets),
									VoteTimeQueue.decodeBroadcastForwardedServers(broadcastForwardedServers),
								rewardDelivered, OfflineBungeeVote.decodeHttpDeliveryIds(httpDeliveryIds),
								OfflineBungeeVote.decodeHttpBroadcastDeliveryIds(httpBroadcastDeliveryIds));
							if (wasOnlineKnown) vote.setWasOnline(data.get("WasOnline").asBoolean());
							if (data.has("DelayValidationKnown") && data.get("DelayValidationKnown").asBoolean())
								vote.setDelayValidated(data.has("DelayValidated") && data.get("DelayValidated").asBoolean());
							else vote.clearDelayValidation();
							restoreCachedVoteBatch(vote, data);
							vote.setOnlineVoteCacheJsonKey(num);
							votes.add(vote);
						}
					}
					cachedOnlineVotes.put(player, votes);
				}
			} catch (Exception e) {
				e.printStackTrace();
			}

		}

		// log vote cache load summary

		debug1("Loaded " + cachedVotes.size() + " server vote caches.");
		int totalServerVotes = cachedVotes.values().stream().mapToInt(ArrayList::size).sum();
		debug1("Loaded " + totalServerVotes + " total server votes.");

		debug1("Loaded " + cachedOnlineVotes.size() + " online vote caches.");
		int totalOnlineVotes = cachedOnlineVotes.values().stream().mapToInt(ArrayList::size).sum();
		debug1("Loaded " + totalOnlineVotes + " total online votes.");

		debug1("Loaded " + timeChangeQueue.size() + " timed votes.");

	}

	/**
	 * Loads entries written to the JSON emergency journal while MySQL was
	 * unavailable. Stable vote IDs bind duplicates; legacy twins require the exact
	 * persisted SQL source row and complete original vote identity.
	 */
	private boolean loadJsonEmergencyVotes(Set<Integer> serverSourceRows, Set<Integer> onlineSourceRows) {
		if (jsonStorage == null) return false;
		if (!jsonStorage.hasEmergencyJournalMarker()) return true;
		boolean resolved = true;
		com.google.gson.JsonObject persistedJournal = null;
		try {
			if (jsonStorage.getStoragePath() != null) {
				persistedJournal = VoteCacheDurability.readJournal(jsonStorage.getStoragePath());
				resolved = sqlJournalStructureIsValid(persistedJournal);
			}
		}
		catch (IOException | RuntimeException invalid) {
			resolved = false;
			debug1(new IllegalStateException("Unable to classify SQL vote journal structure"));
		}
		List<Entry<String, OfflineBungeeVote>> orphanedServerTwins = new ArrayList<>();
		List<Entry<String, OfflineBungeeVote>> orphanedOnlineTwins = new ArrayList<>();
		try {
			// Timed votes use the JSON store as an emergency outbox when the SQL
			// insert failed. Merge them before the ordinary cache lanes so an ACK
			// outbox is not lost across a proxy restart.
			Collection<String> timedKeys = jsonStorage.getTimedVoteCache();
			if (timedKeys != null) {
				for (String key : timedKeys) {
					DataNode data = jsonStorage.getTimedVoteCache(key);
					VoteTimeQueue vote = decodeJsonTimedVote(key, data);
					if (vote == null) continue;
					VoteTimeQueue sqlTwin = findSqlEmergencyTwin(vote);
					if (sqlTwin != null) {
						// A failed/uncertain SQL insert can leave the same durable vote in
						// both stores. Bind this exact emergency entry to one SQL row so
						// later state updates and deletion clean up both copies without
						// collapsing separate identical rows.
						sqlTwin.setTimedVoteCacheJsonKey(key);
						if (vote.isDelayRejected() || sqlTwin.isDelayRejected()) {
							// SQL may predate a rejection fence or its completion. Merge the
							// irreversible decision and completion, then synchronize both copies
							// before any receipt release or deletion.
							if (vote.isDelayRejected()) {
								sqlTwin.setUuid(vote.getUuid());
								if (!vote.getMultiProxyOrigin().isBlank())
									sqlTwin.setMultiProxyOrigin(vote.getMultiProxyOrigin());
								sqlTwin.setProcessed(sqlTwin.isProcessed() || vote.isProcessed());
							}
							sqlTwin.markDelayRejected();
							if (sqlTwin.isProcessed() && !sqlTwin.getMultiProxyOrigin().isBlank())
								sqlTwin.setMultiProxyCompletionPending(true);
						}
					} else {
						timeChangeQueue.add(vote);
					}
				}
			}
			Collection<String> servers = jsonStorage.getServers();
			if (servers != null) {
				for (String server : servers) {
					Collection<String> keys = jsonStorage.getServerVotes(server);
					if (keys == null) {
						continue;
					}
					for (String key : keys) {
						OfflineBungeeVote vote;
						try {
							DataNode data = persistedJournal == null ? jsonStorage.getServerVotes(server, key)
									: persistedSqlJournalVote(persistedJournal, "VoteCache", server, key);
							validateSqlJournalIdentity(data);
							vote = decodeJsonVote(data);
						} catch (RuntimeException invalid) {
							resolved = false;
							debug1(new IllegalStateException("Invalid SQL vote journal identity"));
							continue;
						}
						if (vote == null) { resolved = false; continue; }
						vote.setServerVoteCacheJsonKey(key);
						OfflineBungeeVote sqlTwin = findServerVoteSqlTwin(server, vote);
						if (!vote.isCachedVoteBatchValid()) resolved = false;
						if (sqlTwin != null) {
							sqlTwin.setServerVoteCacheJsonKey(key);
							sqlTwin.copyCachedVoteBatch(vote);
							if (vote.getVoteId() != null) sqlTwin.assignCachedVoteId(vote.getVoteId());
						}
						else if (vote.getCachedBatchSourceRowId() > 0) {
							// Only a complete SQL snapshot can prove this source was removed.
							// A present or malformed unmatched source stays on disk, outside replay.
							if (vote.isCachedVoteBatchValid() && !serverSourceRows.contains(vote.getCachedBatchSourceRowId()))
                                orphanedServerTwins.add(Map.entry(server, vote));
							else resolved = false;
						} else cachedVotes.computeIfAbsent(server, ignored -> new ArrayList<>()).add(vote);
					}
				}
			}
			Collection<String> players = jsonStorage.getPlayers();
			if (players != null) {
				for (String player : players) {
					Collection<String> keys = jsonStorage.getOnlineVotes(player);
					if (keys == null) {
						continue;
					}
					for (String key : keys) {
						OfflineBungeeVote vote;
						try {
							DataNode data = persistedJournal == null ? jsonStorage.getOnlineVotes(player, key)
									: persistedSqlJournalVote(persistedJournal, "OnlineCache", player, key);
							validateSqlJournalIdentity(data);
							vote = decodeJsonVote(data);
						} catch (RuntimeException invalid) {
							resolved = false;
							debug1(new IllegalStateException("Invalid SQL vote journal identity"));
							continue;
						}
						if (vote == null) { resolved = false; continue; }
						vote.setOnlineVoteCacheJsonKey(key);
						OfflineBungeeVote sqlTwin = findOnlineVoteSqlTwin(player, vote);
						if (!vote.isCachedVoteBatchValid()) resolved = false;
						if (sqlTwin != null) {
							sqlTwin.setOnlineVoteCacheJsonKey(key);
							sqlTwin.copyCachedVoteBatch(vote);
							if (vote.getVoteId() != null) sqlTwin.assignCachedVoteId(vote.getVoteId());
						}
						else if (vote.getCachedBatchSourceRowId() > 0) {
							if (vote.isCachedVoteBatchValid() && !onlineSourceRows.contains(vote.getCachedBatchSourceRowId()))
                                orphanedOnlineTwins.add(Map.entry(player, vote));
							else resolved = false;
						} else cachedOnlineVotes.computeIfAbsent(player, ignored -> new ArrayList<>()).add(vote);
					}
				}
			}
		} catch (RuntimeException e) {
			resolved = false;
			debug1(new IllegalStateException("Unable to classify SQL vote journal"));
		}
		// Retain the entire journal while any row cannot be safely reconstructed.
		if (!resolved) return false;
		// Cleanup failure must not turn a confirmed removed SQL owner into a live vote.
		for (Entry<String, OfflineBungeeVote> orphan : orphanedServerTwins) {
			try { if (!removeJsonServerVoteDurably(orphan.getKey(), orphan.getValue())) resolved = false; }
			catch (RuntimeException failure) { resolved = false; debug1(failure); }
		}
		for (Entry<String, OfflineBungeeVote> orphan : orphanedOnlineTwins) {
			try { if (!removeJsonOnlineVoteDurably(orphan.getKey(), orphan.getValue())) resolved = false; }
			catch (RuntimeException failure) { resolved = false; debug1(failure); }
		}
		return resolved;
	}

	private boolean sqlJournalStructureIsValid(com.google.gson.JsonObject document) {
		// Configurate discards explicit JSON null children. Inspect persisted structure
		// so those unresolved records cannot vanish from Velocity's recovery scan.
		for (String lane : new String[] {"VoteCache", "OnlineCache"}) {
			if (!document.has(lane)) continue;
			var owners = document.get(lane);
			if (!owners.isJsonObject()) return false;
			for (var owner : owners.getAsJsonObject().entrySet()) {
				if (!owner.getValue().isJsonObject()) return false;
				Collection<String> loadedKeys = lane.equals("VoteCache") ? jsonStorage.getServerVotes(owner.getKey())
						: jsonStorage.getOnlineVotes(owner.getKey());
				for (var row : owner.getValue().getAsJsonObject().entrySet()) {
					if (!row.getValue().isJsonObject()) return false;
					// A normalized-away binding is unresolved even when its raw object
					// survives structural parsing. Inspect every raw row before clearing.
					if (loadedKeys == null || !loadedKeys.contains(row.getKey())) return false;
					try {
						DataNode data = new GsonDataNode(row.getValue());
						validateSqlJournalIdentity(data);
						OfflineBungeeVote vote = decodeJsonVote(data);
						if (vote == null || !vote.isCachedVoteBatchValid()) return false;
					} catch (RuntimeException invalid) { return false; }
				}
			}
		}
		return true;
	}

	private DataNode persistedSqlJournalVote(com.google.gson.JsonObject document, String lane,
			String owner, String key) {
		// Classify raw values before an adapter can turn explicit null fields into absence.
		var data = document.getAsJsonObject(lane).getAsJsonObject(owner).get(key);
		return data == null ? null : new GsonDataNode(data);
	}

	private void validateSqlJournalIdentity(DataNode data) {
		if (data == null || !data.isObject()) throw new IllegalArgumentException("Invalid SQL vote journal row");
		if (VoteCacheDurability.isOpaqueRecoveryRow(data))
			throw new IllegalArgumentException("Opaque SQL vote journal row");
		// Old emergency rows without replay metadata retain their established optional fields.
		if (!data.has("CachedBatchNumber") && !data.has("CachedBatchSize")
				&& !data.has("CachedBatchSourceRowId")) return;
		for (String field : new String[] {"Name", "UUID", "Service", "Text"})
			if (!data.has(field) || !data.get(field).isPrimitive()
					|| !(data.get(field).asPrimitive() instanceof String))
				throw new IllegalArgumentException("Invalid SQL vote journal identity");
		if (!data.has("Real") || !(data.get("Real").asPrimitive() instanceof Boolean)
				|| !data.has("Time") || !(data.get("Time").asPrimitive() instanceof Number))
			throw new IllegalArgumentException("Invalid SQL vote journal identity");
		new java.math.BigDecimal(data.get("Time").asString()).longValueExact();
	}

	private boolean ensureEmergencyJournalMarker() {
		if (jsonStorage == null) {
			return false;
		}
		if (jsonStorage.hasEmergencyJournalMarker()) {
			return true;
		}
		try {
			if (useMySQL) {
				// During MySQL recovery, only trust post-mark emergency data by discarding
				// stale legacy JSON cache rows before the first durable marker write.
				jsonStorage.clearData();
				jsonStorage.saveDurably();
			}
			jsonStorage.markEmergencyJournalUsed();
			return true;
		} catch (IOException | RuntimeException failure) {
			debug1(failure);
			return false;
		}
	}

	private VoteTimeQueue decodeJsonTimedVote(String key, DataNode data) {
		if (data == null || !data.isObject()) return null;
		String name = data.has("Name") ? data.get("Name").asString() : "";
		String service = data.has("Service") ? data.get("Service").asString() : "";
		long time = data.has("Time") ? data.get("Time").asLong() : 0L;
		UUID voteId = readUuid(data, "VoteId");
		String uuid = data.has("UUID") ? data.get("UUID").asString() : "";
		boolean proxyBroadcastHandled = data.has("ProxyBroadcastHandled")
				&& data.get("ProxyBroadcastHandled").asBoolean();
		String forwardedServers = data.has("BroadcastForwardedServers")
				? data.get("BroadcastForwardedServers").asString() : "";
		String broadcastTargets = data.has("BroadcastTargets") ? data.get("BroadcastTargets").asString() : "";
		String totals = data.has("Totals") ? data.get("Totals").asString() : "";
		boolean processed = data.has("Processed") && data.get("Processed").asBoolean();
		boolean votePartyApplied = data.has("VotePartyApplied") && data.get("VotePartyApplied").asBoolean();
		boolean totalsApplied = data.has("TotalsApplied") && data.get("TotalsApplied").asBoolean();
		boolean multiProxyForwardingHandled = data.has("MultiProxyForwardingHandled")
				&& data.get("MultiProxyForwardingHandled").asBoolean();
		String httpBroadcastDeliveryIds = data.has("HttpBroadcastDeliveryIds")
				? data.get("HttpBroadcastDeliveryIds").asString() : "";
		VoteTimeQueue queuedVote = new VoteTimeQueue(voteId, name, service, time, proxyBroadcastHandled,
				VoteTimeQueue.decodeBroadcastForwardedServers(broadcastTargets),
				VoteTimeQueue.decodeBroadcastForwardedServers(forwardedServers), totals, processed,
				multiProxyForwardingHandled, uuid,
				VoteTimeQueue.decodeHttpBroadcastDeliveryIds(httpBroadcastDeliveryIds));
		queuedVote.setVotePartyApplied(votePartyApplied);
		queuedVote.setTotalsApplied(totalsApplied);
		queuedVote.setMultiProxyForwardingRequired(data.has("MultiProxyForwardingRequired")
				&& data.get("MultiProxyForwardingRequired").asBoolean());
		queuedVote.setMultiProxyCapabilityDiscoveryPending(data.has("MultiProxyCapabilityDiscoveryPending")
				&& data.get("MultiProxyCapabilityDiscoveryPending").asBoolean());
		queuedVote.setRealVote(!data.has("RealVote") || data.get("RealVote").asBoolean());
		if (data.has("WasOnlineKnown") && data.get("WasOnlineKnown").asBoolean()) {
			queuedVote.setWasOnline(data.get("WasOnline").asBoolean());
		}
		if (data.has("DelayValidationKnown") && data.get("DelayValidationKnown").asBoolean()) {
			queuedVote.setDelayValidated(data.has("DelayValidated") && data.get("DelayValidated").asBoolean());
		} else queuedVote.clearDelayValidation();
		queuedVote.setMultiProxyOrigin(data.has("MultiProxyOrigin")
				? data.get("MultiProxyOrigin").asString() : "");
		queuedVote.setMultiProxyCompletionPending(data.has("MultiProxyCompletionPending")
				&& data.get("MultiProxyCompletionPending").asBoolean());
		queuedVote.setMultiProxyRecipients(VoteTimeQueue.decodeBroadcastForwardedServers(
				data.has("MultiProxyRecipients") ? data.get("MultiProxyRecipients").asString() : ""));
		queuedVote.setMultiProxyAcknowledgedServers(VoteTimeQueue.decodeBroadcastForwardedServers(
				data.has("MultiProxyAcknowledgedServers")
						? data.get("MultiProxyAcknowledgedServers").asString() : ""));
		queuedVote.setMultiProxyLegacyPendingRecipients(VoteTimeQueue.decodeBroadcastForwardedServers(
				data.has("MultiProxyLegacyPendingRecipients")
						? data.get("MultiProxyLegacyPendingRecipients").asString() : ""));
		queuedVote.setTimedVoteCacheJsonKey(key);
		return queuedVote;
	}

	private OfflineBungeeVote decodeJsonVote(DataNode data) {
		if (data == null || !data.isObject()) {
			return null;
		}
		String name = data.has("Name") ? data.get("Name").asString() : "";
		String uuid = data.has("UUID") ? data.get("UUID").asString() : "";
		String service = data.has("Service") ? data.get("Service").asString() : "";
		long time = data.has("Time") ? data.get("Time").asLong() : 0L;
		boolean real = data.has("Real") && data.get("Real").asBoolean();
		String text = data.has("Text") ? data.get("Text").asString() : "";
		String voteId = readVoteId(data);
		boolean broadcastForwarded = data.has("BroadcastForwarded") && data.get("BroadcastForwarded").asBoolean();
		boolean proxyBroadcastHandled = data.has("ProxyBroadcastHandled")
				&& data.get("ProxyBroadcastHandled").asBoolean();
		String broadcastTargets = data.has("BroadcastTargets") ? data.get("BroadcastTargets").asString() : "";
		String broadcastForwardedServers = data.has("BroadcastForwardedServers")
				? data.get("BroadcastForwardedServers").asString() : "";
		String httpDeliveryIds = data.has("HttpDeliveryIds") ? data.get("HttpDeliveryIds").asString() : "";
		String httpBroadcastDeliveryIds = data.has("HttpBroadcastDeliveryIds")
				? data.get("HttpBroadcastDeliveryIds").asString() : "";
		boolean rewardDelivered = data.has("RewardDelivered") && data.get("RewardDelivered").asBoolean();
		boolean wasOnlineKnown = data.has("WasOnlineKnown") && data.get("WasOnlineKnown").asBoolean();
		OfflineBungeeVote vote = new OfflineBungeeVote(voteId, name, uuid, service, time, real, text, broadcastForwarded,
				proxyBroadcastHandled, VoteTimeQueue.decodeBroadcastForwardedServers(broadcastTargets),
				VoteTimeQueue.decodeBroadcastForwardedServers(broadcastForwardedServers), rewardDelivered,
				OfflineBungeeVote.decodeHttpDeliveryIds(httpDeliveryIds),
				OfflineBungeeVote.decodeHttpBroadcastDeliveryIds(httpBroadcastDeliveryIds));
		if (wasOnlineKnown) vote.setWasOnline(data.get("WasOnline").asBoolean());
		if (data.has("DelayValidationKnown") && data.get("DelayValidationKnown").asBoolean())
			vote.setDelayValidated(data.has("DelayValidated") && data.get("DelayValidated").asBoolean());
		else vote.clearDelayValidation();
		restoreCachedVoteBatch(vote, data);
		return vote;
	}

	private void restoreCachedVoteBatch(OfflineBungeeVote vote, DataNode data) {
		if (!data.has("CachedBatchNumber") && !data.has("CachedBatchSize")
				&& !data.has("CachedBatchSourceRowId")) return;
		try {
			int source = batchInteger(data, "CachedBatchSourceRowId");
			if (source > 0) {
				for (String field : new String[] {"Name", "UUID", "Service", "Text"})
					if (!data.has(field) || !data.get(field).isPrimitive()
							|| !(data.get(field).asPrimitive() instanceof String))
						throw new IllegalArgumentException("Missing cached replay identity");
				if (!data.has("Real") || !(data.get("Real").asPrimitive() instanceof Boolean)
						|| !data.has("Time") || !(data.get("Time").asPrimitive() instanceof Number))
					throw new IllegalArgumentException("Invalid cached replay identity");
				new java.math.BigDecimal(data.get("Time").asString()).longValueExact();
			}
			if (source < 0) throw new IllegalArgumentException("Invalid cached replay source");
			vote.setCachedBatchSourceRowId(source);
			int number = batchInteger(data, "CachedBatchNumber");
			int size = batchInteger(data, "CachedBatchSize");
			vote.setCachedVoteBatch(number, size);
			if (!vote.isCachedVoteBatchValid()) throw new IllegalArgumentException("Invalid cached replay metadata");
			vote.setCachedBatchDurable(vote.hasCachedVoteBatch());
		} catch (RuntimeException invalid) {
			// Preserve the row for recovery, but make it ineligible for replay.
			vote.setCachedVoteBatch(-1, -1);
			debug1(new IllegalStateException("Invalid cached replay metadata"));
		}
	}

	private int batchInteger(DataNode data, String field) {
		if (!data.has(field) || !data.get(field).isPrimitive()
				|| !(data.get(field).asPrimitive() instanceof Number))
			throw new IllegalArgumentException("Missing or invalid cached replay field");
		return new java.math.BigDecimal(data.get(field).asString()).intValueExact();
	}

	/** Shared cache data must not become local authority through an emergency-file copy. */
	private static String withoutSharedAdmissionAuthority(String stored) {
		String inner = stored;
		List<String> forwardedFlags = new ArrayList<>();
		while (inner != null) {
			String[] decoded = VotingPluginProxy.decodeForwardedQueueTotals(inner);
			// Every supported wrapper decodes to strictly fewer bytes/characters.
			// Invalid/plain values remain unchanged, matching replay's decoder.
			if (decoded[1].length() >= inner.length()) break;
			forwardedFlags.add(decoded[0]);
			inner = decoded[1];
		}
		VoteTotalsSnapshot totals = VoteTotalsSnapshot.parseStorage(inner);
		if (!totals.isLocalProxyOrigin()) return stored;
		totals.setLocalProxyOrigin(false);
		String cleared = VoteOccurrenceMetadata.preserve(inner, totals.toStorageString());
		// Preserve every legacy real/test-vote classification, including nested
		// wrappers that may otherwise be unwrapped across successive retries.
		for (int i = forwardedFlags.size() - 1; i >= 0; i--) {
			cleared = "\u0000VP-FWD:" + (Boolean.parseBoolean(forwardedFlags.get(i)) ? "1:" : "0:")
					+ java.util.Base64.getUrlEncoder().withoutPadding()
							.encodeToString(cleared.getBytes(StandardCharsets.UTF_8));
		}
		return cleared;
	}

	private final boolean useMySQL;

	/** Immutable storage boundary used by proxy-only delivery authorization. */
	public boolean usesMySQLStorage() {
		return useMySQL;
	}
	private ProxyVoteCacheTable voteCacheTable;
	private ProxyTimedVoteCacheTable timedVoteCacheTable;
	private ProxyOnlineVoteCacheTable onlineVoteCacheTable;

	private IVoteCache jsonStorage;

	/**
	 * Logs an info message.
	 * @param msg the message to log
	 */
	public abstract void logInfo1(String msg);

	/**
	 * Logs a severe message.
	 * @param msg the message to log
	 */
	public abstract void logSevere1(String msg);

	/**
	 * Logs a debug exception.
	 * @param e the exception to log
	 */
	public abstract void debug1(Exception e);

	/**
	 * Logs a debug throwable.
	 * @param e the throwable to log
	 */
	public abstract void debug1(Throwable e);

	/**
	 * Logs a debug message.
	 * @param msg the message to log
	 */
	public abstract void debug1(String msg);

	/**
	 * Constructs a new vote cache handler.
	 * @param mysqlConfig MySQL configuration
	 * @param useMySQL whether to use MySQL
	 * @param useExistingConnection whether to use an existing connection
	 * @param mysql existing MySQL connection
	 * @param debug whether debug mode is enabled
	 * @param jsonStorage JSON storage implementation
	 */
	public VoteCacheHandler(MysqlConfig mysqlConfig, boolean useMySQL, boolean useExistingConnection, MySQL mysql,
			boolean debug, IVoteCache jsonStorage) {
		this.useMySQL = useMySQL;
		// Keep the JSON store available as a durable emergency journal even when
		// MySQL is the primary cache backend.
		this.jsonStorage = jsonStorage;

		if (useMySQL) {
			if (useExistingConnection) {
				voteCacheTable = new ProxyVoteCacheTable(mysql, mysqlConfig.getTablePrefix(), debug) {
					@Override
					public void logSevere(String string) {
						logSevere1(string);
					}

					@Override
					public void logInfo(String string) {
						logInfo1(string);
					}

					@Override
					public void debug(Throwable t) {
						if (debug)
							debug1(t);
					}

					@Override
					public void debug(String text) {
						debug1(text);
					}
				};

				timedVoteCacheTable = new ProxyTimedVoteCacheTable(mysql, mysqlConfig.getTablePrefix(), debug) {
					@Override
					public void logSevere(String string) {
						logSevere1(string);
					}

					@Override
					public void logInfo(String string) {
						logInfo1(string);
					}

					@Override
					public void debug(Throwable t) {
						if (debug)
							debug1(t);
					}

					@Override
					public void debug(String text) {
						debug1(text);
					}
				};

				onlineVoteCacheTable = new ProxyOnlineVoteCacheTable(mysql, mysqlConfig.getTablePrefix(), debug) {
					@Override
					public void logSevere(String string) {
						logSevere1(string);
					}

					@Override
					public void logInfo(String string) {
						logInfo1(string);
					}

					@Override
					public void debug(Throwable t) {
						if (debug)
							debug1(t);
					}

					@Override
					public void debug(String text) {
						debug1(text);
					}
				};
			} else {
				voteCacheTable = new ProxyVoteCacheTable(mysqlConfig, debug) {
					@Override
					public void logSevere(String string) {
						logSevere1(string);
					}

					@Override
					public void logInfo(String string) {
						logInfo1(string);
					}

					@Override
					public void debug(Throwable t) {
						if (debug)
							debug1(t);
					}

					@Override
					public void debug(String text) {
						debug1(text);
					}
				};

				timedVoteCacheTable = new ProxyTimedVoteCacheTable(voteCacheTable.getMysql(),
						mysqlConfig.getTablePrefix(), debug) {
					@Override
					public void logSevere(String string) {
						logSevere1(string);
					}

					@Override
					public void logInfo(String string) {
						logInfo1(string);
					}

					@Override
					public void debug(Throwable t) {
						if (debug)
							debug1(t);
					}

					@Override
					public void debug(String text) {
						debug1(text);
					}
				};

				onlineVoteCacheTable = new ProxyOnlineVoteCacheTable(voteCacheTable.getMysql(),
						mysqlConfig.getTablePrefix(), debug) {
					@Override
					public void logSevere(String string) {
						logSevere1(string);
					}

					@Override
					public void logInfo(String string) {
						logInfo1(string);
					}

					@Override
					public void debug(Throwable t) {
						if (debug)
							debug1(t);
					}

					@Override
					public void debug(String text) {
						debug1(text);
					}
				};
			}
		}
	}

	/** A reload must preserve the signing authority of retained votes in every cache lane. */
	public synchronized boolean hasPendingOriginVotes() {
		return !timeChangeQueue.isEmpty() || cachedVotes.values().stream().anyMatch(rows -> !rows.isEmpty())
				|| cachedOnlineVotes.values().stream().anyMatch(rows -> !rows.isEmpty());
	}

	/**
	 * Gets all servers with cached votes.
	 * @return array of server names
	 */
	public String[] getCachedVotesServers() {
		return cachedVotes.keySet().toArray(new String[0]);
	}

	/**
	 * Removes specific votes from a server cache.
	 * @param server the server name
	 * @param removed list of votes to remove
	 */
	public synchronized void removeServerVotes(String server, ArrayList<OfflineBungeeVote> removed) {
		for (OfflineBungeeVote vote : new ArrayList<>(removed)) {
			boolean mysqlRemoved = !useMySQL
					|| vote.getServerVoteCacheRowId() <= 0 && vote.getCachedBatchSourceRowId() > 0
					|| voteCacheTable.tryRemoveVote(vote, server);
            if (!mysqlRemoved) continue;
            if (useMySQL && vote.getServerVoteCacheRowId() > 0) retireServerReplayOwner(server, vote);
			boolean jsonRemoved = jsonStorage == null;
			if (jsonStorage != null && !jsonStorageQuarantined
					&& (!useMySQL || vote.getServerVoteCacheRowId() <= 0
							|| vote.getServerVoteCacheJsonKey() != null)) {
				jsonRemoved = removeJsonServerVoteDurably(server, vote);
			} else if (jsonStorage != null && !jsonStorageQuarantined) {
				// An unpaired SQL row has no exact JSON identity. Equal legacy fields do
				// not prove that a JSON row is its emergency twin.
				jsonRemoved = true;
			}
			boolean removedDurably = mysqlRemoved && jsonRemoved;
			if (!removedDurably) continue;
            retireServerReplayOwner(server, vote);
		}
	}

    private void retireServerReplayOwner(String server, OfflineBungeeVote removedVote) {
        ArrayList<OfflineBungeeVote> votes = cachedVotes.get(server);
        if (votes == null) return;
        votes.removeIf(vote -> sameVoteIdentity(vote, removedVote));
        if (votes.isEmpty()) cachedVotes.remove(server);
    }

	protected boolean removeJsonServerVoteDurably(String server, OfflineBungeeVote vote) {
		if (jsonStorage == null || jsonStorageQuarantined) return false;
		synchronized (jsonStorage) { return removeJsonServerVoteDurablyLocked(server, vote); }
	}

	private boolean removeJsonServerVoteDurablyLocked(String server, OfflineBungeeVote vote) {
		jsonStorage.removeVote(server, vote);
		try {
			return VoteCacheDurability.saveAndVerifyRemoval(jsonStorage,
					() -> !containsStoredServerVote(server, vote));
		} catch (VoteCacheDurability.ReloadFailedException failure) {
			jsonStorageQuarantined = true;
			debug1(failure);
			return false;
		}
	}

	/** Returns whether this vote has an exact server-cache JSON emergency twin. */
	private boolean hasJsonServerVote(OfflineBungeeVote vote, String server) {
		if (jsonStorage == null) return false;
		if (jsonStorageQuarantined) return true;
		try {
			Collection<String> keys = jsonStorage.getServerVotes(server);
			if (keys == null) return false;
			for (String key : keys) {
				DataNode data = jsonStorage.getServerVotes(server, key);
				if (data != null && data.isObject() && matchesStoredServerVote(key, data, vote)) return true;
			}
			return false;
		} catch (RuntimeException failure) {
			debug1(failure);
			return true;
		}
	}

	private boolean containsStoredServerVote(String server, OfflineBungeeVote expected) {
		Collection<String> keys = jsonStorage.getServerVotes(server);
		if (keys == null) return false;
		for (String key : keys) {
			DataNode data = jsonStorage.getServerVotes(server, key);
			if (data != null && matchesStoredServerVote(key, data, expected)) return true;
		}
		return false;
	}

	/**
	 * Removes specific votes from the online vote cache.
	 * @param removed list of votes to remove
	 */
	public void removeOnlineVotes(ArrayList<OfflineBungeeVote> removed) {
		for (OfflineBungeeVote vote : new ArrayList<>(removed)) {
			tryRemoveOnlineVote(vote.getUuid(), vote);
		}
	}

}
