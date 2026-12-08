package com.bencodez.votingplugin.timequeue;

import java.nio.charset.StandardCharsets;
import java.util.Base64;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.LinkedHashMap;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.UUID;

import lombok.Getter;
import lombok.Setter;

/**
 * Represents a vote delayed while a proxy time change is active.
 */
public class VoteTimeQueue {
	private static final String MULTI_PROXY_RETIRED_PREFIX = "retired:";
	private static final String DELAY_REJECTION_KEY =
			com.bencodez.votingplugin.proxy.VotingPluginWire.REWARD_QUEUE_METADATA_PREFIX + "delay-rejected";
	@Getter
	@Setter
	private String name;
	@Getter
	@Setter
	private String service;
	@Getter
	@Setter
	private long time;
	@Getter
	@Setter
	private UUID voteId;
	/** Local Bukkit receipt identity; never used as a proxy transport vote ID. */
	@Getter
	@Setter
	private UUID localOccurrenceId;
	/** SQL primary key for a legacy timed-cache row, or {@code -1} when not SQL-backed. */
	@Getter
	@Setter
	private int timedVoteCacheRowId = -1;
	/** Stable key of a JSON timed-cache entry, or {@code null} when not JSON-backed. */
	@Getter
	@Setter
	private String timedVoteCacheJsonKey;
	@Getter
	@Setter
	private String uuid;
	@Getter
	@Setter
	private boolean proxyBroadcastHandled;
	@Getter
	@Setter
	private String totals;

	public long getCanonicalOccurrenceTime() {
		Long original = com.bencodez.votingplugin.proxy.VoteOccurrenceMetadata.read(totals);
		return original == null ? 0L : original;
	}

	public void setCanonicalOccurrenceTime(long time) {
		totals = com.bencodez.votingplugin.proxy.VoteOccurrenceMetadata.store(totals, time);
	}

	public void setTotals(String updated) {
		totals = com.bencodez.votingplugin.proxy.VoteOccurrenceMetadata.preserve(totals, updated);
	}
	@Getter
	@Setter
	private boolean processed;
	/** Whether VoteParty was already advanced before this vote entered durable recovery. */
	@Getter
	@Setter
	private boolean votePartyApplied;
	/** Whether totals/points were already written before this vote entered durable recovery. */
	@Getter
	@Setter
	private boolean totalsApplied;
	/** Whether multi-proxy forwarding was durably handled for this queued vote. */
	@Getter
	@Setter
	private boolean multiProxyForwardingHandled;
	/** True when this row is a durable multi-proxy delivery outbox. */
	@Getter
	@Setter
	private boolean multiProxyForwardingRequired;
	/**
	 * The forwarding intent is durable, but peer capability discovery has not
	 * finished yet. This is deliberately distinct from an ACK outbox with an
	 * empty recipient set: recovery must classify the configured peers before it
	 * can choose either the durable or legacy route.
	 */
	@Getter
	@Setter
	private boolean multiProxyCapabilityDiscoveryPending;
	/** Original vote type; legacy rows default to a real vote. */
	@Getter
	@Setter
	private boolean realVote = true;
	/** Player online state sampled when the proxy first accepted this vote. */
	@Getter
	private boolean wasOnline;
	/** Whether the vote-time online state is known; legacy rows remain unknown. */
	@Getter
	private boolean wasOnlineKnown;
	/** Whether the primary proxy already authorized this occurrence's delay. */
	@Getter
	private boolean delayValidated;
	/** Whether delay validation was carried by the originating proxy. */
	@Getter
	private boolean delayValidationKnown;
	private boolean legacyQueueClassification;
	/** Sender identity used to route acknowledgement envelopes. */
	@Getter
	@Setter
	private String multiProxyOrigin = "";
	/** Receiver completion is durable in this row but still needs a completion tombstone/ACK. */
	@Getter
	@Setter
	private boolean multiProxyCompletionPending;
	@Getter
	@Setter
	private boolean deliveryStateDirty;
	@Getter
	private Set<String> broadcastTargets;
	@Getter
	private Set<String> broadcastForwardedServers;
	/** Configured recipient proxy names for the durable multi-proxy outbox. */
	@Getter
	private Set<String> multiProxyRecipients;
	/** Recipients whose durable completion acknowledgement was received. */
	@Getter
	private Set<String> multiProxyAcknowledgedServers;
	/** Legacy peers whose one-way copy has not yet been accepted by the transport. */
	@Getter
	private Set<String> multiProxyLegacyPendingRecipients;
	/** Stable HTTP standalone-broadcast delivery IDs by target server. */
	private final Map<String, String> httpBroadcastDeliveryIds;

	/**
	 * Creates a legacy-compatible queued vote without an identifier.
	 *
	 * @param name player name
	 * @param service service site
	 * @param time vote timestamp
	 */
	public VoteTimeQueue(String name, String service, long time) {
		this(null, name, service, time, false, Collections.emptySet(), Collections.emptySet(), "", false, "");
	}

	/**
	 * Creates a queued vote with its original identifier.
	 *
	 * @param voteId unique vote identifier
	 * @param name player name
	 * @param service service site
	 * @param time vote timestamp
	 */
	public VoteTimeQueue(UUID voteId, String name, String service, long time) {
		this(voteId, name, service, time, false, Collections.emptySet(), Collections.emptySet(), "", false, "");
	}

	/**
	 * Creates a queued vote with standalone proxy broadcast delivery state.
	 *
	 * @param voteId unique vote identifier
	 * @param name player name
	 * @param service service site
	 * @param time vote timestamp
	 * @param proxyBroadcastHandled whether standalone forwarding was handled before queueing
	 * @param broadcastForwardedServers backend servers that received the standalone broadcast
	 */
	public VoteTimeQueue(UUID voteId, String name, String service, long time, boolean proxyBroadcastHandled,
			Set<String> broadcastForwardedServers) {
		this(voteId, name, service, time, proxyBroadcastHandled, Collections.emptySet(), broadcastForwardedServers, "",
				false, "");
	}

	/**
	 * Returns the durable identity of a legacy timed-cache entry. It distinguishes
	 * rows that have the same historical vote fields before they receive a vote ID.
	 */
	public String getTimedVoteCachePersistenceIdentity() {
		if (timedVoteCacheRowId > 0) return "sql:" + timedVoteCacheRowId;
		if (timedVoteCacheJsonKey != null && !timedVoteCacheJsonKey.isEmpty()) {
			return "json:" + timedVoteCacheJsonKey;
		}
		return "";
	}

	/** Creates the deterministic ID used when a legacy timed-cache entry has none. */
	public UUID legacyTimedVoteId() {
		String identity = "legacy-timed-vote\u0000" + uuid + "\u0000" + name + "\u0000" + service + "\u0000"
				+ time + "\u0000" + getTimedVoteCachePersistenceIdentity();
		return UUID.nameUUIDFromBytes(identity.getBytes(StandardCharsets.UTF_8));
	}

	/**
	 * Creates a queued vote with the original proxy broadcast routing state.
	 *
	 * @param voteId unique vote identifier
	 * @param name player name
	 * @param service service site
	 * @param time vote timestamp
	 * @param proxyBroadcastHandled whether standalone forwarding was handled before queueing
	 * @param broadcastTargets original backend broadcast targets
	 * @param broadcastForwardedServers backend servers that received the standalone broadcast
	 */
	public VoteTimeQueue(UUID voteId, String name, String service, long time, boolean proxyBroadcastHandled,
			Set<String> broadcastTargets, Set<String> broadcastForwardedServers) {
		this(voteId, name, service, time, proxyBroadcastHandled, broadcastTargets, broadcastForwardedServers, "",
				false, "");
	}

	/**
	 * Creates a queued vote with all durable replay state.
	 *
	 * @param voteId unique vote identifier
	 * @param name player name
	 * @param service service site
	 * @param time vote timestamp
	 * @param proxyBroadcastHandled whether standalone forwarding was handled before queueing
	 * @param broadcastTargets original backend broadcast targets
	 * @param broadcastForwardedServers backend servers that received the standalone broadcast
	 * @param totals incoming multi-proxy totals snapshot
	 * @param processed whether normal replay processing completed
	 */
	public VoteTimeQueue(UUID voteId, String name, String service, long time, boolean proxyBroadcastHandled,
			Set<String> broadcastTargets, Set<String> broadcastForwardedServers, String totals, boolean processed) {
		this(voteId, name, service, time, proxyBroadcastHandled, broadcastTargets, broadcastForwardedServers, totals,
				processed, "");
	}

	public VoteTimeQueue(UUID voteId, String name, String service, long time, boolean proxyBroadcastHandled,
			Set<String> broadcastTargets, Set<String> broadcastForwardedServers, String totals, boolean processed,
			String uuid) {
		this(voteId, name, service, time, proxyBroadcastHandled, broadcastTargets, broadcastForwardedServers, totals,
				processed, uuid, Collections.emptyMap());
	}

	/** Creates a queued vote with persisted HTTP standalone-broadcast IDs. */
	public VoteTimeQueue(UUID voteId, String name, String service, long time, boolean proxyBroadcastHandled,
			Set<String> broadcastTargets, Set<String> broadcastForwardedServers, String totals, boolean processed,
			String uuid, Map<String, String> httpBroadcastDeliveryIds) {
		this(voteId, name, service, time, proxyBroadcastHandled, broadcastTargets, broadcastForwardedServers, totals,
				processed, false, uuid, httpBroadcastDeliveryIds);
	}

	/**
	 * Creates a queued vote with all durable delivery fences.
	 *
	 * @param multiProxyForwardingHandled whether multi-proxy forwarding already completed
	 */
	public VoteTimeQueue(UUID voteId, String name, String service, long time, boolean proxyBroadcastHandled,
			Set<String> broadcastTargets, Set<String> broadcastForwardedServers, String totals, boolean processed,
			boolean multiProxyForwardingHandled, String uuid, Map<String, String> httpBroadcastDeliveryIds) {
		this.voteId = voteId;
		this.uuid = uuid == null ? "" : uuid;
		this.name = name;
		this.service = service;
		this.time = time;
		this.proxyBroadcastHandled = proxyBroadcastHandled;
		this.totals = totals == null ? "" : totals;
		this.processed = processed;
		this.multiProxyForwardingHandled = multiProxyForwardingHandled;
		this.broadcastTargets = new LinkedHashSet<>();
		if (broadcastTargets != null) {
			this.broadcastTargets.addAll(broadcastTargets);
		}
		this.broadcastForwardedServers = new LinkedHashSet<>();
		if (broadcastForwardedServers != null) {
			this.broadcastForwardedServers.addAll(broadcastForwardedServers);
		}
		this.multiProxyRecipients = new LinkedHashSet<>();
		this.multiProxyAcknowledgedServers = new LinkedHashSet<>();
		this.multiProxyLegacyPendingRecipients = new LinkedHashSet<>();
		this.httpBroadcastDeliveryIds = new LinkedHashMap<>();
		if (httpBroadcastDeliveryIds != null) {
			httpBroadcastDeliveryIds.forEach(this::setHttpBroadcastDeliveryId);
		}
	}

	/** Stores the sampled vote-time online state for durable replay. */
	public void setWasOnline(boolean wasOnline) {
		this.wasOnline = wasOnline;
		this.wasOnlineKnown = true;
	}

	/** A rejected occurrence owns only its notification, never vote totals or rewards. */
	public boolean isDelayRejected() {
		return voteId != null && voteId.toString().equals(getHttpBroadcastDeliveryId(DELAY_REJECTION_KEY));
	}

	/** Stores the stable rejection decision in the existing durable queue metadata. */
	public void markDelayRejected() {
		if (voteId == null) throw new IllegalStateException("Delay rejection requires a stable vote ID");
		setHttpBroadcastDeliveryId(DELAY_REJECTION_KEY, voteId.toString());
		clearRejectedBroadcastIds();
		deliveryStateDirty = true;
	}

	/** Removes only ordinary broadcast work from a notification-only row. */
	public boolean clearRejectedBroadcastIds() {
		return isDelayRejected() && httpBroadcastDeliveryIds.keySet().removeIf(key -> !key.startsWith(
				com.bencodez.votingplugin.proxy.VotingPluginWire.REWARD_QUEUE_METADATA_PREFIX));
	}

	/** Stores an authoritative upstream delay-validation decision. */
	public void setDelayValidated(boolean delayValidated) {
		this.delayValidated = delayValidated;
		this.delayValidationKnown = true;
		this.legacyQueueClassification = false;
	}

	/** Restores a row written before queue classification was persisted. */
	public void clearDelayValidation() {
		this.delayValidated = false;
		this.delayValidationKnown = false;
		this.legacyQueueClassification = true;
	}

	public boolean isQueueClassificationKnown() {
		return !legacyQueueClassification;
	}

	/** Configures the durable acknowledgement fence before the first send. */
	public void requireMultiProxyAcknowledgements(String origin, Set<String> recipients) {
		multiProxyForwardingRequired = true;
		multiProxyOrigin = origin == null ? "" : origin;
		multiProxyRecipients.clear();
		if (recipients != null) {
			for (String recipient : recipients) {
				if (recipient != null && !recipient.isBlank()) {
					multiProxyRecipients.add(recipient.toLowerCase(Locale.ROOT));
				}
			}
		}
	}

	/** Adds an acknowledgement only for a configured recipient. */
	public boolean acknowledgeMultiProxyRecipient(String recipient) {
		if (recipient == null || recipient.isBlank()) return false;
		String normalized = recipient.toLowerCase(Locale.ROOT);
		if (!multiProxyRecipients.contains(normalized)) return false;
		return multiProxyAcknowledgedServers.add(normalized);
	}

	/** Returns whether every intended receiver durably acknowledged the vote. */
	public boolean hasCompletedMultiProxyAcknowledgements() {
		return multiProxyForwardingRequired && !multiProxyRecipients.isEmpty()
				&& multiProxyAcknowledgedServers.containsAll(multiProxyRecipients);
	}

	/** Records that a receiver durably removed its completion fence. */
	public boolean acknowledgeMultiProxyRetirement(String recipient) {
		if (recipient == null || recipient.isBlank()) return false;
		String normalized = recipient.toLowerCase(Locale.ROOT);
		if (!multiProxyRecipients.contains(normalized)) return false;
		return multiProxyAcknowledgedServers.add(MULTI_PROXY_RETIRED_PREFIX + normalized);
	}

	/** Returns whether every receiver acknowledged completion-fence retirement. */
	public boolean hasCompletedMultiProxyRetirements() {
		if (!hasCompletedMultiProxyAcknowledgements()) return false;
		for (String recipient : multiProxyRecipients) {
			if (!multiProxyAcknowledgedServers.contains(MULTI_PROXY_RETIRED_PREFIX + recipient)) return false;
		}
		return true;
	}

	/** Returns receivers that still need an idempotent retirement request. */
	public Set<String> getPendingMultiProxyRetirements() {
		Set<String> pending = new LinkedHashSet<>();
		for (String recipient : multiProxyRecipients) {
			if (!multiProxyAcknowledgedServers.contains(MULTI_PROXY_RETIRED_PREFIX + recipient)) pending.add(recipient);
		}
		return pending;
	}

	public String encodeMultiProxyRecipients() {
		return encodeBroadcastServers(multiProxyRecipients);
	}

	public String encodeMultiProxyLegacyPendingRecipients() {
		return encodeBroadcastServers(multiProxyLegacyPendingRecipients);
	}

	public String encodeMultiProxyAcknowledgedServers() {
		return encodeBroadcastServers(multiProxyAcknowledgedServers);
	}

	public void setMultiProxyRecipients(Set<String> recipients) {
		multiProxyRecipients.clear();
		if (recipients != null) {
			for (String recipient : recipients) {
				if (recipient != null && !recipient.isBlank()) {
					multiProxyRecipients.add(recipient.toLowerCase(Locale.ROOT));
				}
			}
		}
	}

	public void setMultiProxyLegacyPendingRecipients(Set<String> recipients) {
		multiProxyLegacyPendingRecipients.clear();
		if (recipients != null) {
			for (String recipient : recipients) {
				if (recipient != null && !recipient.isBlank()) multiProxyLegacyPendingRecipients.add(recipient);
			}
		}
	}

	public void setMultiProxyAcknowledgedServers(Set<String> recipients) {
		multiProxyAcknowledgedServers.clear();
		if (recipients != null) {
			for (String recipient : recipients) {
				if (recipient != null && !recipient.isBlank()) {
					multiProxyAcknowledgedServers.add(recipient.toLowerCase(Locale.ROOT));
				}
			}
		}
	}

	public String getHttpBroadcastDeliveryId(String server) {
		return server == null ? null : httpBroadcastDeliveryIds.get(server.toLowerCase(Locale.ROOT));
	}

	public void setHttpBroadcastDeliveryId(String server, String deliveryId) {
		if (server == null || server.isBlank()) return;
		String key = server.toLowerCase(Locale.ROOT);
		if (deliveryId == null || deliveryId.isBlank()) httpBroadcastDeliveryIds.remove(key);
		else httpBroadcastDeliveryIds.put(key, deliveryId);
	}

	public Map<String, String> getHttpBroadcastDeliveryIds() {
		return new LinkedHashMap<>(httpBroadcastDeliveryIds);
	}

	/** Returns whether any standalone HTTP broadcast still has to be delivered. */
	public boolean hasPendingHttpBroadcastDeliveryIds() {
		return httpBroadcastDeliveryIds.keySet().stream().anyMatch(key -> !key.startsWith(
				com.bencodez.votingplugin.proxy.VotingPluginWire.REWARD_QUEUE_METADATA_PREFIX));
	}

	public String encodeHttpBroadcastDeliveryIds() {
		StringBuilder encoded = new StringBuilder();
		for (Map.Entry<String, String> entry : httpBroadcastDeliveryIds.entrySet()) {
			if (encoded.length() > 0) encoded.append('.');
			encoded.append(Base64.getUrlEncoder().withoutPadding()
					.encodeToString(entry.getKey().getBytes(StandardCharsets.UTF_8)));
			encoded.append('~');
			encoded.append(Base64.getUrlEncoder().withoutPadding()
					.encodeToString(entry.getValue().getBytes(StandardCharsets.UTF_8)));
		}
		return encoded.toString();
	}

	public static Map<String, String> decodeHttpBroadcastDeliveryIds(String encoded) {
		Map<String, String> decoded = new LinkedHashMap<>();
		if (encoded == null || encoded.isBlank()) return decoded;
		for (String entry : encoded.split("\\.", -1)) {
			int separator = entry.indexOf('~');
			if (separator <= 0 || separator == entry.length() - 1) continue;
			try {
				String server = new String(Base64.getUrlDecoder().decode(entry.substring(0, separator)),
						StandardCharsets.UTF_8);
				String deliveryId = new String(Base64.getUrlDecoder().decode(entry.substring(separator + 1)),
						StandardCharsets.UTF_8);
				if (!server.isBlank() && deliveryId.matches("[0-9a-fA-F-]{36}")) {
					decoded.put(server.toLowerCase(Locale.ROOT), deliveryId);
				}
			} catch (IllegalArgumentException ignored) {
				// Ignore corrupt optional delivery state and retain the queued vote.
			}
		}
		return decoded;
	}

	/**
	 * Encodes original broadcast targets for JSON and SQL cache storage.
	 *
	 * @return encoded target set
	 */
	public String encodeBroadcastTargets() {
		return encodeBroadcastServers(broadcastTargets);
	}

	/**
	 * Encodes forwarded server names for JSON and SQL cache storage.
	 *
	 * @return encoded server set
	 */
	public String encodeBroadcastForwardedServers() {
		return encodeBroadcastServers(broadcastForwardedServers);
	}

	/**
	 * Encodes backend server names for cache storage.
	 *
	 * @param servers server names to encode
	 * @return encoded server set
	 */
	public static String encodeBroadcastServers(Set<String> servers) {
		Base64.Encoder encoder = Base64.getUrlEncoder().withoutPadding();
		StringBuilder encoded = new StringBuilder();
		if (servers == null) {
			return "";
		}
		for (String server : servers) {
			if (server == null || server.isEmpty()) {
				continue;
			}
			if (encoded.length() > 0) {
				encoded.append(',');
			}
			encoded.append(encoder.encodeToString(server.getBytes(StandardCharsets.UTF_8)));
		}
		return encoded.toString();
	}

	/**
	 * Decodes forwarded server names from JSON or SQL cache storage.
	 *
	 * @param encoded encoded server set
	 * @return decoded server names
	 */
	public static Set<String> decodeBroadcastForwardedServers(String encoded) {
		Set<String> servers = new LinkedHashSet<>();
		if (encoded == null || encoded.isEmpty()) {
			return servers;
		}
		Base64.Decoder decoder = Base64.getUrlDecoder();
		for (String value : encoded.split(",")) {
			try {
				servers.add(new String(decoder.decode(value), StandardCharsets.UTF_8));
			} catch (IllegalArgumentException ignored) {
				// Ignore malformed cache entries and keep the broadcast pending.
			}
		}
		return servers;
	}
}
