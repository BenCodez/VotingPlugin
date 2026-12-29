package com.bencodez.simpleapi.servercomm.http;

import java.io.IOException;
import java.nio.file.Path;
import java.util.List;
import java.util.UUID;

import com.bencodez.votingplugin.backendproxy.cache.ProcessedVoteCache;
import com.bencodez.votingplugin.proxy.VotingPluginWire;

/**
 * Shaded with SimpleAPI to use its package-private journal, validation and writer lock.
 * A RUNNING callback normally has an unknown outcome. Only a deterministic release
 * for an already durable vote can be redelivered safely. Its handler idempotently
 * writes a tombstone and repeats the application acknowledgment.
 */
public final class VotingPluginReceiptRecovery {
	private VotingPluginReceiptRecovery() { }

	public static void recover(Path directory, String server, ProcessedVoteCache receipts) throws IOException {
		var journal = new HttpInboundDeliveryStore(directory);
		try {
			var entries = journal.snapshot();
			if (!entries.containsValue(HttpInboundDeliveryStore.State.RUNNING)) return;
			var channels = List.of(VotingPluginWire.SUB_VOTE, VotingPluginWire.SUB_VOTE_ONLINE,
					VotingPluginWire.SUB_VOTE_DELAY_REJECTED);
			for (UUID vote : receipts.receiptReleaseEvidence()) {
				for (String channel : channels) {
					String id = VotingPluginWire.reliableHttpDeliveryId("release", server, vote, channel);
					if (entries.get(id) == HttpInboundDeliveryStore.State.RUNNING) {
						// The proxy still owns the original delivery. No synthetic ACK:
						// require normal authenticated redelivery and callback completion.
						journal.remove(id);
					}
				}
			}
		} finally {
			journal.seal();
		}
	}
}
