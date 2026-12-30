package com.bencodez.simpleapi.servercomm.http;

import java.io.IOException;
import java.nio.file.Path;
import java.util.List;
import java.util.UUID;

import com.bencodez.votingplugin.backendproxy.cache.ProcessedVoteCache;
import com.bencodez.votingplugin.proxy.VotingPluginWire;

/**
 * Shaded with SimpleAPI to use its package-private journal, validation and writer lock.
 * A RUNNING callback normally has an unknown outcome. Two cases are proven by the vote's
 * durable receipt. A release can be redelivered: its handler idempotently writes a
 * tombstone and repeats the application acknowledgment. A vote was already counted: it is
 * completed here, so the redelivery is acknowledged without running the callback.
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
					String counted = VotingPluginWire.reliableHttpDeliveryId("vote", server, vote, channel);
					if (entries.get(counted) == HttpInboundDeliveryStore.State.RUNNING
							&& receipts.hasDurableReceipt(vote)) journal.markCompleted(counted);
				}
			}
		} finally {
			journal.seal();
		}
	}
}
