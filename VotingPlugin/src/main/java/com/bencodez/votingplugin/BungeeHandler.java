package com.bencodez.votingplugin;

import com.bencodez.votingplugin.backendproxy.BackendOrderedVoteOverflowQueue;
import com.bencodez.votingplugin.backendproxy.BackendProxyHandler;
import com.bencodez.votingplugin.backendproxy.cache.ProcessedVoteCache;

/**
 * Compatibility name for integrations compiled against VotingPlugin 7.1.1.
 *
 * @deprecated Use {@link BackendProxyHandler} and
 *             {@link VotingPluginMain#getBackendProxyHandler()} instead.
 */
@Deprecated(since = "7.2")
public class BungeeHandler extends BackendProxyHandler {

	public BungeeHandler(VotingPluginMain plugin) {
		super(plugin);
	}

	BungeeHandler(VotingPluginMain plugin, ProcessedVoteCache cache, BackendOrderedVoteOverflowQueue overflow) {
		super(plugin, cache, overflow);
	}
}
