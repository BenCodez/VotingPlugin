package com.bencodez.votingplugin.votelog.listeners;

import java.util.concurrent.RejectedExecutionException;

import org.bukkit.event.EventHandler;
import org.bukkit.event.EventPriority;
import org.bukkit.event.Listener;

import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.events.VoteShopPurchaseEvent;
import com.bencodez.votingplugin.votelog.VoteLogMysqlTable;

public class VoteShopPurchaseLoggerListener implements Listener {

	private final VotingPluginMain plugin;

	public VoteShopPurchaseLoggerListener(VotingPluginMain plugin) {
		this.plugin = plugin;
	}

	@EventHandler(priority = EventPriority.MONITOR, ignoreCancelled = true)
	public void onVoteShopPurchase(VoteShopPurchaseEvent event) {
		if (!plugin.isEnabled()) {
			return;
		}

		if (!plugin.getConfigFile().isVoteLoggingEnabled()) {
			return;
		}

		VoteLogMysqlTable table = plugin.getVoteLogMysqlTable();
		if (table == null) {
			return;
		}
		// The event is on the server thread, which must not wait for the database.
		long time = System.currentTimeMillis();
		try {
			plugin.getTimer().execute(() -> table.logVoteShopPurchase(event.getPlayerUuid().toString(),
					event.getPlayerName(), time, event.getIdentifier(), event.getCost()));
		} catch (RejectedExecutionException stopping) {
			plugin.getLogger().warning("Vote shop purchase of " + event.getPlayerName() + " is missing in the vote log");
		}
	}
}
