package com.bencodez.votingplugin.specialrewards.voteparty;

import java.util.ArrayList;
import java.util.List;

import com.bencodez.simpleapi.sql.DataType;
import com.bencodez.votingplugin.VotingPluginMain;

/** Owns persistent VoteParty totals, participant state, and per-user counters. */
public final class VotePartyState {

	private static final String TOTAL_PATH = "VoteParty.Total";
	private static final String VOTED_PATH = "VoteParty.Voted";
	private static final String USER_COUNT_KEY = "VotePartyVotes";

	private final VotingPluginMain plugin;

	public VotePartyState(VotingPluginMain plugin) {
		this.plugin = plugin;
	}

	public int getTotalVotes() {
		return plugin.getServerData().getData().getInt(TOTAL_PATH);
	}

	public void setTotalVotes(int value) {
		plugin.getServerData().setInt(TOTAL_PATH, value);
	}

	public List<String> getVotedUsers() {
		List<String> users = plugin.getServerData().getData().getStringList(VOTED_PATH);
		return users == null ? new ArrayList<>() : users;
	}

	public void setVotedUsers(List<String> users) {
		plugin.getServerData().setStringList(VOTED_PATH, users);
	}

	public int getVotesRequired() {
		int required = plugin.getSpecialRewardsConfig().getVotePartyVotesRequired();
		int extra = plugin.getServerData().getVotePartyExtraRequired();
		return extra > 0 ? required + extra : required;
	}

	public int getNeededVotes() {
		return getVotesRequired() - getTotalVotes();
	}

	public void reset(boolean resetTotal) {
		if (resetTotal) {
			setTotalVotes(0);
		}
		setVotedUsers(new ArrayList<>());
		resetUserCounts();
	}

	/** Unlike the legacy UUID convenience API, a failed query is not an empty result. */
	List<String> storedRecipients(com.bencodez.advancedcore.AdvancedCorePlugin.UserStorageOwner preparedOwner) {
		var manager = plugin.getUserManager().getDataManager();
		if (manager.isPlatformOwnedThread()) {
			throw new IllegalStateException("VoteParty recipient preparation requires a storage worker");
		}
		return manager.withSharedNativeUserStorage(owner -> {
			if (owner == null || owner != preparedOwner || owner.mysql() == null) {
				throw new IllegalStateException("VoteParty storage owner changed during preparation");
			}
			var rows = owner.mysql().getRowsQuery();
			if (rows == null) throw new IllegalStateException("VoteParty recipient query failed");
			var recipients = new java.util.LinkedHashSet<String>();
			for (var row : rows) {
				if (row == null || row.getValue() == null || !row.getValue().isString()) {
					throw new IllegalStateException("VoteParty recipient query returned an invalid row");
				}
				recipients.add(java.util.UUID.fromString(row.getValue().getString()).toString());
			}
			return List.copyOf(recipients);
		});
	}

	public void resetUserCounts() {
		plugin.getUserManager().removeAllKeyValues(USER_COUNT_KEY, DataType.INTEGER);
	}
}
