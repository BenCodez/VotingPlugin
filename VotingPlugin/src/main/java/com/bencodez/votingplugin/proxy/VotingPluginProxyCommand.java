package com.bencodez.votingplugin.proxy;

import java.util.UUID;

import com.bencodez.advancedcore.api.time.TimeType;

public class VotingPluginProxyCommand {
	private VotingPluginProxy plugin;

	public VotingPluginProxyCommand(VotingPluginProxy plugin) {
		this.plugin = plugin;
	}

	/**
	 * Execute the command and return a message as a String.
	 *
	 * @param args Command arguments
	 * @return The resulting message to send
	 */
	public String execute(String[] args) {
		if (args.length == 0)
			return "&cPlease provide a valid command. Use 'help' to view all commands.";

		switch (args[0].toLowerCase()) {
		case "reload":
			plugin.reloadCore(false);
			return "&aReloading VotingPluginProxy (basic settings)";

		case "reloadall":
			plugin.reloadCore(true);
			return "&aReloading VotingPluginProxy (full reload incl. MySQL/GlobalData)";

		case "vote":
			if (args.length >= 3) {
				String user = args[1];
				String site = args[2];
				if (args.length >= 4 && voteId(args[3]) != null) {
					return "&cNothing was counted. Usage: vote <player> <site>, or retryvote <player> <site> <id> for a failed vote";
				}
				UUID unfinished = plugin.manualVote(user, site);
				return unfinished == null ? "&aVote sent for " + user + " on " + site
						: unfinishedVote(user, site, unfinished);
			}
			return "&cUsage: vote <player> <site>";

		case "retryvote":
			UUID retryId = args.length == 4 ? voteId(args[3]) : null;
			if (retryId == null) return "&cUsage: retryvote <player> <site> <id>";
			switch (plugin.retryManualVote(args[1], args[2], retryId)) {
			case FINISHED:
				return "&aVote sent for " + args[1] + " on " + args[2];
			case UNFINISHED:
				return unfinishedVote(args[1], args[2], retryId);
			case MISMATCH:
				return "&cNothing was counted. This ID belongs to a vote for another player or site.";
			default:
				return "&cNothing was counted. This ID is unknown or its vote is already finished.";
			}

		case "forcetimechange":
			if (args.length >= 2) {
				plugin.getBungeeTimeChecker().forceChanged(TimeType.getTimeType(args[1]));
				return "&aTriggered time change to " + args[1];
			}
			return "&cUsage: forcetimechange <TimeType>";

		case "status":
			return handleStatusCommand();

		case "httpcode":
			if (args.length != 2) return "&cUsage: httpcode <server>";
			try {
				return "&aTemporary HTTP backend connection code (expires in 15 minutes and works once):\n&f"
						+ plugin.createHttpConnectionCode(args[1]);
			} catch (IllegalArgumentException | IllegalStateException failure) {
				return "&cThe secure HTTP transport is not running.";
			}

		case "httprevoke":
			if (args.length != 2) return "&cUsage: httprevoke <server>";
			try {
				plugin.revokeHttpBackend(args[1]);
				return "&aRevoked HTTP backend identity for " + args[1] + ". Generate a new connection code to re-enroll it.";
			} catch (IllegalArgumentException | IllegalStateException failure) {
				return "&cCould not revoke that HTTP backend identity.";
			}

		case "multiproxystatus":
			plugin.getMultiProxyHandler().sendStatus();
			return "&aSent status message across multi-proxy";

		case "help":
			return getHelpMessage();

		case "voteparty":
			return handleVotePartyCommand(args);

		default:
			return "&cUnknown command. Use 'help' to view all commands.";
		}
	}

	private String handleStatusCommand() {
		BungeeMethod method = plugin.getMethod();
		plugin.status();
		plugin.sendServerNameMessage();
		return "&aChecking status with method: " + method.toString().toLowerCase();
	}

	private String handleVotePartyCommand(String[] args) {
		if (args.length > 1) {
			if ("force".equalsIgnoreCase(args[1])) {
				plugin.setCurrentVotePartyVotes(plugin.getCurrentVotePartyVotesRequired());
				plugin.checkVoteParty();
				return "&aVote party forced";
			} else if ("setvotecount".equalsIgnoreCase(args[1]) && args.length > 2 && isInt(args[2])) {
				plugin.setCurrentVotePartyVotes(Integer.parseInt(args[2]));
				return "&aSet current vote party votes to " + args[2];
			} else {
				return "&cInvalid usage. Use 'help' for correct syntax.";
			}
		}
		return "&cUsage: voteparty <force/setvotecount>";
	}

	private String getHelpMessage() {
		StringBuilder helpBuilder = new StringBuilder("&aVotingPlugin Commands:\n");
		helpBuilder.append("/votingplugin reload - Reload the plugin\n");
		helpBuilder.append("/votingplugin reloadall - Reload everything\n");
		helpBuilder.append("/votingplugin vote <player> <site> - Send a vote\n");
		helpBuilder.append("/votingpluginproxy retryvote <player> <site> <id> - Finish a vote that could not be stored\n");
		helpBuilder.append("/votingplugin forcetimechange <TimeType> - Force a time change\n");
		helpBuilder.append("/votingplugin status - Check connection status\n");
		helpBuilder.append("/votingpluginproxy httpcode <server> - Create a node-bound one-time HTTP connection code\n");
		helpBuilder.append("/votingpluginproxy httprevoke <server> - Revoke a backend identity before re-enrollment\n");
		helpBuilder.append("/votingplugin multiproxystatus - Send status message across proxies\n");
		helpBuilder.append("/votingplugin voteparty <force/setvotecount> - Trigger or modify vote party\n");
		return helpBuilder.toString();
	}

	private boolean isInt(String str) {
		try {
			Integer.parseInt(str);
			return true;
		} catch (NumberFormatException e) {
			return false;
		}
	}

	private static String unfinishedVote(String user, String site, UUID voteId) {
		return "&cVote could not be stored safely. Finish it with: retryvote " + user + " " + site + " " + voteId;
	}

	private static UUID voteId(String value) {
		try {
			UUID id = UUID.fromString(value);
			return id.toString().equalsIgnoreCase(value) ? id : null;
		} catch (IllegalArgumentException notAnId) {
			return null;
		}
	}
}
