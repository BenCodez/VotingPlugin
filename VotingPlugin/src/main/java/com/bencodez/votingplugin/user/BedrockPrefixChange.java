package com.bencodez.votingplugin.user;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.UUID;

import com.bencodez.advancedcore.api.player.UuidLookup;
import com.bencodez.advancedcore.api.user.AdvancedCoreUser;
import com.bencodez.simpleapi.sql.Column;
import com.bencodez.votingplugin.VotingPluginMain;

/**
 * Changes the prefix of stored Bedrock names after the Geyser/Floodgate prefix
 * was changed. Only the stored name is written.
 */
public final class BedrockPrefixChange {

	/**
	 * @param changed number of names that were changed
	 * @param skipped old names left alone because another record has the new name
	 */
	public record Result(int changed, List<String> skipped) {
	}

	private BedrockPrefixChange() {
	}

	/**
	 * When one prefix starts with the other, a changed name cannot be told apart
	 * from an unchanged one, so running the change twice would damage names.
	 */
	public static boolean canChange(String oldPrefix, String newPrefix) {
		return !oldPrefix.startsWith(newPrefix) && !newPrefix.startsWith(oldPrefix);
	}

	/** Reads and writes user storage, so call it from the user-storage worker. */
	public static Result apply(VotingPluginMain plugin, String oldPrefix, String newPrefix) {
		if (!canChange(oldPrefix, newPrefix)) {
			throw new IllegalArgumentException("Neither prefix may be empty or start with the other");
		}
		Map<UUID, String> matches = new LinkedHashMap<>();
		Map<String, Integer> usedNames = new HashMap<>();
		plugin.getUserManager().forEachUserKeys((uuid, columns) -> {
			String name = playerName(columns);
			if (name.isEmpty()) {
				return;
			}
			usedNames.merge(name.toLowerCase(Locale.ROOT), 1, Integer::sum);
			if (isFloodgate(uuid) && name.startsWith(oldPrefix)) {
				matches.put(uuid, name);
			}
		}, null);

		int changed = 0;
		List<String> skipped = new ArrayList<>();
		for (Map.Entry<UUID, String> match : matches.entrySet()) {
			String oldName = match.getValue();
			String newName = newPrefix + oldName.substring(oldPrefix.length());
			// When only the case changes, the player's own record has the new name too.
			int own = newName.equalsIgnoreCase(oldName) ? 1 : 0;
			String newKey = newName.toLowerCase(Locale.ROOT);
			if (usedNames.getOrDefault(newKey, 0) > own) {
				skipped.add(oldName);
				continue;
			}
			if (own == 0) usedNames.merge(newKey, 1, Integer::sum);
			String uuid = match.getKey().toString();
			AdvancedCoreUser user = plugin.getUserManager().getUser(match.getKey(), false);
			user.setPlayerName(newName);
			user.getData().setString("PlayerName", newName, false);
			UuidLookup lookup = UuidLookup.getInstance();
			lookup.invalidate(oldName);
			lookup.invalidate(uuid);
			lookup.cacheMapping(uuid, newName);
			changed++;
		}
		return new Result(changed, skipped);
	}

	/** Floodgate stores the Xbox ID in the lower half and leaves the upper half empty. */
	private static boolean isFloodgate(UUID uuid) {
		return uuid.getMostSignificantBits() == 0L && uuid.getLeastSignificantBits() != 0L;
	}

	private static String playerName(List<Column> columns) {
		for (Column column : columns) {
			if ("PlayerName".equalsIgnoreCase(column.getName()) && column.getValue() != null) {
				String name = column.getValue().getString();
				return name == null ? "" : name.trim();
			}
		}
		return "";
	}
}
