package com.bencodez.votingplugin.voteshop.shop;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import lombok.Getter;
import lombok.Setter;

/**
 * Full vote shop definition.
 */
@Getter
@Setter
public class VoteShopDefinition {

	private String title;

	private boolean enabled;

	private boolean backButton;

	private boolean hideLimitedReached;

	private boolean requireConfirmation;

	private boolean reopenGuiOnPurchase;

	private String disabledMessage;

	private String limitReachedMessage;

	private final Map<String, VoteShopEntry> mainEntries = new LinkedHashMap<String, VoteShopEntry>();

	private final Map<String, VoteShopCategory> categories = new LinkedHashMap<String, VoteShopCategory>();

	private final Map<String, VoteShopExtraItem> extraItems = new LinkedHashMap<String, VoteShopExtraItem>();

	/**
	 * Gets a category.
	 *
	 * @param categoryId the category id
	 * @return the category or null
	 */
	public VoteShopCategory getCategory(String categoryId) {
		if (categoryId == null) {
			return null;
		}
		return categories.get(categoryId);
	}

	/**
	 * Gets every item that can be given, without the buttons that open a category.
	 *
	 * @return the items of the main shop, then those of the categories
	 */
	public List<VoteShopItem> getItems() {
		List<VoteShopItem> items = new ArrayList<VoteShopItem>(items(mainEntries));
		items.addAll(categoryItems());
		return items;
	}

	/**
	 * Finds an item by its identifier. The exact spelling goes before another case, and the main shop before the
	 * categories.
	 *
	 * @param identifier the identifier
	 * @return the item, several if categories share the identifier, or nothing
	 */
	public List<VoteShopItem> findItems(String identifier) {
		List<VoteShopItem> main = items(mainEntries);
		List<VoteShopItem> inCategories = categoryItems();
		for (boolean anyCase : new boolean[] { false, true }) {
			for (List<VoteShopItem> shop : List.of(main, inCategories)) {
				List<VoteShopItem> found = shop.stream().filter(item -> anyCase
						? item.getIdentifier().equalsIgnoreCase(identifier) : item.getIdentifier().equals(identifier)).toList();
				if (!found.isEmpty()) {
					return found;
				}
			}
		}
		return List.of();
	}

	private List<VoteShopItem> categoryItems() {
		return categories.values().stream().flatMap(category -> items(category.getEntries()).stream()).toList();
	}

	private static List<VoteShopItem> items(Map<String, VoteShopEntry> entries) {
		return entries.values().stream().filter(VoteShopItem.class::isInstance).map(VoteShopItem.class::cast).toList();
	}
}
