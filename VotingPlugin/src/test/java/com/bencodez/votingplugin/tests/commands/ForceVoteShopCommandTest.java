package com.bencodez.votingplugin.tests.commands;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.ArgumentMatchers.*;
import static org.mockito.Mockito.*;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Set;

import org.bukkit.Bukkit;
import org.bukkit.command.CommandSender;
import org.bukkit.configuration.file.FileConfiguration;
import org.bukkit.configuration.file.YamlConfiguration;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import com.bencodez.advancedcore.AdvancedCorePlugin;
import com.bencodez.advancedcore.api.command.CommandHandler;
import com.bencodez.advancedcore.api.rewards.DirectlyDefinedReward;
import com.bencodez.advancedcore.api.rewards.RewardHandler;
import com.bencodez.advancedcore.api.rewards.RewardOptions;
import com.bencodez.simpleapi.command.TabCompleteHandler;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.commands.CommandLoader;
import com.bencodez.votingplugin.config.ShopFile;
import com.bencodez.votingplugin.user.VotingPluginUser;
import com.bencodez.votingplugin.voteshop.VoteShopRewardRegistrar;
import com.bencodez.votingplugin.voteshop.service.VoteShopPurchaseService;
import com.bencodez.votingplugin.voteshop.shop.VoteShopDefinition;
import com.bencodez.votingplugin.voteshop.shop.VoteShopItem;
import com.bencodez.votingplugin.voteshop.shop.VoteShopLoader;

/** /av User (player) ForceVoteShop (VoteShop) gives what Shop.yml has for the item, and says so only when it did. */
class ForceVoteShopCommandTest {
	private final VotingPluginMain plugin = mock(VotingPluginMain.class, RETURNS_DEEP_STUBS);
	private final CommandSender sender = mock(CommandSender.class);
	private final VotingPluginUser user = mock(VotingPluginUser.class);
	private final RewardHandler rewards = mock(RewardHandler.class);
	private final ShopFile shopFile = mock(ShopFile.class, CALLS_REAL_METHODS);
	private final YamlConfiguration shop = new YamlConfiguration();
	private Field singleton;
	private Object previous;
	private AdvancedCorePlugin oldCore;
	private CommandHandler command;

	@BeforeEach
	void setup() throws Exception {
		shop.loadFromString("""
				Shop:
				  Diamond: {Identifier_Name: Shiny, Cost: 3, Limit: 2, Rewards: {Items: {Diamond: {Material: DIAMOND}}}}
				  Both: {Cost: 1, Rewards: {Messages: {Player: main}}}
				  Empty: {Cost: 1}
				  Blocks: {Category: Blocks}
				Categories:
				  Blocks:
				    Shop:
				      Emerald: {Cost: 5, Rewards: {Items: {Emerald: {Material: EMERALD}}}}
				      Both: {Cost: 1, Rewards: {Messages: {Player: blocks}}}
				      Twice: {Cost: 1, Rewards: {Messages: {Player: blocks}}}
				  Other:
				    Shop:
				      Twice: {Cost: 1, Rewards: {Messages: {Player: other}}}
				""");
		singleton = TabCompleteHandler.class.getDeclaredField("instance");
		singleton.setAccessible(true);
		previous = singleton.get(null);
		TabCompleteHandler completions = new TabCompleteHandler();
		completions.addTabCompleteOption("(player)", new ArrayList<>());
		singleton.set(null, completions);
		oldCore = AdvancedCorePlugin.getInstance();
		AdvancedCorePlugin.setInstance(plugin);
		doReturn(shop).when(shopFile).getData();
		doReturn(Set.of()).when(shopFile).getVoteShopExtraItems();
		when(plugin.isEnabled()).thenReturn(true);
		when(plugin.getShopFile()).thenReturn(shopFile);
		when(plugin.getRewardHandler()).thenReturn(rewards);
		when(rewards.hasRewards(any(FileConfiguration.class), anyString()))
				.thenAnswer(call -> call.<FileConfiguration>getArgument(0).isConfigurationSection(call.getArgument(1)));
		VoteShopDefinition definition = new VoteShopLoader().load(shopFile);
		when(plugin.getVoteShopManager().getDefinition()).thenReturn(definition);
		when(plugin.getVoteShopManager().getPurchaseService()).thenReturn(new VoteShopPurchaseService(plugin, definition));
		when(plugin.getVotingPluginUserManager().getVotingPluginUser("Example")).thenReturn(user);
		when(plugin.getAdminVoteCommand()).thenReturn(new ArrayList<>());
		when(sender.hasPermission(anyString())).thenReturn(true);
		var shared = mock(com.bencodez.advancedcore.command.CommandLoader.class);
		when(shared.getBasicAdminCommands("VotingPlugin")).thenReturn(new ArrayList<>());
		try (var loader = mockStatic(com.bencodez.advancedcore.command.CommandLoader.class)) {
			loader.when(com.bencodez.advancedcore.command.CommandLoader::getInstance).thenReturn(shared);
			Method method = CommandLoader.class.getDeclaredMethod("loadAdminVoteCommand");
			method.setAccessible(true);
			method.invoke(new CommandLoader(plugin));
		}
		command = plugin.getAdminVoteCommand().stream()
				.filter(one -> Arrays.asList(one.getArgs()).contains("ForceVoteShop")).findFirst().orElseThrow();
	}

	@AfterEach
	void restore() throws Exception {
		singleton.set(null, previous);
		AdvancedCorePlugin.setInstance(oldCore);
	}

	private String force(String item) {
		try (var bukkit = mockStatic(Bukkit.class)) {
			bukkit.when(Bukkit::getOnlinePlayers).thenReturn(List.of());
			command.execute(sender, new String[] { "User", "Example", "ForceVoteShop", item });
		}
		ArgumentCaptor<String> said = ArgumentCaptor.forClass(String.class);
		verify(sender, atLeastOnce()).sendMessage(said.capture());
		return said.getValue();
	}

	private RewardOptions given(String path) {
		ArgumentCaptor<RewardOptions> options = ArgumentCaptor.forClass(RewardOptions.class);
		verify(rewards).giveReward(eq(user), same(shop), eq(path), options.capture());
		verify(rewards, times(1)).giveReward(any(), any(FileConfiguration.class), anyString(), any());
		return options.getValue();
	}

	private void nothingGiven() {
		verify(rewards, never()).giveReward(any(), any(FileConfiguration.class), anyString(), any());
	}

	@Test
	void givesTheRewardOfTheShopFileWithThePlaceholdersOfAPurchase() {
		assertTrue(force("Diamond").contains("VoteShop Diamond forced"));
		RewardOptions options = given("Shop.Diamond.Rewards");
		assertEquals("Shiny", options.getPlaceholders().get("identifier"));
		assertEquals("3", options.getPlaceholders().get("points"));
		assertEquals("2", options.getPlaceholders().get("limit"));
		assertFalse(options.isOnlineSet(), "a player who is offline has to get it later");
	}

	@Test
	void takesNoPointsAndCountsNoLimit() {
		force("Diamond");
		verify(user, never()).removePoints(anyInt());
		verify(user, never()).removePoints(anyInt(), anyBoolean());
		verify(user, never()).setVoteShopIdentifierLimit(anyString(), anyInt());
	}

	@Test
	void findsAnItemInACategoryAndInAnotherCase() {
		assertTrue(force("emerald").contains("VoteShop Emerald forced"));
		given("Categories.Blocks.Shop.Emerald.Rewards");
	}

	@Test
	void theMainShopGoesBeforeACategory() {
		force("Both");
		given("Shop.Both.Rewards");
	}

	@Test
	void saysThatAnItemDoesNotExist() {
		assertTrue(force("Missing").contains("Wrong voteshop item"));
		nothingGiven();
	}

	@Test
	void theButtonOfACategoryIsNoItem() {
		assertTrue(force("Blocks").contains("Wrong voteshop item"));
		nothingGiven();
	}

	@Test
	void doesNotGuessBetweenCategories() {
		assertTrue(force("Twice").contains("nothing was given"));
		nothingGiven();
	}

	@Test
	void saysThatAnItemHasNoRewards() {
		assertTrue(force("Empty").contains("has no rewards"));
		nothingGiven();
	}

	@Test
	void rewardsAreRegisteredWhereTheShopGivesThem() {
		VoteShopRewardRegistrar.register(plugin);
		ArgumentCaptor<DirectlyDefinedReward> registered = ArgumentCaptor.forClass(DirectlyDefinedReward.class);
		verify(plugin, atLeastOnce()).addDirectlyDefinedRewards(registered.capture());
		List<String> paths = registered.getAllValues().stream().map(DirectlyDefinedReward::getPath).toList();
		for (VoteShopItem item : new VoteShopLoader().load(shopFile).getItems()) {
			assertTrue(paths.contains(item.getRewardsPath()), item.getRewardsPath() + " is missing in " + paths);
		}
	}
}
