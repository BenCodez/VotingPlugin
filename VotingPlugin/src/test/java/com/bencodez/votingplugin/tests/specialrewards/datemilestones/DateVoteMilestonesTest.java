package com.bencodez.votingplugin.tests.specialrewards.datemilestones;

import com.bencodez.votingplugin.specialrewards.datemilestones.*;
import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.Mockito.*;
import static org.mockito.ArgumentMatchers.*;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.UUID;
import org.bukkit.configuration.file.YamlConfiguration;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.api.DynamicTest;
import org.junit.jupiter.api.TestFactory;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.user.VotingPluginUser;
class DateVoteMilestonesTest {
    @TempDir Path root;
    final VotingPluginMain plugin = mock(VotingPluginMain.class, RETURNS_DEEP_STUBS);
    final VotingPluginUser user = mock(VotingPluginUser.class);
    final YamlConfiguration config = new YamlConfiguration();
    final UUID player = UUID.randomUUID();
    final long time = java.time.Instant.parse("2026-10-15T00:00:00Z").toEpochMilli();
    private void event(String id, String owner) {
        String key = "DateVoteMilestones." + id + ".";
        config.set(key + "Enabled", true); config.set(key + "DisplayName", id);
        config.set(key + "Start", "2026-10-01T00:00:00"); config.set(key + "End", "2026-11-01T00:00:00");
        config.set(key + "Timezone", "UTC"); config.set(key + "AccountingServer", owner);
        config.set(key + "Milestones.1.Rewards.Messages.Player", "Thanks");
    }
    private DateVoteMilestones manager() {
        when(plugin.getDataFolder()).thenReturn(root.toFile());
        when(plugin.getSpecialRewardsConfig().getData()).thenReturn(config);
        when(plugin.getBungeeSettings().getServer()).thenReturn("owner");
        when(user.getJavaUUID()).thenReturn(player);
        when(plugin.getOptions().isProcessRewards()).thenReturn(true);
        var m = new DateVoteMilestones(plugin); when(plugin.getDateVoteMilestones()).thenReturn(m); m.reload(); return m;
    }
    @Test void bundledDefaultExampleParsesAndNeverEnablesDateRewards() throws Exception {
        var defaults = new YamlConfiguration();
        try (var resource = DateVoteMilestonesTest.class.getResourceAsStream("/SpecialRewards.yml")) {
            assertNotNull(resource, "the shipped default resource must be tested");
            defaults.load(new java.io.InputStreamReader(resource, java.nio.charset.StandardCharsets.UTF_8));
        }
        var events = defaults.getConfigurationSection("DateVoteMilestones");
        assertNotNull(events); assertEquals(java.util.Set.of("example_event"), events.getKeys(false));
        var definition = DateVoteMilestones.parse("example_event", events.getConfigurationSection("example_event"));
        assertFalse(definition.enabled()); assertEquals("UTC", definition.timezone());
        assertEquals(java.util.List.of(10, 25), definition.thresholds());
        assertEquals(java.time.Instant.parse("2026-10-01T00:00:00Z").toEpochMilli(), definition.start());
        assertEquals(java.time.Instant.parse("2026-11-01T00:00:00Z").toEpochMilli(), definition.end());
        assertTrue(definition.sites().isEmpty()); assertEquals("", definition.accountingServer());
        assertFalse(definition.matches(definition.start(), "a", true, false, "owner"));
        assertFalse(definition.matches(time, "a", true, false, "owner"));
        config.loadFromString(defaults.saveToString());
        var manager = manager();
        for (int index = 0; index < 25; index++)
            assertTrue(manager.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false));
        verify(plugin.getRewardHandler(), never()).giveReward(any(), any(), anyString(), any());
        assertFalse(Files.exists(root.resolve("date-vote-milestones")), "disabled defaults must not create accounting state");
        assertTrue(config.getBoolean("EnableMonthlyAwards"), "existing default awards stay intact");
        assertFalse(config.getBoolean("EnableWeeklyAwards"));
    }

    @Test void disabledProxyEventWithoutAccountingServerIsSilentButEnabledOneStillWarns() {
        var logger = mock(java.util.logging.Logger.class); when(plugin.getLogger()).thenReturn(logger);
        when(plugin.getBungeeSettings().isUseBungeecoord()).thenReturn(true);
        event("example_event", ""); config.set("DateVoteMilestones.example_event.Enabled", false);
        var manager = manager();
        verify(logger, never()).warning(anyString());
        assertTrue(manager.accepted(user, "a", UUID.randomUUID(), time, true, true, true, false, false));
        assertFalse(Files.exists(root.resolve("date-vote-milestones")));
        config.set("DateVoteMilestones.example_event.Enabled", true);
        manager.reload();
        verify(logger).warning(contains("example_event disabled: Proxy events require one explicit AccountingServer"));
        config.set("DateVoteMilestones.example_event.Enabled", false);
        config.set("DateVoteMilestones.example_event.Timezone", "Not/AZone");
        manager.reload();
        verify(logger, times(2)).warning(contains("example_event disabled:"));
    }

    @TestFactory
    java.util.stream.Stream<DynamicTest> standaloneUnsetOwnerCountsLocallyAndRetainsDeduplication() {
        return java.util.Arrays.<String>asList(null, "", "   ").stream().map(owner ->
                DynamicTest.dynamicTest(owner == null ? "omitted" : owner.isEmpty() ? "empty" : "blank", () -> {
                    Path factoryRoot = root;
                    root = Files.createTempDirectory(factoryRoot, "accounting-owner-");
                    reset(plugin, user);
                    try {
                        event("october", owner);
                        var manager = manager(); UUID occurrence = UUID.randomUUID();
                        assertTrue(manager.accepted(user, "a", occurrence, time, true, false, false, false, false));
                        assertTrue(manager.accepted(user, "a", occurrence, time, true, false, false, false, false));
                        var definition = DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
                        assertEquals(1, new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player).votes());
                        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(rewardPath("october")), any());
                    } finally { root = factoryRoot; }
                }));
    }

    @TestFactory
    java.util.stream.Stream<DynamicTest> proxyUnsetOwnerStopsNewAccountingButRetainsExistingRewardHandles() {
        return java.util.Arrays.<String>asList(null, "", "   ").stream().map(owner ->
                DynamicTest.dynamicTest(owner == null ? "omitted" : owner.isEmpty() ? "empty" : "blank", () -> {
                    Path factoryRoot = root;
                    root = Files.createTempDirectory(factoryRoot, "accounting-owner-");
                    reset(plugin, user);
                    try {
                        event("october", owner);
                        when(plugin.getBungeeSettings().isUseBungeecoord()).thenReturn(true);
                        var manager = manager();
                        assertTrue(manager.accepted(user, "a", UUID.randomUUID(), time, true, true, true, false, false));
                        assertFalse(Files.exists(root.resolve("date-vote-milestones")));
                        verify(plugin.getRewardHandler(), never()).giveReward(any(), any(), anyString(), any());
                        var handle = org.mockito.ArgumentCaptor.forClass(com.bencodez.advancedcore.api.rewards.DirectlyDefinedReward.class);
                        verify(plugin).addDirectlyDefinedRewards(handle.capture());
                        assertEquals(rewardPath("october"), handle.getValue().getPath());
                        assertEquals("Thanks", handle.getValue().getFileData().getString(handle.getValue().getPath() + ".Messages.Player"));
                    } finally { root = factoryRoot; }
                }));
    }

    @Test void proxyAccountingOwnerRequiresExactCaseAndValidSiblingsStillCount() throws Exception {
        event("without-owner", ""); event("october", "owner");
        when(plugin.getBungeeSettings().isUseBungeecoord()).thenReturn(true);
        var manager = manager(); UUID occurrence = UUID.randomUUID();
        when(plugin.getBungeeSettings().getServer()).thenReturn("Owner");
        assertTrue(manager.accepted(user, "a", occurrence, time, true, true, true, false, false));
        assertFalse(Files.exists(root.resolve("date-vote-milestones")));
        when(plugin.getBungeeSettings().getServer()).thenReturn("other");
        assertTrue(manager.accepted(user, "a", occurrence, time, true, true, true, false, false));
        assertFalse(Files.exists(root.resolve("date-vote-milestones")));
        when(plugin.getBungeeSettings().getServer()).thenReturn("owner");
        assertTrue(manager.accepted(user, "a", occurrence, time, true, true, true, false, false));
        assertTrue(manager.accepted(user, "a", occurrence, time, true, true, true, false, false));
        var definition = DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
        assertEquals(1, new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player).votes());
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(rewardPath("october")), any());
        verify(plugin.getRewardHandler(), never()).giveReward(eq(user), any(), eq(rewardPath("without-owner")), any());
    }

    @Test void failedOccurrencePublicationIsReportedWithoutCountingOrRepeatingAnAward() throws Exception {
        event("october", "owner"); var manager = manager();
        assertTrue(manager.accepted(user, "a", UUID.randomUUID(), time, true, true, true, false, false));
        UUID retry = UUID.randomUUID();
        try (var publication = mockStatic(com.bencodez.votingplugin.util.DurableFiles.class)) {
            publication.when(() -> com.bencodez.votingplugin.util.DurableFiles.publishStagedFile(any(Path.class), any(Path.class)))
                    .thenThrow(new java.io.IOException("fixture occurrence unavailable"));
            assertFalse(manager.accepted(user, "a", retry, time + 1, true, true, true, false, false));
        }
        var definition = DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
        assertEquals(1, new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player).votes());
        assertTrue(manager.accepted(user, "a", retry, time + 1, true, true, true, false, false));
        assertTrue(manager.accepted(user, "a", retry, time + 1, true, true, true, false, false));
        assertEquals(2, new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player).votes());
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), anyString(), any());
    }
    @Test void disabledRewardProcessingCountsWithoutSubmittingOrLosingThePendingThreshold() throws Exception {
        event("october", ""); var m = manager();
        when(plugin.getOptions().isProcessRewards()).thenReturn(false);
        UUID occurrence = UUID.randomUUID();
        m.accepted(user, "a", occurrence, time, true, false, false, false, false);
        m.accepted(user, "a", occurrence, time, true, false, false, false, false);
        verify(plugin.getRewardHandler(), never()).giveReward(any(), any(), anyString(), any());
        var definition = DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
        var progress = new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player);
        assertEquals(1, progress.votes()); assertEquals(java.util.Set.of(1), progress.deferredAwards());
        assertTrue(progress.reservedAwards().isEmpty()); assertTrue(progress.submittedAwards().isEmpty());
    }
    @Test void confirmedDeferredAwardsResumeOnceAfterRestartAndRewardProcessingIsEnabled() throws Exception {
        event("october", ""); var m = manager();
        when(plugin.getOptions().isProcessRewards()).thenReturn(false);
        UUID occurrence = UUID.randomUUID();
        m.accepted(user, "a", occurrence, time, true, false, false, false, false);
        m = manager(); // Fresh manager and on-disk ledger; manager enables processing.
        m.accepted(user, "a", occurrence, time, true, false, false, false, false);
        m.accepted(user, "a", UUID.randomUUID(), time + 1, true, false, false, false, false);
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(rewardPath("october")), any());
        var definition = DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
        var progress = new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player);
        assertEquals(2, progress.votes()); assertEquals(java.util.Set.of(1), progress.submittedAwards());
        assertTrue(progress.deferredAwards().isEmpty());
    }
    private com.bencodez.votingplugin.core.datemilestones.DateVoteEvent deferredPair(DateVoteMilestones manager) {
        when(plugin.getOptions().isProcessRewards()).thenReturn(false);
        manager.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false);
        manager.accepted(user, "a", UUID.randomUUID(), time + 1, true, false, false, false, false);
        when(plugin.getOptions().isProcessRewards()).thenReturn(true);
        return DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
    }
    @Test void earlierSubmissionFailureDoesNotReserveAnUnattemptedLaterThreshold() throws Exception {
        event("october", ""); config.set("DateVoteMilestones.october.Milestones.2.Rewards.Messages.Player", "Second");
        var manager = manager(); var definition = deferredPair(manager);
        var first = DateVoteMilestonesAccess.path(definition, 1); var second = DateVoteMilestonesAccess.path(definition, 2);
        var handler = plugin.getRewardHandler();
        doThrow(new IllegalStateException("fixture uncertain submission")).when(handler)
                .giveReward(eq(user), any(), eq(first), any());
        UUID delivery = UUID.randomUUID();
        manager.accepted(user, "a", delivery, time + 2, true, false, false, false, false);
        var progress = new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player);
        assertEquals(java.util.Set.of(1), progress.reservedAwards());
        assertEquals(java.util.Set.of(2), progress.deferredAwards());
        verify(plugin.getRewardHandler(), never()).giveReward(eq(user), any(), eq(second), any());
        manager = manager(); // Restart and replay must retain the earlier uncertain reservation.
        manager.accepted(user, "a", delivery, time + 2, true, false, false, false, false);
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(first), any());
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(second), any());
        progress = new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player);
        assertEquals(3, progress.votes()); assertEquals(java.util.Set.of(2), progress.submittedAwards());
    }
    @Test void acknowledgementFailureDoesNotReserveAnUnattemptedLaterThreshold() throws Exception {
        event("october", ""); config.set("DateVoteMilestones.october.Milestones.2.Rewards.Messages.Player", "Second");
        var manager = manager(); var definition = deferredPair(manager);
        try (var publication = mockStatic(com.bencodez.votingplugin.util.DurableFiles.class)) {
            publication.when(() -> com.bencodez.votingplugin.util.DurableFiles.publishStagedFile(any(Path.class), any(Path.class)))
                    .thenAnswer(invocation -> {
                        Path staged = invocation.getArgument(0);
                        if (Files.readString(staged).contains("award.1=SUBMITTED")) throw new java.io.IOException("fixture acknowledgement failure");
                        return invocation.callRealMethod();
                    });
            manager.accepted(user, "a", UUID.randomUUID(), time + 2, true, false, false, false, false);
        }
        var progress = new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player);
        assertEquals(java.util.Set.of(1), progress.reservedAwards()); assertEquals(java.util.Set.of(2), progress.deferredAwards());
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(DateVoteMilestonesAccess.path(definition, 1)), any());
        verify(plugin.getRewardHandler(), never()).giveReward(eq(user), any(), eq(DateVoteMilestonesAccess.path(definition, 2)), any());
        manager = manager(); manager.accepted(user, "a", UUID.randomUUID(), time + 3, true, false, false, false, false);
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(DateVoteMilestonesAccess.path(definition, 1)), any());
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(DateVoteMilestonesAccess.path(definition, 2)), any());
    }
    @Test void turningRewardsOffBetweenSubmissionsKeepsTheLaterThresholdDeferred() throws Exception {
        event("october", ""); config.set("DateVoteMilestones.october.Milestones.2.Rewards.Messages.Player", "Second");
        var manager = manager(); var definition = deferredPair(manager);
        var handler = plugin.getRewardHandler();
        doAnswer(invocation -> { when(plugin.getOptions().isProcessRewards()).thenReturn(false); return null; })
                .when(handler).giveReward(eq(user), any(), eq(DateVoteMilestonesAccess.path(definition, 1)), any());
        manager.accepted(user, "a", UUID.randomUUID(), time + 2, true, false, false, false, false);
        var progress = new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player);
        assertEquals(java.util.Set.of(1), progress.submittedAwards()); assertEquals(java.util.Set.of(2), progress.deferredAwards());
        assertTrue(progress.reservedAwards().isEmpty());
        verify(plugin.getRewardHandler(), never()).giveReward(eq(user), any(), eq(DateVoteMilestonesAccess.path(definition, 2)), any());
        manager = manager(); manager.accepted(user, "a", UUID.randomUUID(), time + 3, true, false, false, false, false);
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(DateVoteMilestonesAccess.path(definition, 2)), any());
    }
    @Test void invalidTimezoneStopsAccountingButPreservesQueuedRewardResolutionOnReload() {
        event("october", ""); var m = manager(); String alias = rewardPath("october");
        config.set("DateVoteMilestones.october.Timezone", "No/SuchZone"); clearInvocations(plugin);
        m.reload();
        var handle = org.mockito.ArgumentCaptor.forClass(com.bencodez.advancedcore.api.rewards.DirectlyDefinedReward.class);
        verify(plugin).addDirectlyDefinedRewards(handle.capture());
        assertEquals(alias, handle.getValue().getPath());
        assertEquals("Thanks", handle.getValue().getFileData().getString(alias + ".Messages.Player"));
        m.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false);
        verify(plugin.getRewardHandler(), never()).giveReward(any(), any(), anyString(), any());
        assertFalse(Files.exists(root.resolve("date-vote-milestones")));
    }
    @Test void accountingInvalidAtStartupStillRegistersExistingCanonicalRewardSections() {
        event("october", ""); String alias = rewardPath("october");
        config.set("DateVoteMilestones.october.End", "not-a-date"); var m = manager();
        var handle = org.mockito.ArgumentCaptor.forClass(com.bencodez.advancedcore.api.rewards.DirectlyDefinedReward.class);
        verify(plugin).addDirectlyDefinedRewards(handle.capture());
        assertEquals(alias, handle.getValue().getPath());
        assertEquals("Thanks", handle.getValue().getFileData().getString(alias + ".Messages.Player"));
        m.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false);
        assertFalse(Files.exists(root.resolve("date-vote-milestones")));
    }
    @Test void configuredRewardsUseExistingHandlerOnceAcrossReplayRestartAndRename() {
        event("october", ""); var m = manager(); UUID occurrence = UUID.randomUUID();
        m.accepted(user, "a", occurrence, time, true, false, false, false, false);
        m.accepted(user, "a", occurrence, time, true, false, false, false, false);
        config.set("DateVoteMilestones.october.DisplayName", "Renamed");
        m = manager(); m.accepted(user, "a", occurrence, time, true, false, false, false, false);
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(rewardPath("october")), any());
        verify(user, never()).addTotal();
        verify(user, never()).playerVote(any(), anyBoolean(), anyBoolean());
    }
    private String rewardPath(String id) {
        return DateVoteMilestonesAccess.path(DateVoteMilestones.parse(id, config.getConfigurationSection("DateVoteMilestones." + id)), 1);
    }
    @Test void legacyToNamedReloadAndRestartKeepProgressAwardsAndRewardAliases() throws Exception {
        event("october", "");
        config.set("DateVoteMilestones.october.Milestones.2.Rewards.Messages.Player", "Second");
        var original = DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
        var m = manager(); UUID first = UUID.randomUUID();
        assertTrue(m.accepted(user, "a", first, time, true, false, false, false, false));
        var rewards = config.getConfigurationSection("DateVoteMilestones.october.Milestones.1.Rewards").getValues(true);
        config.set("DateVoteMilestones.october.Milestones", null);
        config.set("DateVoteMilestones.october.Milestones.first.At", 1);
        config.createSection("DateVoteMilestones.october.Milestones.first.Rewards", rewards);
        config.set("DateVoteMilestones.october.Milestones.second.At", 2);
        config.set("DateVoteMilestones.october.Milestones.second.Rewards.Messages.Player", "Second");
        var renamed = DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
        assertEquals(original.fingerprint(), renamed.fingerprint());
        m.reload(); m = manager();
        assertTrue(m.accepted(user, "a", first, time, true, false, false, false, false));
        assertTrue(m.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false));
        var progress = new DateVoteLedger(root.resolve("date-vote-milestones")).progress(renamed, player);
        assertEquals(2, progress.votes()); assertEquals(java.util.Set.of(1, 2), progress.submittedAwards());
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(DateVoteMilestonesAccess.path(original, 1)), any());
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(DateVoteMilestonesAccess.path(original, 2)), any());
        var handles = org.mockito.ArgumentCaptor.forClass(com.bencodez.advancedcore.api.rewards.DirectlyDefinedReward.class);
        verify(plugin, atLeastOnce()).addDirectlyDefinedRewards(handles.capture());
        var firstHandle = handles.getAllValues().stream().filter(h -> h.getPath().equals(DateVoteMilestonesAccess.path(original, 1)))
                .reduce((a, b) -> b).orElseThrow();
        assertEquals("Thanks", firstHandle.getFileData().getString(firstHandle.getPath() + ".Messages.Player"));
        var configurationWriter = plugin.getSpecialRewardsConfig();
        doAnswer(call -> { config.set(call.getArgument(0), call.getArgument(1)); return null; })
                .when(configurationWriter).setValue(anyString(), any());
        firstHandle.setData(firstHandle.getPath() + ".Messages.Player", "Updated");
        assertEquals("Updated", config.getString("DateVoteMilestones.october.Milestones.first.Rewards.Messages.Player"));
        assertNull(config.get("DateVoteMilestonesRuntime"));
    }
    @Test void disabledNamedMilestoneRetainsQueuedRewardsAndDefersOnlyUnattemptedAwards() throws Exception {
        event("october", ""); config.set("DateVoteMilestones.october.Milestones", null);
        config.set("DateVoteMilestones.october.Milestones.first.At", 1);
        config.set("DateVoteMilestones.october.Milestones.first.Enabled", false);
        config.set("DateVoteMilestones.october.Milestones.first.Rewards.Messages.Player", "Thanks");
        var m = manager(); UUID occurrence = UUID.randomUUID();
        assertTrue(m.accepted(user, "a", occurrence, time, true, false, false, false, false));
        var definition = DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
        assertEquals(java.util.Set.of(1), new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player).deferredAwards());
        verify(plugin.getRewardHandler(), never()).giveReward(any(), any(), anyString(), any());
        var handle = org.mockito.ArgumentCaptor.forClass(com.bencodez.advancedcore.api.rewards.DirectlyDefinedReward.class);
        verify(plugin).addDirectlyDefinedRewards(handle.capture());
        assertEquals("Thanks", handle.getValue().getFileData().getString(handle.getValue().getPath() + ".Messages.Player"));
        config.set("DateVoteMilestones.october.Milestones.first.Enabled", true); m = manager();
        assertTrue(m.accepted(user, "a", occurrence, time, true, false, false, false, false));
        m = manager(); m.accepted(user, "a", occurrence, time, true, false, false, false, false);
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(DateVoteMilestonesAccess.path(definition, 1)), any());
        assertEquals(1, new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player).votes());
    }
    @Test void preReloadRegistryHandlesResolveRegroupedRewardsAndEditsBeforeRegistryReplacement() throws Exception {
        event("october", "");
        config.set("DateVoteMilestones.october.Milestones.2.Rewards.Messages.Player", "Second");
        var m = manager();
        var handles = org.mockito.ArgumentCaptor.forClass(com.bencodez.advancedcore.api.rewards.DirectlyDefinedReward.class);
        verify(plugin, times(2)).addDirectlyDefinedRewards(handles.capture());
        var registry = new com.bencodez.advancedcore.api.rewards.RewardRegistry(plugin);
        handles.getAllValues().forEach(registry::addDirectlyDefined);
        var definition = DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
        var oldFirst = registry.getDirectlyDefined(DateVoteMilestonesAccess.path(definition, 1));
        var oldSecond = registry.getDirectlyDefined(DateVoteMilestonesAccess.path(definition, 2));
        config.set("DateVoteMilestones.october.Milestones", null);
        config.set("DateVoteMilestones.october.Milestones.grouped.At", java.util.List.of(1, 2));
        config.set("DateVoteMilestones.october.Milestones.grouped.Rewards.Messages.Player", "Grouped");
        // Real reload ordering: YAML is replaced while the old definitions/registry still serve votes.
        var rewardHandler = plugin.getRewardHandler();
        doAnswer(call -> {
            String alias = call.getArgument(2);
            assertEquals("Grouped", registry.getDirectlyDefined(alias).getFileData().getString(alias + ".Messages.Player"));
            return null;
        }).when(rewardHandler).giveReward(eq(user), any(), anyString(), any());
        assertTrue(m.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false));
        clearInvocations(plugin); m.reload();
        verify(plugin, times(2)).addDirectlyDefinedRewards(handles.capture());
        handles.getAllValues().forEach(registry::addDirectlyDefined);
        assertSame(oldFirst, registry.getDirectlyDefined(oldFirst.getPath()));
        assertSame(oldSecond, registry.getDirectlyDefined(oldSecond.getPath()));
        assertTrue(m.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false));
        var writer = plugin.getSpecialRewardsConfig();
        doAnswer(call -> { config.set(call.getArgument(0), call.getArgument(1)); return null; })
                .when(writer).setValue(anyString(), any());
        oldFirst.setData(oldFirst.getPath() + ".Messages.Player", "Edited");
        assertEquals("Edited", oldSecond.getFileData().getString(oldSecond.getPath() + ".Messages.Player"));
        oldSecond.createSection(oldSecond.getPath() + ".Commands");
        verify(writer).createSection("DateVoteMilestones.october.Milestones.grouped.Rewards.Commands");
        assertEquals(java.util.Set.of(1, 2), new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player).submittedAwards());
        verify(plugin.getRewardHandler(), times(2)).giveReward(eq(user), any(), anyString(), any());
    }
    @Test void malformedNamedMilestoneDisablesOnlyItsEventAndKeepsIndependentQueuedHandle() {
        event("october", ""); event("broken", "");
        config.set("DateVoteMilestones.broken.Milestones.invalid.At", java.util.List.of(1, "garbage"));
        config.set("DateVoteMilestones.broken.Milestones.invalid.Rewards.Messages.Player", "Invalid");
        var m = manager(); m.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false);
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), eq(rewardPath("october")), any());
        var handles = org.mockito.ArgumentCaptor.forClass(com.bencodez.advancedcore.api.rewards.DirectlyDefinedReward.class);
        verify(plugin, times(2)).addDirectlyDefinedRewards(handles.capture());
        assertTrue(handles.getAllValues().stream().anyMatch(h -> h.getPath().contains(com.bencodez.votingplugin.core.datemilestones.DateVoteEvent.fileId("broken"))));
    }
    @Test void disablingStopsAccountingButKeepsQueuedRewardReferencesResolvable() {
        event("october", ""); var m = manager();
        var handles = org.mockito.ArgumentCaptor.forClass(com.bencodez.advancedcore.api.rewards.DirectlyDefinedReward.class);
        verify(plugin).addDirectlyDefinedRewards(handles.capture());
        String stable = handles.getValue().getPath();
        config.set("DateVoteMilestones.october.Enabled", false); clearInvocations(plugin);
        m.reload(); verify(plugin).addDirectlyDefinedRewards(handles.capture());
        assertEquals(stable, handles.getValue().getPath());
        assertEquals("Thanks", handles.getValue().getFileData().getString(stable + ".Messages.Player"));
        m.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false);
        verify(plugin.getRewardHandler(), never()).giveReward(any(), any(), anyString(), any());
        assertFalse(Files.exists(root.resolve("date-vote-milestones")));
    }
    @Test void caseDistinctEventsHaveDistinctRewardRegistryHandlesAndActualConfigurations() {
        event("Festival", ""); event("festival", "");
        config.set("DateVoteMilestones.Festival.Milestones.1.Rewards.Messages.Player", "First");
        config.set("DateVoteMilestones.festival.Milestones.1.Rewards.Messages.Player", "Second");
        var m = manager();
        var handles = org.mockito.ArgumentCaptor.forClass(com.bencodez.advancedcore.api.rewards.DirectlyDefinedReward.class);
        verify(plugin, times(2)).addDirectlyDefinedRewards(handles.capture());
        var registry = new com.bencodez.advancedcore.api.rewards.RewardRegistry(plugin);
        handles.getAllValues().forEach(registry::addDirectlyDefined);
        assertEquals(2, registry.getDirectlyDefinedRewards().size());
        var first = registry.getDirectlyDefined(rewardPath("Festival"));
        var second = registry.getDirectlyDefined(rewardPath("festival"));
        assertNotSame(first, second);
        assertEquals("First", first.getFileData().getString(first.getPath() + ".Messages.Player"));
        assertEquals("Second", second.getFileData().getString(second.getPath() + ".Messages.Player"));
        UUID occurrence = UUID.randomUUID();
        m.accepted(user, "a", occurrence, time, true, false, false, false, false);
        verify(plugin.getRewardHandler()).giveReward(eq(user), any(), eq(first.getPath()), any());
        verify(plugin.getRewardHandler()).giveReward(eq(user), any(), eq(second.getPath()), any());
    }
    @Test void optedOutFakeLegacyTargetedAndNonOwnerDeliveriesNeverCreateProgress() {
        event("october", "owner"); config.set("DateVoteMilestones.october.CountFakeVotes", false); var m = manager();
        m.accepted(user, "a", UUID.randomUUID(), time, false, true, true, false, false);
        m.accepted(user, "a", UUID.randomUUID(), time, true, true, false, false, false);
        m.accepted(user, "a", UUID.randomUUID(), time, true, true, true, true, false);
        when(plugin.getBungeeSettings().getServer()).thenReturn("other");
        m.accepted(user, "a", UUID.randomUUID(), time, true, true, true, false, false);
        assertFalse(Files.exists(root.resolve("date-vote-milestones")));
        verify(plugin.getRewardHandler(), never()).giveReward(any(), any(), anyString(), any());
    }
    @Test void configuredNetworkRejectsLocalVoteWithoutCanonicalNetworkMetadata() {
        event("october", "owner"); var m = manager();
        when(plugin.getBungeeSettings().isUseBungeecoord()).thenReturn(true);
        m.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false);
        assertFalse(Files.exists(root.resolve("date-vote-milestones")));
    }
    @Test void overlappingWindowsUseSameOriginalOccurrenceIndependently() {
        event("october", "owner"); event("festival", "owner"); var m = manager(); UUID occurrence = UUID.randomUUID();
        m.accepted(user, "a", occurrence, time, true, true, true, false, false);
        verify(plugin.getRewardHandler(), times(2)).giveReward(eq(user), any(), anyString(), any());
    }
    @Test void failedRewardAdmissionStaysReservedAndNeverAutomaticallyRepeats() throws Exception {
        event("october", ""); var m = manager();
        var handler = plugin.getRewardHandler();
        doThrow(new IllegalStateException("fixture submission failure")).when(handler).giveReward(any(), any(), anyString(), any());
        m.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false);
        m = manager(); m.accepted(user, "a", UUID.randomUUID(), time + 1, true, false, false, false, false);
        verify(plugin.getRewardHandler(), times(1)).giveReward(any(), any(), anyString(), any());
        var definition = DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
        var progress = new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player);
        assertEquals(2, progress.votes()); assertEquals(java.util.Set.of(1), progress.reservedAwards());
    }
    @Test void malformedDefinitionIsDisabledWithoutBreakingOtherDefinitions() {
        event("broken", ""); event("valid", ""); config.set("DateVoteMilestones.broken.Timezone", "No/SuchZone");
        var m = manager(); m.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false);
        verify(plugin.getRewardHandler()).giveReward(eq(user), any(), eq(rewardPath("valid")), any());
    }
    @Test void milestoneMustHaveCanonicalThresholdAndActualRewardSection() {
        event("a", ""); config.set("DateVoteMilestones.a.Milestones.01.Rewards.Messages.Player", "bad");
        assertThrows(IllegalArgumentException.class, () -> DateVoteMilestones.parse("a", config.getConfigurationSection("DateVoteMilestones.a")));
    }
    @Test void progressIsWorkerScheduledBoundedReadOnlyAndReloadFenced() {
        event("october", ""); var m = manager();
        UUID storageId = UUID.randomUUID();
        when(user.getJavaUUID()).thenReturn(storageId);
        m.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false);
        clearInvocations(plugin.getRewardHandler());
        var accountingBefore = accountingFiles(root.resolve("date-vote-milestones"));
        var playerEntity = mock(org.bukkit.entity.Player.class);
        when(playerEntity.getUniqueId()).thenReturn(player);
        when(playerEntity.getName()).thenReturn("Player");
        when(plugin.getVotingPluginUserManager().getVotingPluginUser(player, "Player")).thenReturn(user);
        when(playerEntity.isOnline()).thenReturn(true);
        when(playerEntity.hasPermission(anyString())).thenReturn(true);
        when(plugin.isEnabled()).thenReturn(true);
        java.util.Queue<Runnable> worker = new java.util.ArrayDeque<>(), entity = new java.util.ArrayDeque<>();
        var displayed = new java.util.ArrayList<com.bencodez.votingplugin.core.datemilestones.DateVoteProgressSnapshot>();
        java.util.function.BiConsumer<com.bencodez.votingplugin.core.datemilestones.DateVoteProgressSnapshot, java.util.function.BooleanSupplier> display
                = (view, current) -> { assertTrue(current.getAsBoolean()); displayed.add(view); };
        var timer = mock(java.util.concurrent.ScheduledExecutorService.class);
        when(plugin.getUserManager().getDataManager().getTimer()).thenReturn(timer);
        doAnswer(invocation -> { worker.add(invocation.getArgument(0)); return null; }).when(timer).execute(any(Runnable.class));
        try (var scheduler = mockStatic(com.bencodez.votingplugin.util.BukkitCompletionScheduler.class)) {
            scheduler.when(() -> com.bencodez.votingplugin.util.BukkitCompletionScheduler.run(eq(plugin), eq(playerEntity),
                    any(Runnable.class), any(Runnable.class), any(Runnable.class))).thenAnswer(invocation -> {
                        entity.add(invocation.getArgument(2)); return null;
                    });
            worker.add(() -> when(user.getJavaUUID()).thenReturn(storageId));
            when(user.getJavaUUID()).thenReturn(player); // Earlier ordered mutation has not yet run.
            DateVoteMilestonesAccess.progress(m, playerEntity, display); entity.remove().run();
            for (int i = 0; i < 100; i++) { DateVoteMilestonesAccess.progress(m, playerEntity, display); entity.remove().run(); }
            assertEquals(2, worker.size());
            verify(plugin, never()).getTimer();
            verify(plugin.getVotingPluginUserManager(), never()).getVotingPluginUser(any(UUID.class), anyString());
            worker.remove().run(); // The prior mutation must precede the progress lookup.
            assertTrue(displayed.isEmpty());
            assertEquals(accountingBefore, accountingFiles(root.resolve("date-vote-milestones")),
                    "Progress must preserve every accounting file; the lock file is coordination metadata");
            worker.remove().run(); assertEquals(1, entity.size());
            entity.remove().run(); assertEquals(1, displayed.size()); assertEquals(1, displayed.getFirst().events().getFirst().votes());
            verify(plugin.getRewardHandler(), never()).giveReward(any(), any(), anyString(), any());
            assertEquals(1, countPlayerRecords(root.resolve("date-vote-milestones")));
            assertEquals(accountingBefore, accountingFiles(root.resolve("date-vote-milestones")));
            clearInvocations(playerEntity);
            displayed.clear(); DateVoteMilestonesAccess.progress(m, playerEntity, display); entity.remove().run(); worker.remove().run();
            m.reload(); entity.remove().run();
            assertTrue(displayed.isEmpty());
            assertEquals(accountingBefore, accountingFiles(root.resolve("date-vote-milestones")));
        }
    }
    @Test void malformedSiteFilterDisablesOnlyThatDefinitionAndPreservesQueuedRewardHandles() {
        for (Object malformed : new Object[] {"SiteA", 42, java.util.Map.of("SiteA", true), java.util.List.of("SiteA", 42)}) {
            event("badfilter", ""); event("validfilter", "");
            config.set("DateVoteMilestones.badfilter.VoteSites", malformed);
            var manager = manager();
            assertThrows(IllegalArgumentException.class, () -> DateVoteMilestones.parse("badfilter", config.getConfigurationSection("DateVoteMilestones.badfilter")));
            var handles = org.mockito.ArgumentCaptor.forClass(com.bencodez.advancedcore.api.rewards.DirectlyDefinedReward.class);
            verify(plugin, atLeastOnce()).addDirectlyDefinedRewards(handles.capture());
            assertTrue(handles.getAllValues().stream().anyMatch(h -> h.getPath().contains(com.bencodez.votingplugin.core.datemilestones.DateVoteEvent.fileId("badfilter"))));
            manager.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false);
            verify(plugin.getRewardHandler(), never()).giveReward(eq(user), any(), contains(com.bencodez.votingplugin.core.datemilestones.DateVoteEvent.fileId("badfilter")), any());
            verify(plugin.getRewardHandler(), atLeastOnce()).giveReward(eq(user), any(), eq(rewardPath("validfilter")), any());
        }
    }
    @Test void absentEmptyAndExplicitStringSiteFiltersKeepTheirDocumentedScope() {
        event("filters", ""); var section = config.getConfigurationSection("DateVoteMilestones.filters");
        assertTrue(DateVoteMilestones.parse("filters", section).matches(time, "a", true, false, ""));
        section.set("VoteSites", java.util.List.of());
        assertTrue(DateVoteMilestones.parse("filters", section).matches(time, "b", true, false, ""));
        section.set("VoteSites", java.util.List.of("a"));
        var filtered = DateVoteMilestones.parse("filters", section);
        assertTrue(filtered.matches(time, "a", true, false, "")); assertFalse(filtered.matches(time, "b", true, false, ""));
    }

    private long countPlayerRecords(Path directory) {
        try (var files = Files.list(directory)) {
            return files.filter(p -> !p.getFileName().toString().equals("definitions.properties")
                    && !p.getFileName().toString().equals(".ledger.lock")).count();
        } catch (java.io.IOException failure) { throw new AssertionError(failure); }
    }
    private java.util.Map<String, String> accountingFiles(Path directory) {
        var result = new java.util.LinkedHashMap<String, String>();
        try (var files = Files.list(directory)) {
            for (var path : files.toList()) if (!path.getFileName().toString().equals(".ledger.lock"))
                result.put(path.getFileName().toString(), Files.readString(path));
        } catch (java.io.IOException failure) { throw new AssertionError(failure); }
        return result;
    }

    @Test void ownerEventAccountingIsBoundedDeferredAndPreservesCanonicalDeduplication() throws Exception {
        event("october", ""); var m = manager(); when(plugin.isEnabled()).thenReturn(true);
        var queue = new java.util.ArrayDeque<Runnable>();
        var timer = mock(java.util.concurrent.ScheduledExecutorService.class);
        when(plugin.getUserManager().getDataManager().getTimer()).thenReturn(timer);
        doAnswer(call -> { queue.add(call.getArgument(0)); return null; }).when(timer).execute(any(Runnable.class));
        UUID id = UUID.randomUUID();
        for (int i = 0; i < 65; i++) assertFalse(m.deferAccepted(user, "a", id, time, true, false, false, false, false));
        assertEquals(64, queue.size()); assertFalse(Files.exists(root.resolve("date-vote-milestones")));
        while (!queue.isEmpty()) queue.remove().run();
        var definition = DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
        assertEquals(1, new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player).votes());
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), anyString(), any());
        assertFalse(m.deferAccepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false));
        assertEquals(1, queue.size());
    }
    @Test void deferredOwnerAccountingDoesNotCrossReloadOrDisableAndRejectsWithoutDisk() {
        for (boolean reload : new boolean[] { false, true }) {
            event("october", ""); var m = manager(); when(plugin.isEnabled()).thenReturn(true);
            var queue = new java.util.ArrayDeque<Runnable>();
            var timer = mock(java.util.concurrent.ScheduledExecutorService.class);
            when(plugin.getUserManager().getDataManager().getTimer()).thenReturn(timer);
            doAnswer(call -> { queue.add(call.getArgument(0)); return null; }).when(timer).execute(any(Runnable.class));
            assertFalse(m.deferAccepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false));
            if (reload) m.reload(); else when(plugin.isEnabled()).thenReturn(false);
            queue.remove().run(); assertFalse(Files.exists(root.resolve("date-vote-milestones")));
            doThrow(new java.util.concurrent.RejectedExecutionException("fixture retired")).when(timer).execute(any(Runnable.class));
            assertFalse(m.deferAccepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false));
            assertFalse(Files.exists(root.resolve("date-vote-milestones")));
        }
    }
    @Test void disabledUnmatchedOptedOutFakeAndUnidentifiedProxyEventsNeedNoOwnerHandoff() {
        event("october", ""); config.set("DateVoteMilestones.october.CountFakeVotes", false); var m = manager();
        assertTrue(m.deferAccepted(user, "a", UUID.randomUUID(), time, false, false, false, false, false));
        assertTrue(m.deferAccepted(user, "a", UUID.randomUUID(), time, true, true, false, false, false));
        assertTrue(m.deferAccepted(user, "a", UUID.randomUUID(), 1L, true, false, false, false, false));
        config.set("DateVoteMilestones.october.Enabled", false); m.reload();
        assertTrue(m.deferAccepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false));
        assertFalse(Files.exists(root.resolve("date-vote-milestones")));
        verify(plugin.getUserManager().getDataManager().getTimer(), never()).execute(any(Runnable.class));
    }
    @Test void absentDateDefinitionsNeedNoOwnerThreadHandoffOrQuarantine() {
        var m = manager(); assertTrue(m.deferAccepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false));
        assertFalse(Files.exists(root.resolve("date-vote-milestones")));
        verify(plugin.getUserManager().getDataManager().getTimer(), never()).execute(any(Runnable.class));
    }

    @Test void testVotesCountByDefaultAndDeduplicateAcrossReloadWithoutChangingTheSeal() throws Exception {
        event("october", ""); var m = manager(); UUID occurrence = UUID.randomUUID();
        assertTrue(m.accepted(user, "a", occurrence, time, false, false, false, false, false));
        var definition = DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
        assertEquals(1, new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player).votes());
        m = manager();
        assertTrue(m.accepted(user, "a", occurrence, time, false, false, false, false, false));
        config.set("DateVoteMilestones.october.CountFakeVotes", false); m.reload();
        assertTrue(m.accepted(user, "a", UUID.randomUUID(), time, false, false, false, false, false));
        assertEquals(1, new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player).votes());
        assertTrue(m.accepted(user, "a", UUID.randomUUID(), time, true, false, false, false, false));
        assertEquals(2, new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player).votes());
        verify(plugin.getRewardHandler(), times(1)).giveReward(eq(user), any(), anyString(), any());
    }

    @Test void enabledTestCountingPreservesWindowSiteAndNetworkProvenanceGuards() {
        event("october", "owner"); config.set("DateVoteMilestones.october.VoteSites", java.util.List.of("a"));
        var m = manager();
        m.accepted(user, "other", UUID.randomUUID(), time, false, false, false, false, false);
        m.accepted(user, "a", UUID.randomUUID(), 1L, false, false, false, false, false);
        m.accepted(user, "a", UUID.randomUUID(), time, false, true, false, false, false);
        m.accepted(user, "a", UUID.randomUUID(), time, false, true, true, true, false);
        when(plugin.getBungeeSettings().isUseBungeecoord()).thenReturn(true);
        m.accepted(user, "a", UUID.randomUUID(), time, false, false, false, false, false);
        when(plugin.getBungeeSettings().getServer()).thenReturn("other");
        m.accepted(user, "a", UUID.randomUUID(), time, false, true, true, false, false);
        assertFalse(Files.exists(root.resolve("date-vote-milestones")));
        verify(plugin.getRewardHandler(), never()).giveReward(any(), any(), anyString(), any());
    }

    @Test void deferredTestVoteUsesTheSameWorkerAndRespectsRewardDisable() throws Exception {
        event("october", ""); var m = manager(); when(plugin.isEnabled()).thenReturn(true);
        when(plugin.getOptions().isProcessRewards()).thenReturn(false);
        var queue = new java.util.ArrayDeque<Runnable>();
        var timer = plugin.getUserManager().getDataManager().getTimer();
        doAnswer(call -> { queue.add(call.getArgument(0)); return null; })
                .when(timer).execute(any(Runnable.class));
        UUID occurrence = UUID.randomUUID();
        assertFalse(m.deferAccepted(user, "a", occurrence, time, false, false, false, false, false));
        assertFalse(Files.exists(root.resolve("date-vote-milestones")));
        queue.remove().run();
        var definition = DateVoteMilestones.parse("october", config.getConfigurationSection("DateVoteMilestones.october"));
        var progress = new DateVoteLedger(root.resolve("date-vote-milestones")).progress(definition, player);
        assertEquals(1, progress.votes()); assertEquals(java.util.Set.of(1), progress.deferredAwards());
        verify(plugin.getRewardHandler(), never()).giveReward(any(), any(), anyString(), any());
    }

    @Test void testVoteOptionRejectsAmbiguousNonBooleanConfiguration() {
        event("october", "");
        for (Object invalid : java.util.List.of("false", "true", 1, java.util.List.of(true))) {
            config.set("DateVoteMilestones.october.CountFakeVotes", invalid);
            assertThrows(IllegalArgumentException.class, () -> DateVoteMilestones.parse("october",
                    config.getConfigurationSection("DateVoteMilestones.october")));
        }
    }
}
