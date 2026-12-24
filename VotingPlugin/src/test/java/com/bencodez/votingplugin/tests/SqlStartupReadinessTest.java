package com.bencodez.votingplugin.tests;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.Mockito.*;

import com.bencodez.advancedcore.api.user.userstorage.mysql.MySQL;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.config.Config;
import com.bencodez.votingplugin.integration.votifier.VotifierIntegration;
import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.util.List;
import org.bukkit.command.Command;
import org.bukkit.command.CommandSender;
import org.bukkit.configuration.file.YamlConfiguration;
import org.junit.jupiter.api.Test;

class SqlStartupReadinessTest {
    @Test void bundledConfigOptsInOnlyWhenMysqlIsSelected() throws Exception {
        try (var stream = VotingPluginMain.class.getResourceAsStream("/Config.yml")) {
            assertNotNull(stream);
            YamlConfiguration yaml = YamlConfiguration.loadConfiguration(new InputStreamReader(stream, StandardCharsets.UTF_8));
            Config config = mock(Config.class, CALLS_REAL_METHODS);
            doReturn(yaml).when(config).getData();
            assertFalse(config.isSqlStartupRecoveryEnabled());
            yaml.set("DataStorage", "MYSQL");
            assertTrue(config.isSqlStartupRecoveryEnabled());
            assertEquals(List.of(5, 10, 30, 60, 300), yaml.getIntegerList("Database.AutoReconnect.RetryDelays"));
            assertEquals(-1, yaml.getInt("Database.AutoReconnect.MaxRetries"));
            assertTrue(yaml.getBoolean("Database.AutoReconnect.LogRecovery"));
            yaml.set("Database.AutoReconnect.Enabled", false);
            assertFalse(config.isSqlStartupRecoveryEnabled());
            yaml.set("Database.AutoReconnect", null);
            assertFalse(config.isSqlStartupRecoveryEnabled());
        }
    }

    @Test void commandsWaitAndVoteIngressOnlyStartsAfterStorageRecovery() throws Exception {
        VotingPluginMain plugin = mock(VotingPluginMain.class, CALLS_REAL_METHODS);
        var waiting = VotingPluginMain.class.getDeclaredField("waitingForUserStorage");
        waiting.setAccessible(true);
        waiting.setBoolean(plugin, true);
        CommandSender sender = mock(CommandSender.class);
        Command vote = mock(Command.class);
        assertTrue(plugin.onCommand(sender, vote, "vote", new String[0]));
        verify(sender).sendMessage(contains("waiting for its user database"));
        assertThrows(IllegalStateException.class, plugin::onPostLoad);
        assertNull(plugin.getVoteTimer());
        assertTrue(waiting.getBoolean(plugin));

        // Stop at Votifier detection so this test never registers a real listener.
        RuntimeException reachedDetection = new RuntimeException("reached Votifier detection");
        doReturn(mock(MySQL.class)).when(plugin).getMysql();
        try (var detectors = mockConstruction(VotifierIntegration.class, (detector, context) ->
                doThrow(reachedDetection).when(detector).detect())) {
            assertSame(reachedDetection, assertThrows(RuntimeException.class, plugin::onPostLoad));
            assertFalse(waiting.getBoolean(plugin));
            assertNotNull(plugin.getVoteTimer());
            verify(detectors.constructed().get(0)).detect();
        } finally {
            if (plugin.getVoteTimer() != null) plugin.getVoteTimer().shutdownNow();
        }
    }
}
