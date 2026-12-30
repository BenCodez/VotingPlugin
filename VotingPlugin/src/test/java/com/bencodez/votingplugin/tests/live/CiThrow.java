package com.bencodez.votingplugin.tests.live;

/**
 * Test plugin for .github/spigot/rewards.py, which compiles and installs it.
 * /cithrow NAME throws the first time, like a broken third-party command.
 */
public final class CiThrow extends org.bukkit.plugin.java.JavaPlugin {
    @Override
    public boolean onCommand(org.bukkit.command.CommandSender sender, org.bukkit.command.Command command,
            String label, String[] args) {
        getLogger().info("CI-throw-attempt " + args[0]);
        if (new java.io.File(getDataFolder(), args[0]).mkdirs()) {
            throw new IllegalStateException("CI command failed for " + args[0]);
        }
        return true;
    }
}
