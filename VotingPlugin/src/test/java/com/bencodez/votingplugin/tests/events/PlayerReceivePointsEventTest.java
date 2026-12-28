package com.bencodez.votingplugin.tests.events;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;

import org.bukkit.Bukkit;
import org.bukkit.Server;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import com.bencodez.votingplugin.events.PlayerReceivePointsEvent;
import com.bencodez.votingplugin.user.VotingPluginUser;

/** Bukkit rejects an event whose async flag does not match the calling thread. */
class PlayerReceivePointsEventTest {
	private final VotingPluginUser user = mock(VotingPluginUser.class);

	@Test
	void defaultConstructorIsSynchronousOnTheServerThread() {
		try (MockedStatic<Bukkit> bukkit = mockStatic(Bukkit.class)) {
			bukkit.when(Bukkit::getServer).thenReturn(mock(Server.class));
			bukkit.when(Bukkit::isPrimaryThread).thenReturn(true);
			assertFalse(new PlayerReceivePointsEvent(user, 5).isAsynchronous());
		}
	}

	@Test
	void defaultConstructorStaysAsynchronousOnWorkerThreads() {
		try (MockedStatic<Bukkit> bukkit = mockStatic(Bukkit.class)) {
			bukkit.when(Bukkit::getServer).thenReturn(mock(Server.class));
			bukkit.when(Bukkit::isPrimaryThread).thenReturn(false);
			assertTrue(new PlayerReceivePointsEvent(user, 5).isAsynchronous());
		}
	}

	@Test
	void defaultConstructorStaysAsynchronousWithoutABukkitServer() {
		assertTrue(new PlayerReceivePointsEvent(user, 5).isAsynchronous());
	}

	@Test
	void explicitDispatchContextIsKept() {
		assertTrue(new PlayerReceivePointsEvent(user, 5, true).isAsynchronous());
		assertFalse(new PlayerReceivePointsEvent(user, 5, false).isAsynchronous());
	}
}
