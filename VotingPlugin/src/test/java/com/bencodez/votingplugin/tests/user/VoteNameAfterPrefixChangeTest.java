package com.bencodez.votingplugin.tests.user;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.util.UUID;

import org.junit.jupiter.api.Test;

import com.bencodez.advancedcore.AdvancedCoreConfigOptions;
import com.bencodez.advancedcore.api.user.UserData;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.events.PlayerVoteEvent;
import com.bencodez.votingplugin.listeners.PlayerVoteListener;
import com.bencodez.votingplugin.user.VotingPluginUser;
import com.bencodez.votingplugin.votesites.VoteSite;

/** A proxy vote can still carry the name a Bedrock player had before the prefix changed. */
class VoteNameAfterPrefixChangeTest {
	private static final UUID BEDROCK = new UUID(0L, 0x9000000002L);
	private static final UUID JAVA = UUID.fromString("11111111-2222-4333-8444-555555555555");

	@Test
	void anOldPrefixDoesNotReplaceTheStoredName() throws Exception {
		verify(vote(BEDROCK, ".Early", "_Early"), never()).setString(eq("PlayerName"), anyString(), anyBoolean());
	}

	@Test
	void aNewPrefixReplacesAnOldStoredName() throws Exception {
		verify(vote(BEDROCK, "_Early", ".Early")).setString("PlayerName", ".Early", true);
	}

	@Test
	void aMissingNameIsStored() throws Exception {
		verify(vote(BEDROCK, null, ".Early")).setString("PlayerName", ".Early", true);
	}

	@Test
	void aJavaRenameIsStillStored() throws Exception {
		verify(vote(JAVA, "OldName", "NewName")).setString("PlayerName", "NewName", true);
	}

	private UserData vote(UUID uuid, String storedName, String voteName) throws Exception {
		VotingPluginMain plugin = mock(VotingPluginMain.class, org.mockito.Mockito.RETURNS_DEEP_STUBS);
		AdvancedCoreConfigOptions options = mock(AdvancedCoreConfigOptions.class);
		when(plugin.getOptions()).thenReturn(options);
		when(options.getBedrockPlayerPrefix()).thenReturn(".");
		UserData data = mock(UserData.class);
		when(data.hasData()).thenReturn(true);
		when(data.getString(eq("PlayerName"), any())).thenReturn(storedName);
		VotingPluginUser user = mock(VotingPluginUser.class, CALLS_REAL_METHODS);
		Field field = VotingPluginUser.class.getDeclaredField("plugin");
		field.setAccessible(true);
		field.set(user, plugin);
		user.setPlayerName(voteName);
		doReturn(data).when(user).getData();
		doReturn(uuid).when(user).getJavaUUID();
		doReturn(uuid.toString()).when(user).getUUID();
		doNothing().when(user).cache();

		// Run the native vote adapter that both direct and proxy votes go through.
		Class<?> operations = null;
		for (Class<?> nested : PlayerVoteListener.class.getDeclaredClasses()) {
			for (var method : nested.getDeclaredMethods()) {
				if (method.getName().equals("updateName")) operations = nested;
			}
		}
		var constructor = operations.getDeclaredConstructors()[0];
		constructor.setAccessible(true);
		Object[] arguments = new Object[constructor.getParameterCount()];
		for (int i = 0; i < arguments.length; i++) {
			Class<?> type = constructor.getParameterTypes()[i];
			if (type.isInstance(plugin)) arguments[i] = plugin;
			else if (type == PlayerVoteEvent.class) arguments[i] = mock(PlayerVoteEvent.class);
			else if (type == VoteSite.class) arguments[i] = mock(VoteSite.class);
			else if (type == PlayerVoteListener.class) arguments[i] = new PlayerVoteListener(plugin);
		}
		Object adapter = constructor.newInstance(arguments);
		var updateName = operations.getDeclaredMethod("updateName", VotingPluginUser.class);
		updateName.setAccessible(true);
		updateName.invoke(adapter, user);
		return data;
	}
}
