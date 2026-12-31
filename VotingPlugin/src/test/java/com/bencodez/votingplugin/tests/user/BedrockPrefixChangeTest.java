package com.bencodez.votingplugin.tests.user;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoMoreInteractions;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.function.BiConsumer;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import com.bencodez.advancedcore.api.player.UuidLookup;
import com.bencodez.advancedcore.api.user.AdvancedCoreUser;
import com.bencodez.advancedcore.api.user.UserData;
import com.bencodez.advancedcore.api.user.UserManager;
import com.bencodez.simpleapi.sql.Column;
import com.bencodez.simpleapi.sql.data.DataValueString;
import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.user.BedrockPrefixChange;

class BedrockPrefixChangeTest {
	private static final UUID BEDROCK_ONE = new UUID(0L, 0x9000000001L);
	private static final UUID BEDROCK_TWO = new UUID(0L, 0x9000000002L);
	private static final UUID JAVA = UUID.fromString("11111111-2222-4333-8444-555555555555");

	private final VotingPluginMain plugin = mock(VotingPluginMain.class);
	private final UserManager users = mock(UserManager.class);
	private final UuidLookup lookup = mock(UuidLookup.class);
	private final Map<UUID, String> stored = new LinkedHashMap<>();
	private final Map<UUID, UserData> written = new LinkedHashMap<>();
	private MockedStatic<UuidLookup> lookupInstance;

	@BeforeEach
	void setUp() {
		lookupInstance = mockStatic(UuidLookup.class);
		lookupInstance.when(UuidLookup::getInstance).thenReturn(lookup);
		when(plugin.getUserManager()).thenReturn(users);
		doAnswer(call -> {
			BiConsumer<UUID, ArrayList<Column>> perUser = call.getArgument(0);
			for (Map.Entry<UUID, String> row : new LinkedHashMap<>(stored).entrySet()) {
				ArrayList<Column> columns = new ArrayList<>();
				columns.add(new Column("uuid", new DataValueString(row.getKey().toString())));
				if (row.getValue() != null) {
					columns.add(new Column("PlayerName", new DataValueString(row.getValue())));
				}
				perUser.accept(row.getKey(), columns);
			}
			return null;
		}).when(users).forEachUserKeys(any(), any());
		when(users.getUser(any(UUID.class), anyBoolean())).thenAnswer(call -> {
			UUID uuid = call.getArgument(0);
			AdvancedCoreUser user = mock(AdvancedCoreUser.class);
			UserData data = mock(UserData.class);
			when(user.getData()).thenReturn(data);
			doAnswer(write -> stored.put(uuid, write.getArgument(1))).when(data).setString(anyString(), anyString(),
					anyBoolean());
			written.put(uuid, data);
			return user;
		});
	}

	@AfterEach
	void tearDown() {
		lookupInstance.close();
	}

	@Test
	void changesOnlyTheNameOfBedrockPlayersWithTheOldPrefix() {
		UUID current = new UUID(0L, 3L);
		stored.put(BEDROCK_ONE, "_One");
		stored.put(BEDROCK_TWO, "_Two_");
		stored.put(current, ".Three");
		stored.put(JAVA, "_JavaPlayer");
		stored.put(new UUID(0L, 4L), null);

		BedrockPrefixChange.Result result = BedrockPrefixChange.apply(plugin, "_", ".");

		assertEquals(2, result.changed());
		assertEquals(List.of(), result.skipped());
		assertEquals(".One", stored.get(BEDROCK_ONE));
		assertEquals(".Two_", stored.get(BEDROCK_TWO));
		assertEquals(".Three", stored.get(current));
		assertEquals("_JavaPlayer", stored.get(JAVA));
		assertEquals(List.of(BEDROCK_ONE, BEDROCK_TWO), List.copyOf(written.keySet()));
		verify(written.get(BEDROCK_ONE)).setString("PlayerName", ".One", false);
		verifyNoMoreInteractions(written.get(BEDROCK_ONE));
	}

	@Test
	void replacesTheCachedNameSoVotesFindThePlayerWithoutARestart() {
		stored.put(BEDROCK_ONE, "_One");
		BedrockPrefixChange.apply(plugin, "_", ".");
		var order = org.mockito.Mockito.inOrder(lookup);
		order.verify(lookup).invalidate("_One");
		order.verify(lookup).invalidate(BEDROCK_ONE.toString());
		order.verify(lookup).cacheMapping(BEDROCK_ONE.toString(), ".One");
	}

	@Test
	void leavesAPlayerAloneWhenAnotherRecordHasTheNewName() {
		stored.put(BEDROCK_ONE, "_One");
		stored.put(JAVA, ".one");
		BedrockPrefixChange.Result result = BedrockPrefixChange.apply(plugin, "_", ".");
		assertEquals(0, result.changed());
		assertEquals(List.of("_One"), result.skipped());
		assertEquals("_One", stored.get(BEDROCK_ONE));
	}

	@Test
	void twoRecordsNeverEndUpWithTheSameName() {
		stored.put(BEDROCK_ONE, "_One");
		stored.put(BEDROCK_TWO, "_one");
		BedrockPrefixChange.Result result = BedrockPrefixChange.apply(plugin, "_", ".");
		assertEquals(1, result.changed());
		assertEquals(List.of("_one"), result.skipped());
	}

	@Test
	void runningItAgainChangesNothing() {
		stored.put(BEDROCK_ONE, "__One");
		assertEquals(1, BedrockPrefixChange.apply(plugin, "_", ".").changed());
		assertEquals(0, BedrockPrefixChange.apply(plugin, "_", ".").changed());
		assertEquals("._One", stored.get(BEDROCK_ONE));
	}

	@Test
	void changesOnlyTheCaseOfAPrefix() {
		stored.put(BEDROCK_ONE, "BE_One");
		BedrockPrefixChange.Result result = BedrockPrefixChange.apply(plugin, "BE_", "be_");
		assertEquals(1, result.changed());
		assertEquals(List.of(), result.skipped());
		assertEquals("be_One", stored.get(BEDROCK_ONE));
	}

	@Test
	void aCaseChangeStillSkipsANameUsedByAnotherRecord() {
		stored.put(BEDROCK_ONE, "BE_One");
		stored.put(JAVA, "be_One");
		BedrockPrefixChange.Result result = BedrockPrefixChange.apply(plugin, "BE_", "be_");
		assertEquals(List.of("BE_One"), result.skipped());
		assertEquals("BE_One", stored.get(BEDROCK_ONE));
	}

	@Test
	void rejectsPrefixesThatCannotBeToldApart() {
		stored.put(BEDROCK_ONE, "___One");
		for (String[] pair : new String[][] { { "", "." }, { "_", "" }, { "_", "_" }, { "_", "__" }, { "__", "_" } }) {
			assertThrows(IllegalArgumentException.class, () -> BedrockPrefixChange.apply(plugin, pair[0], pair[1]));
		}
		assertEquals("___One", stored.get(BEDROCK_ONE));
	}
}
