package com.bencodez.votingplugin.tests.topvoter;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.Mockito.*;

import java.lang.reflect.Constructor;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.sql.Statement;
import java.util.LinkedHashMap;
import java.util.UUID;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import com.bencodez.advancedcore.api.time.TimeChangeTransition;
import com.bencodez.advancedcore.api.user.userstorage.mysql.MySQL;
import com.bencodez.votingplugin.topvoter.TopVoter;
import com.bencodez.votingplugin.topvoter.TopVoterHandler;
import com.bencodez.votingplugin.topvoter.TopVoterPlayer;

class SharedPeriodResetTest {
	@Test
	void archivedAwardsUseTheSameRankingLimitAsLiveBoards() throws Exception {
		Method rank = TopVoterHandler.class.getDeclaredMethod("rankedBoard", LinkedHashMap.class, int.class);
		rank.setAccessible(true);
		LinkedHashMap<TopVoterPlayer, Integer> board = new LinkedHashMap<>();
		board.put(new TopVoterPlayer(UUID.randomUUID(), "Second", 1L), 2);
		TopVoterPlayer winner = new TopVoterPlayer(UUID.randomUUID(), "First", 2L);
		board.put(winner, 3);
		board.put(new TopVoterPlayer(UUID.randomUUID(), "Third", 3L), 1);
		assertEquals(java.util.Collections.singletonMap(winner, 3), rank.invoke(null, board, 1));
		assertEquals(3, ((LinkedHashMap<?, ?>) rank.invoke(null, board, 0)).size());
	}


	@Test
	void unconfirmedConversionFailsBeforeClaimAndRetryReusesLocalReceipt(@TempDir Path folder) throws Exception {
		Class<?> type = Class.forName("com.bencodez.votingplugin.topvoter.SharedPeriodReset");
		Constructor<?> constructor = type.getDeclaredConstructor();
		constructor.setAccessible(true);
		Class<?> options = Class.forName(type.getName() + "$Options");
		Method apply = type.getDeclaredMethod("begin", MySQL.class, Path.class, TopVoter.class,
				TimeChangeTransition.class, options);
		Method completed = type.getDeclaredMethod("completedLocally", Path.class, TopVoter.class,
				TimeChangeTransition.class);
		apply.setAccessible(true);
		completed.setAccessible(true);

		TimeChangeTransition transition = mock(TimeChangeTransition.class);
		TimeChangeTransition.Lease lease = mock(TimeChangeTransition.Lease.class);
		when(transition.getId()).thenReturn("first");
		when(transition.retain()).thenReturn(lease);
		MySQL table = mock(MySQL.class, RETURNS_DEEP_STUBS);
		Connection connection = mock(Connection.class);
		when(table.getMysql().getConnectionManager().getConnection()).thenReturn(connection);
		when(table.getTableName()).thenReturn("VotingPlugin_Users");
		Statement schema = mock(Statement.class);
		when(connection.createStatement()).thenReturn(schema);
		when(table.qi("VotingPlugin_Users")).thenReturn("`VotingPlugin_Users`");
		PreparedStatement engine = mock(PreparedStatement.class);
		ResultSet rows = mock(ResultSet.class);
		when(connection.prepareStatement(startsWith("SELECT e.TRANSACTIONS"))).thenReturn(engine);
		when(engine.executeQuery()).thenReturn(rows);
		when(rows.next()).thenReturn(true, false, true, false);
		when(rows.getString(1)).thenReturn("NO");
		when(rows.getString(2)).thenReturn("MyISAM");

		Object original = constructor.newInstance();
		InvocationTargetException failure = assertThrows(InvocationTargetException.class,
				() -> apply.invoke(original, table, folder, TopVoter.Weekly, transition, null));
		assertInstanceOf(SQLException.class, failure.getCause().getCause());
		verify(lease).fail(any(SQLException.class));
		verify(schema).executeUpdate("ALTER TABLE `VotingPlugin_Users` ENGINE=InnoDB");
		verify(connection, never()).setAutoCommit(false);
		verify(connection, never()).commit();

		assertEquals(false, completed.invoke(original, folder, TopVoter.Weekly, transition));
		Method finish = type.getDeclaredMethod("finish", Path.class, TopVoter.class, TimeChangeTransition.class);
		finish.setAccessible(true);
		finish.invoke(original, folder, TopVoter.Weekly, transition);
		Object restarted = constructor.newInstance();
		assertEquals(true, completed.invoke(restarted, folder, TopVoter.Weekly, transition));
		assertEquals(false, completed.invoke(constructor.newInstance(), folder.resolve("beta"), TopVoter.Weekly, transition));
		Path receipt = folder.resolve("rollover-Weekly.completed");
		Files.setLastModifiedTime(receipt, FileTime.fromMillis(1000000000000L));
		FileTime before = Files.getLastModifiedTime(receipt);
		assertEquals("SKIP", apply.invoke(restarted, table, folder, TopVoter.Weekly, transition, null).toString());
		assertEquals(before, Files.getLastModifiedTime(receipt));
		verify(schema).executeUpdate("ALTER TABLE `VotingPlugin_Users` ENGINE=InnoDB");
		verify(connection, never()).setAutoCommit(false);
		// A memory-only completion must still become durable before retrying SQL.
		Files.delete(receipt);
		assertEquals(true, completed.invoke(restarted, folder, TopVoter.Weekly, transition));
		assertEquals("SKIP", apply.invoke(restarted, table, folder, TopVoter.Weekly, transition, null).toString());
		assertEquals("first", Files.readString(receipt));
		when(transition.getId()).thenReturn("next");
		assertEquals(false, completed.invoke(restarted, folder, TopVoter.Weekly, transition));
	}
}
