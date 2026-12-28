package com.bencodez.votingplugin.tests.servicesites;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.contains;
import static org.mockito.Mockito.RETURNS_DEEP_STUBS;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.net.ConnectException;
import java.net.http.HttpClient;
import java.util.List;

import org.bukkit.configuration.file.YamlConfiguration;
import org.junit.jupiter.api.Test;

import com.bencodez.votingplugin.VotingPluginMain;
import com.bencodez.votingplugin.servicesites.ServiceSiteHandler;

class ServiceSiteHandlerRefreshTest {
	private static VotingPluginMain plugin() {
		VotingPluginMain plugin = mock(VotingPluginMain.class, RETURNS_DEEP_STUBS);
		YamlConfiguration saved = new YamlConfiguration();
		saved.set("ServiceSites", List.of("Example - example.com"));
		when(plugin.getServerData().getData()).thenReturn(saved);
		return plugin;
	}

	private static ServiceSiteHandler refresh(VotingPluginMain plugin, Exception failure) throws Exception {
		HttpClient client = mock(HttpClient.class);
		doThrow(failure).when(client).send(any(), any());
		HttpClient.Builder builder = mock(HttpClient.Builder.class);
		when(builder.followRedirects(any())).thenReturn(builder);
		when(builder.connectTimeout(any())).thenReturn(builder);
		when(builder.build()).thenReturn(client);
		try (var http = mockStatic(HttpClient.class)) {
			http.when(HttpClient::newBuilder).thenReturn(builder);
			return new ServiceSiteHandler(plugin);
		}
	}

	@Test
	void unreachableListIsOneDebugLineAndKeepsSavedEntries() throws Exception {
		VotingPluginMain plugin = plugin();
		ServiceSiteHandler handler = refresh(plugin, new ConnectException("offline"));

		assertEquals("example.com", handler.match("Example"));
		verify(plugin, never()).debug(any(Throwable.class));
		verify(plugin).debug(contains("offline"));
	}

	@Test
	void unexpectedFailureKeepsItsStackTrace() throws Exception {
		VotingPluginMain plugin = plugin();
		IllegalStateException failure = new IllegalStateException("unexpected");
		refresh(plugin, failure);

		verify(plugin).debug(failure);
		verify(plugin, never()).debug(anyString());
	}
}
