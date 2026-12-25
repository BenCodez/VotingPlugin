package com.bencodez.votingplugin.tests.support;

import java.io.IOException;
import java.net.InetSocketAddress;
import java.net.ServerSocket;
import java.net.Socket;

/** A port whose listener just closed after serving a connection, as after a quick server restart. */
public final class RecentlyUsedPort {
    private RecentlyUsedPort() { }

    public static int create() throws IOException {
        try (ServerSocket listener = new ServerSocket()) {
            listener.bind(new InetSocketAddress("127.0.0.1", 0));
            try (Socket client = new Socket("127.0.0.1", listener.getLocalPort())) {
                // Closing the accepted side first leaves its old connection waiting on this port.
                listener.accept().close();
                client.getInputStream().read();
            }
            return listener.getLocalPort();
        }
    }
}
