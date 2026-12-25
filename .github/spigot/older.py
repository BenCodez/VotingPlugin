"""An updated proxy must still deliver votes to a backend running the 7.1.1 release."""
import shutil
import time

from platforms import HOST, ROOT, database, download, install_backend, install_proxy, write

METHODS = ("REDIS", "MYSQL", "MQTT", "SOCKETS")
RELEASE = ("https://nexus.bencodez.com/repository/maven-releases/com/bencodez/"
           "votingplugin/7.1.1/votingplugin-7.1.1.jar")


def rewards(folder, name):
    # Debug output repeats each command, so count only the line the server printed.
    return (folder / "console.log").read_text(errors="replace").count(f"[Server] CI-older-{name}")


def backend(server, configure, verify, sites, method):
    root = ROOT / ("older-" + method)
    folder = root / "proxy"
    data, command = install_proxy(folder, False, ("alpha",))
    db = dict(database("older" + method.lower()), PublicKeyRetrieval=True)
    entry = dict(Host=HOST, Port=1298)
    write(data / "bungeeconfig.yml", dict(
        Database=db, BungeeMethod=method, ProxyServerName="proxy1", AllowUnJoined=True,
        OnlineMode=False, UUIDLookup=False, Debug=True, SendVotesToAllServers=True,
        WaitForUserOnline=False, BungeeManageTotals=True, PointsOnVote=3, BlockedServers=[],
        WhiteListedServers=["alpha"], BungeeServer=dict(Host=HOST, Port=1297),
        SpigotServers=dict(alpha=entry), Redis=dict(Host=HOST, Port=6379),
        MQTT=dict(ClientID="proxy", BrokerURL="tcp://127.0.0.1:1883"),
        AutomaticTimeChanges=dict(Day=False, Week=False, Month=False)))
    target = root / "alpha"
    settings, launch = install_backend(target, "paper", 25566, "1.21.8")
    shutil.copy(download(RELEASE, ROOT / "previous.jar"), target / "plugins/VotingPlugin.jar")
    configure(settings, db, dict(
        UseBungeecord=True, BungeeMethod=method, Server="alpha", BungeeDebug=True,
        Redis=dict(Host=HOST, Port=6379), BungeeServer=dict(Host=HOST, Port=1297, Name="proxy1"),
        MQTT=dict(BrokerURL="tcp://127.0.0.1:1883", ClientID="alpha"), SpigotServer=entry))
    write(settings / "VoteSites.yml", {"VoteSites": {site: dict(
        Enabled=True, Name=site, ServiceSite=site, VoteURL=f"https://example.invalid/{site}",
        VoteDelay=24, Rewards=dict(ForceOffline=True, Commands=[f"say CI-older-%player%-{site}"]))
        for site in sites}})
    votes = [("OldVoter", sites[0], 1), ("OldVoter", sites[1], 2), ("OtherVoter", sites[0], 1)]
    with server(folder, command, "Listening on", "shutdown", True) as proxy:
        if (data / "secretkey.key").exists():
            shutil.copy(data / "secretkey.key", settings)
        with server(target, launch) as old:
            if "Enabling VotingPlugin v7.1.1" not in (target / "console.log").read_text(errors="replace"):
                raise AssertionError("Expected a real 7.1.1 backend")
            for player, site, total in votes:
                proxy.send(f"votingpluginproxy vote {player} {site}")
                # The proxy and backend share a database, so correct totals do not
                # prove delivery. Only the reward shows that the vote arrived.
                deadline = time.monotonic() + 90
                while not rewards(target, f"{player}-{site}"):
                    if time.monotonic() > deadline:
                        raise TimeoutError(f"{site} vote for {player} never reached the 7.1.1 backend")
                    time.sleep(.3)
                verify(old, total, player)
            time.sleep(12)  # Long enough for a retried delivery to repeat a reward.
            for player, site, _ in votes:
                count = rewards(target, f"{player}-{site}")
                if count != 1:
                    raise AssertionError(f"Expected one {site} reward for {player}, got {count}")
    print("Updated proxy delivered to the 7.1.1 backend over", method)
