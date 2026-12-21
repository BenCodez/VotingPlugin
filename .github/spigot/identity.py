"""Check persisted identities on disposable standalone and Redis networks."""
from contextlib import ExitStack
import hashlib
import os
import subprocess
import uuid

from platforms import HOST, ROOT, database, install_backend, install_proxy, write

ONLINE_PLAYER = "OnlineVoter"
ONLINE_ID = uuid.UUID("78b3b488-9a9a-4f93-9f44-cb7d7b3d2092")
TABLE = "VotingPlugin_Users"


def sql(schema, statement):
    return subprocess.check_output(
        ["mysql", "-uroot", "--batch", "--skip-column-names", schema, "-e", statement],
        env=dict(os.environ, MYSQL_PWD="root"), text=True).splitlines()


def check_row(schema, player, expected, votes, points):
    # Include both name and UUID to catch an extra offline alias or a renamed row.
    rows = sql(schema, f"SELECT UUID, AllTimeTotal, Points FROM {TABLE} "
                       f"WHERE LOWER(PlayerName)=LOWER('{player}') OR UUID='{expected}'")
    if rows != [f"{expected}\t{votes}\t{points}"]:
        raise AssertionError(f"{schema}: expected one {player}/{expected} row "
                             f"with {votes} votes and {points} points, got {rows}")
    print("Verified persisted identity", schema, player, expected, votes, points)


def run(suite, server, configure, verify, offline_player):
    network = suite != "standalone"
    source = "vpredis" if network else "standalone"
    # The previous offline stage has completed both boots and released its DB.
    name = ("OfflinePlayer:" + offline_player.lower()).encode()
    offline_id = uuid.UUID(bytes=hashlib.md5(name, usedforsecurity=False).digest(), version=3)
    check_row(source, offline_player, offline_id, 2, 6 if network else 7)

    # Start with a known account, independent of external profile lookups. Clone
    # only the plugin-created schema, never the offline rows or cached profiles.
    db = database("onlineusers")
    schema = db["Database"]
    sql(schema, f"CREATE TABLE {TABLE} LIKE {source}.{TABLE}")
    sql(schema, f"INSERT INTO {TABLE} (UUID,PlayerName,AllTimeTotal,Points) "
                f"VALUES ('{ONLINE_ID}','{ONLINE_PLAYER}',4,13)")
    root = ROOT / "online"
    names = ["alpha", "beta"] if network else ["alpha"]
    if network:
        bungee = suite == "bungee"
        data, proxy_cmd = install_proxy(root / "proxy", bungee, names, online=True)
        write(data / "bungeeconfig.yml", dict(
            Database=db, BungeeMethod="REDIS", ProxyServerName="proxy1", AllowUnJoined=True,
            OnlineMode=True, UUIDLookup=False, Debug=True, SendVotesToAllServers=True,
            WaitForUserOnline=False, BungeeManageTotals=True, PointsOnVote=3, BlockedServers=[],
            WhiteListedServers=names, Redis=dict(Host=HOST, Port=6379),
            AutomaticTimeChanges=dict(Day=False, Week=False, Month=False)))
    launches = []
    for index, name in enumerate(names):
        folder = root / name
        # The front end owns authentication. Proxied Paper stays offline on loopback.
        data, cmd = install_backend(folder, "paper", 25566 + index, "26.4.1", online=not network)
        settings = dict(UseBungeecord=True, BungeeMethod="REDIS", Server=name, BungeeDebug=True,
                        Redis=dict(Host=HOST, Port=6379)) if network else None
        configure(data, db, settings, automatic=False, online=True)
        launches.append((folder, cmd))

    for index, site in enumerate(("FirstSite", "SecondSite")):
        with ExitStack() as stack:
            if network:
                proxy = stack.enter_context(server(root / "proxy", proxy_cmd, "Listening on",
                                                   "end" if bungee else "shutdown"))
                proxy.expect("Checking status with method: REDIS", "votingpluginproxy status")
            backends = [stack.enter_context(server(folder, cmd)) for folder, cmd in launches]
            for backend in backends:
                verify(backend, 4 + index, ONLINE_PLAYER, 13 + 3 * index)
            if network:
                proxy.send(f"votingpluginproxy vote {ONLINE_PLAYER} {site} {uuid.uuid4()}")
                proxy.expect(f"Vote sent for {ONLINE_PLAYER} on {site}")
                for backend in backends:
                    backend.expect(f"wire vote received from {ONLINE_PLAYER}/{ONLINE_ID} on {site}", timeout=90)
            else:
                backends[0].send(f"adminvote vote {ONLINE_PLAYER} {site}")
            for backend in backends:
                verify(backend, 5 + index, ONLINE_PLAYER, 16 + 3 * index)
        check_row(schema, ONLINE_PLAYER, ONLINE_ID, 5 + index, 16 + 3 * index)
