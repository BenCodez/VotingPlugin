"""Follow single accepted votes from receipt to saved total, dispatch and reward effects.

Every synthetic voter gets one accepted vote, so its name identifies that vote in each log and row.
A lost vote is a missing effect. A duplicated vote is a second effect or a higher total.
"""
import base64
from contextlib import contextmanager
import os
import shutil
import subprocess
import time

from features import vote
from identity import sql, TABLE
from platforms import HOST, ROOT, database, download, install_backend, install_proxy, write
from rewards import Player, booted, client, install_clients
from smoke import configure, server

VERSION = "1.21.8"
SITE = "TraceSite"
POINTS = 10


def effects(name, **options):
    """Points between two commands, so a reward that stops halfway is noticed."""
    return dict(Commands=[f"say CI-{name}-before-%player%"], Points=POINTS,
                Rewards=dict(Commands=[f"say CI-{name}-after-%player%"], **options), **options)


def wait(description, check, timeout=60):
    deadline = time.monotonic() + timeout
    while not (value := check()):
        if time.monotonic() >= deadline:
            raise AssertionError(f"Timed out: {description}")
        time.sleep(.25)
    return value


def saved(schema, player, votes, points, queued=None):
    """One row with this total. Without `queued` the row's own reward queue is not checked."""
    query = (f"SELECT AllTimeTotal, Points, COALESCE(OfflineVotes, '') FROM {TABLE} "
             f"WHERE LOWER(PlayerName)=LOWER('{player.name}')")

    def matches():
        rows = [row.split("\t") for row in sql(schema, query)]
        return (len(rows) == 1 and [int(value or 0) if value != "NULL" else 0 for value in rows[0][:2]]
                == [votes, points] and (queued is None or rows[0][2] == queued))
    try:
        wait("saved vote", matches, 45)
    except AssertionError:
        raise AssertionError(f"{player.name}: expected {votes} votes, {points} points, queue {queued!r}; "
                             f"got {sql(schema, query)}") from None
    print("Verified saved vote", player.name, votes, points, repr(queued))


@contextmanager
def locked(schema):
    """Hold the vote table, so that no received vote can be saved. Yields the release."""
    with subprocess.Popen(["mysql", "-uroot", "--batch", "--skip-column-names", "--unbuffered", schema],
                          env=dict(os.environ, MYSQL_PWD="root"), stdin=subprocess.PIPE,
                          stdout=subprocess.PIPE, text=True) as session:
        session.stdin.write(f"LOCK TABLES {TABLE} WRITE; SELECT 'locked';\n")
        session.stdin.flush()
        if session.stdout.readline().strip() != "locked":
            raise AssertionError("The vote table was not locked")
        yield session.stdin.close


def standalone():
    """Real Votifier votes on one server, across a kill, a stop during processing and clean restarts."""
    root = ROOT / "accepted-votifier"
    db = database("accepted")
    data, command = install_backend(root / "server", "paper", 25566, VERSION)
    folder = root / "server"
    backend = folder, command, 25566
    configure(data, db, automatic=False)
    config = (data / "Config.yml").read_text().replace("PointsOnVote: 3", "PointsOnVote: 0")
    (data / "Config.yml").write_text(config)
    write(data / "VoteSites.yml", {"VoteSites": {SITE: dict(
        Enabled=True, Name=SITE, ServiceSite=SITE, VoteURL="https://example.invalid/", VoteDelay=24,
        WaitUntilVoteDelay=True, Rewards=effects("accepted"),
        WaitUntilVoteDelayRewards={"Commands": [f"say CI-refused-{part}-%player%" for part in ("before", "after")]})}})
    download("https://github.com/NuVotifier/NuVotifier/releases/download/v2.7.3/nuvotifier.jar",
             data.parent / "NuVotifier.jar")
    receiver = data.parent / "Votifier"
    receiver.mkdir()
    write(receiver / "config.yml", {"host": HOST, "port": 8192, "disable-v1-protocol": False,
                                    "forwarding": {"method": "none"}})
    clients = install_clients(root)
    live, queued, killed = Player("TraceLive"), Player("TraceQueued"), Player("TraceKilled")
    stopped = [Player(f"TraceStopped{i}") for i in range(12)]
    everyone = (live, queued, killed, *stopped)
    key = folder / "public.der"

    def receipts(player):
        line = f"Received a vote from service site '{SITE}' by player '{player.name}'!"
        return sum(log.read_text(errors="replace").count(line) for log in player.logs)

    def received(player, count):
        wait(f"receipt {count} of {player.name}", lambda: receipts(player) == count)

    def handed_over():
        file = data / "VotifierVoteQueue.yml"
        text = file.read_text(errors="replace") if file.exists() else ""
        return [player.name for player in stopped if player.name in text]

    with booted(backend, everyone) as console:
        key.write_bytes(base64.b64decode((receiver / "rsa/public.key").read_bytes()))
        with client(clients, backend, console, live):
            vote(key, live.name, SITE)
            received(live, 1)
            live.expect("accepted")
            saved(db["Database"], live, 1, POINTS, "")
            # The site repeats the vote. It is received again but not accepted again.
            vote(key, live.name, SITE)
            received(live, 2)
            live.expect("accepted", "refused")
            saved(db["Database"], live, 1, POINTS, "")
        vote(key, "Bad Name!", SITE)
        console.expect("Rejected vote with invalid Minecraft username")
        vote(key, "TraceRejected", "Bad`Site")
        console.expect("Rejected vote with invalid service site")
        # The rewards of an absent voter wait for the next login.
        for player in (queued, killed):
            vote(key, player.name, SITE)
            received(player, 1)
            saved(db["Database"], player, 1, 0, SITE)
            player.expect()
        console.simulate_outage()

    with booted(backend, everyone) as console:
        for player in (killed, queued):
            saved(db["Database"], player, 1, 0, SITE)
            with client(clients, backend, console, player):
                player.expect("accepted")
            saved(db["Database"], player, 1, POINTS, "")
        # None of these votes can be saved until the stopping server has put votes in its durable queue.
        with locked(db["Database"]) as release:
            for player in stopped:
                vote(key, player.name, SITE)
                received(player, 1)
            if early := handed_over():
                raise AssertionError(f"Votes were queued before the stop: {early}")
            console.send("stop")
            wait("votes in the durable queue", handed_over, 30)
            print("Durable queue while stopping:", handed_over())
            release()
            console.process.wait(timeout=60)

    with booted(backend, everyone) as console:
        for player in stopped:
            saved(db["Database"], player, 1, 0, SITE)
        for player in stopped[:3]:
            with client(clients, backend, console, player):
                player.expect("accepted")
        for player in (live, killed):
            with client(clients, backend, console, player):
                pass
        for player in (live, queued, killed, *stopped[:3]):
            saved(db["Database"], player, 1, POINTS, "")
        for player in stopped[3:]:
            saved(db["Database"], player, 1, 0, SITE)
    live.expect("accepted", "refused")
    for player in (queued, killed, *stopped[:3]):
        player.expect("accepted")
    if rows := sql(db["Database"], f"SELECT PlayerName FROM {TABLE} WHERE PlayerName IN ('Bad Name!', 'TraceRejected')"):
        raise AssertionError(f"Rejected votes were saved: {rows}")


def proxy():
    """Votes over sockets, with the backend and then the proxy killed around them."""
    root = ROOT / "accepted-proxy"
    db = dict(database("acceptedproxy"), PublicKeyRetrieval=True)
    data, launch = install_proxy(root / "proxy", False, ("alpha",))
    entry = dict(Host=HOST, Port=1298)
    write(data / "bungeeconfig.yml", dict(
        Database=db, BungeeMethod="SOCKETS", ProxyServerName="proxy1", AllowUnJoined=True,
        OnlineMode=False, UUIDLookup=False, Debug=True, SendVotesToAllServers=True,
        WaitForUserOnline=False, BungeeManageTotals=True, PointsOnVote=0, BlockedServers=[],
        WhiteListedServers=["alpha"], BungeeServer=dict(Host=HOST, Port=1297),
        SpigotServers=dict(alpha=entry), WaitUntilVoteDelay={SITE: dict(ServiceSite=SITE, VoteDelay=24)},
        AutomaticTimeChanges=dict(Day=False, Week=False, Month=False)))
    folder = root / "alpha"
    plugin, command = install_backend(folder, "paper", 25566, VERSION)
    backend = folder, command, 25566
    configure(plugin, db, dict(UseBungeecord=True, BungeeMethod="SOCKETS", Server="alpha", BungeeDebug=True,
                               BungeeServer=dict(Host=HOST, Port=1297, Name="proxy1"), SpigotServer=entry),
              automatic=False)
    write(plugin / "VoteSites.yml", {"VoteSites": {SITE: dict(
        Enabled=True, Name=SITE, ServiceSite=SITE, VoteURL="https://example.invalid/", VoteDelay=24,
        Rewards=effects("accepted", ForceOffline=True))}})
    delivered, waiting, late = (Player(f"Trace{name}") for name in ("Delivered", "Waiting", "Late"))
    everyone = (delivered, waiting, late)

    def send(console, player):
        console.send(f"votingpluginproxy vote {player.name} {SITE}")
        console.expect(f"Vote sent for {player.name} on {SITE}")

    def start():
        return server(root / "proxy", launch, "Listening on", "shutdown", True)

    with start() as front:
        if (data / "secretkey.key").exists():
            shutil.copy(data / "secretkey.key", plugin)
        with booted(backend, everyone) as console:
            send(front, delivered)
            console.expect(f"wire vote received from {delivered.name}/.* on {SITE}", timeout=90)
            delivered.expect("accepted", timeout=60)
            saved(db["Database"], delivered, 1, POINTS)
            # The site repeats the vote.
            send(front, delivered)
            for player, site, reason in (("Bad!Name", SITE, "Minecraft username"),
                                         ("TraceRejected", "Bad`Site", "service site")):
                front.send(f"votingpluginproxy vote {player} {site}")
                front.expect("Rejected vote with invalid " + reason)
            time.sleep(12)  # The proxy repeats unacknowledged deliveries every ten seconds.
            delivered.expect("accepted")
            saved(db["Database"], delivered, 1, POINTS)
            console.simulate_outage()
        # Accepted while the backend is gone, then the proxy is killed as well.
        send(front, waiting)
        saved(db["Database"], waiting, 1, 0)
        front.simulate_outage()

    with start() as front:
        send(front, late)
        saved(db["Database"], late, 1, 0)
        with booted(backend, everyone) as console:
            for player in (waiting, late):
                player.expect("accepted", timeout=120)
            time.sleep(12)
            for player in everyone:
                player.expect("accepted")
                saved(db["Database"], player, 1, POINTS)
    # Nothing is delivered again after both have been restarted cleanly.
    with start(), booted(backend, everyone):
        time.sleep(25)
        for player in everyone:
            player.expect("accepted")
            saved(db["Database"], player, 1, POINTS)
