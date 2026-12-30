"""Live integration checks. Run only in a disposable directory with VotingPlugin.jar."""
import base64
import errno
import json
import os
import re
import shutil
import signal
import socket
import sqlite3
import subprocess
import sys
import time
import traceback
import uuid

from contextlib import ExitStack, closing, contextmanager

import yaml

import control
import features
import identity
import older
import rollovers

from platforms import HOST, ROOT, database, download, install_backend, install_proxy, write

PLAYER = "SmokeVoter"
RECOVERY_PLAYER = "RecoveryVoter"
RECOVERY_WIRE = rf"wire vote received from {RECOVERY_PLAYER}/.* on FirstSite"
SITES = ("FirstSite", "SecondSite")
ERROR = re.compile(r"(?:ERROR|SEVERE)\]:?\s*\[VotingPlugin\]|Detected yml error|"
                   r"Scheduled NeoForge reward replay failed|NeoForge shutdown failed|"
                   r"Error occurred while (?:enabling|disabling) VotingPlugin", re.I)


SQL_PAUSE = "Startup paused, retrying"
HTTP_RECOVERY = "Retaining HTTP transport until persisted deliveries are acknowledged"


class Console:
    def __init__(self, process, stream, recovering=False):
        self.recovering = recovering
        self.process = process
        self.expected_exit = 0
        self.stream = stream
        self.partial = ""
        self.recovery_seen = False
        self.sql_pause_seen = False

    def simulate_outage(self, journal=None):
        # Graceful shutdown advertises BackendStopped and prevents a new
        # vote from reaching the HTTP queue. Stop only this disposable JVM.
        if self.process.poll() is not None:
            raise RuntimeError("Backend exited before the simulated outage")
        # A delivery killed while its callback is RUNNING is never replayed or
        # acknowledged, by design. Freeze the JVM and kill it between deliveries.
        deadline = time.monotonic() + 30
        while journal:
            try:
                self.process.send_signal(signal.SIGSTOP)
                os.waitid(os.P_PID, self.process.pid, os.WSTOPPED)
                if not any(journal.glob("*.running")):
                    self.process.kill()
                    break
            except BaseException:
                # Never leave a frozen JVM for the normal shutdown path.
                self.process.send_signal(signal.SIGCONT)
                raise
            self.process.send_signal(signal.SIGCONT)
            if time.monotonic() >= deadline:
                raise TimeoutError("A delivery stayed RUNNING before the simulated outage")
            time.sleep(.05)
        self.process.kill()
        if self.process.wait(timeout=30) != -signal.SIGKILL:
            raise RuntimeError("Unexpected backend exit during outage")
        self.expected_exit = -signal.SIGKILL

    def send(self, command):
        self.process.stdin.write(command + "\n")
        self.process.stdin.flush()

    def read(self):
        self.partial += self.stream.readline()
        if not self.partial.endswith("\n"):
            return ""
        line = re.sub(r"\x1b\[[0-9;]*m|§.", "", self.partial).strip()
        self.partial = ""
        if re.search(SQL_PAUSE, line, re.I):
            self.sql_pause_seen = True
        # A recovered vote can precede the server's ready line.
        if re.search(RECOVERY_WIRE, line, re.I):
            self.recovery_seen = True
        # The proxy emits this one startup notice at SEVERE on a durable restart.
        if self.recovering and line.endswith(HTTP_RECOVERY):
            print(HTTP_RECOVERY)
            return line
        if ERROR.search(line) or "Disabling VotingPlugin" in line:
            raise RuntimeError("Plugin failed or disabled")
        return line

    def expect(self, pattern, query=None, timeout=45):
        deadline = time.monotonic() + timeout
        retry = 0
        while time.monotonic() < deadline:
            if self.process.poll() is not None:
                raise RuntimeError(f"Early exit {self.process.returncode}")
            if query and time.monotonic() >= retry:
                self.send(query)
                retry = time.monotonic() + 4
            line = self.read()
            if not line:
                time.sleep(.1)
                continue
            match = re.search(pattern, line, re.I)
            if match:
                return match
        raise TimeoutError(pattern)


@contextmanager
def server(folder, command, ready=r"Done \(", stop="stop", private=False, recovering=False):
    path = folder / "console.log"
    if path.exists():
        path.rename(folder / "first-boot.log")
    print("Starting", folder)
    with path.open("wb") as output, path.open(errors="replace") as stream, subprocess.Popen(
        command, cwd=folder, stdin=subprocess.PIPE, stdout=output, stderr=subprocess.STDOUT,
        text=True,
    ) as proc:
        console = Console(proc, stream, recovering)
        try:
            try:
                console.expect(ready, timeout=210)
                console.recovering = False
                yield console
            finally:
                if proc.poll() is None:
                    try:
                        console.send(stop)
                        proc.wait(timeout=60)
                    except (BrokenPipeError, subprocess.TimeoutExpired):
                        proc.kill()
                        proc.wait()
                        raise
            if proc.returncode != console.expected_exit or any(ERROR.search(line) for line in stream):
                raise RuntimeError(f"Unclean shutdown {folder}")
        except BaseException:
            lines = path.read_text(errors="replace").splitlines()
            if private:
                # Enrollment codes must never enter the Actions log.
                lines = [line for line in lines if re.search(r'ERROR|Exception|SEVERE', line)
                         and len(line) < 200 and 'code' not in line.lower()]
            for line in lines[-65:]:
                print(folder.name, line)
            raise


def configure(data, db=None, proxy=None, *, automatic=True, online=False):
    config = dict(DataStorage="MYSQL" if db else "SQLITE", OnlineMode=online,
                  AllowUnjoined=True, CountFakeVotes=True, PointsOnVote=3,
                  AddTotals=True, AddTotalsOffline=True, DisableUpdateChecking=True,
                  DebugLevel="EXTRA" if proxy else "NONE",
                  Format={"Commands": {"Vote": {
                      "Total": ["CI-total %player% %AllTimeTotal%"],
                      "Points": "CI-points %Player% %Points%"}}})
    if not automatic:
        config["AutomaticTimeChanges"] = dict(Day=False, Week=False, Month=False)
    if proxy and proxy["Server"] == "neoforge":
        # Keep the fixture inside NeoForge's supported replay subset.
        config.update(CloseInventoryOnVote=False, UseVoteStreaks=False,
                      VoteBroadcast={"Type": "NONE"})
        write(data / "SpecialRewards.yml", {"VoteParty": {"Enabled": False}})
    if db:
        config["Database"] = db
    write(data / "Config.yml", config)
    sites = {site: dict(Enabled=True, Name=site, ServiceSite=site,
                        VoteURL=f"https://example.invalid/{site}", VoteDelay=24)
             for site in SITES}
    if proxy and proxy["Server"] == "neoforge":
        for site in sites.values():
            site.update(ForceOffline=True, Rewards={"Commands": ["say CI-Reward-%player%-%ServiceSite%"]})
    write(data / "VoteSites.yml", {"VoteSites": sites})
    if proxy:
        write(data / "BungeeSettings.yml", proxy)


def verify(console, votes, player=PLAYER, points=None):
    if points is None:
        points = votes * 3
    console.expect(rf"CI-total {player} {votes}$", f"vote total {player}")
    console.expect(rf"CI-points {player} {points}$", f"vote points {player}")
    print(f"Verified {player}: {votes} votes, {points} points")


def legacy_config(data):
    # Load the actual 7.1.1 defaults with only the CI identity and output overrides.
    sample = download(
        "https://raw.githubusercontent.com/BenCodez/VotingPlugin/"
        "39f4717f363beb1d338b353a060630eba6b60cbb/VotingPlugin/src/main/resources/Config.yml",
        ROOT / "config-7.1.1.yml",
        "306949f33cfa7d870f24037d40ca700fe5fe6544b672a5e74d1f6651ffcea65f")
    previous = yaml.safe_load(sample.read_text())
    path = data / "Config.yml"
    current = yaml.safe_load(path.read_text())
    for key in ("OnlineMode", "AllowUnjoined", "DisableUpdateChecking", "PointsOnVote"):
        previous[key] = current[key]
    previous["Format"]["Commands"]["Vote"].update(current["Format"]["Commands"]["Vote"])
    write(path, previous)


def startup_recovery(kind, version):
    # Only the GitHub-hosted disposable runner owns the service used by this fixture.
    if os.environ.get("RECOVERY_RUNNER") != "github-hosted":
        raise RuntimeError("Startup outage check requires a disposable GitHub-hosted MySQL service")
    folder = ROOT / (kind + "-startup")
    data, cmd = install_backend(folder, kind, 25566, version)
    db = database(kind + "startup")
    # A MySQL restart clears cached authentication. Match the existing MYSQL
    # transport outage fixture on this disposable loopback database only.
    db.update(PublicKeyRetrieval=True, AutoReconnect=dict(Enabled=True, RetryDelays=[2], MaxRetries=90))
    configure(data, db)

    def mysql(action):
        subprocess.run(["sudo", "systemctl", action, "mysql"], check=True, timeout=60)

    try:
        mysql("stop")
        with server(folder, cmd) as backend:
            if not backend.sql_pause_seen:
                backend.expect(SQL_PAUSE, timeout=90)
            backend.expect("waiting for its user database", "vote total " + PLAYER)
            mysql("start")
            wait_for_sockets({3306}, listening=True)
            backend.expect("SQL user storage recovered after", timeout=90)
            backend.send(f"adminvote vote {PLAYER} FirstSite")
            verify(backend, 1)
    finally:
        mysql("start")
    # The same data must be available on the first successful attempt after restart.
    with server(folder, cmd) as backend:
        verify(backend, 1)


def standalone(kind, storage, version):
    folder = ROOT / (kind + storage)
    data, cmd = install_backend(folder, kind, 25566, version)
    configure(data, database("standalone") if storage == "mysql" else None)
    peer = None
    if kind == "paper" and storage == "sqlite":
        legacy_config(data)
    else:
        peer = control.Control(data)
        control.backend(data, "local", peer.hosted)
    with server(folder, cmd, private=bool(peer)) as backend:
        if peer:
            control.platform(peer, data, True)
        else:
            assert not (data / "control/votingplugin-control.jar").exists()
        backend.send(f"adminvote vote {PLAYER} FirstSite")
        verify(backend, 1)
        # Change the actual configuration on disk before reloading.
        path = data / "Config.yml"
        config = yaml.safe_load(path.read_text())
        config.update(PointsOnVote=5, LimitVotePoints=7)
        write(path, config)
        backend.send("adminvote reload")
        backend.expect("VotingPlugin v.+ reloaded!")
        backend.send(f"adminvote vote {PLAYER} SecondSite")
        verify(backend, 2, points=7)
        backend.send("adminvote vote OtherVoter FirstSite")
        verify(backend, 1, "OtherVoter", 5)
        verify(backend, 2, points=7)
        for action, amount, balance in [("SetPoints", 2, 2), ("AddPoints", 4, 6),
                                        ("RemovePoints", 2, 4)]:
            backend.send(f"adminvote user OtherVoter {action} {amount}")
            verify(backend, 1, "OtherVoter", balance)
    control.wait("shutdown", control.closed, 30)
    with server(folder, cmd, private=bool(peer)) as backend:
        if peer:
            control.platform(peer, data, False)
        verify(backend, 2, points=7)
        verify(backend, 1, "OtherVoter", 4)
    control.wait("shutdown", control.closed, 30)


def neo_receipt(data, expected, completed):
    """Wait for `expected` receipts with matching totals, including `completed`. Returns their vote IDs."""
    deadline = time.monotonic() + 60
    query = ("SELECT DeferredVotes, CompletedDeferredVotes, AllTimeTotal, Points "
             "FROM VotingPlugin_NeoForgeUsers WHERE PlayerName = ?")
    state = "absent"
    while time.monotonic() < deadline:
        with closing(sqlite3.connect(f"file:{data}/VotingPlugin.db?mode=ro", uri=True)) as db:
            for pending, done, votes, points in db.execute(query, (PLAYER,)):
                receipts = re.findall(r"\|([0-9a-f-]{36})", str(done or ""))
                if len(receipts) >= expected and not pending:
                    if (len(receipts), int(votes), int(points)) != (expected, expected, expected * 3):
                        raise AssertionError(f"NeoForge receipts {receipts}, totals {votes}, points {points}")
                    if not set(completed) <= set(receipts):
                        raise AssertionError(f"NeoForge lost a receipt of {completed}, has {receipts}")
                    print("NeoForge completed", receipts, votes, points)
                    return receipts
                state = "pending" if pending else f"receipts {receipts}"
        time.sleep(1)
    raise TimeoutError(f"NeoForge receipt {expected}: {state}")


def proxy_vote(proxy, player, site):
    """Enter a vote on a proxy that manages totals. Returns the ID it chose."""
    proxy.send(f"votingpluginproxy vote {player} {site}")
    vote_id = proxy.expect(rf"voteId=([0-9a-f-]{{36}}) for {player}/{site}").group(1)
    proxy.expect(f"Vote sent for {player} on {site}")
    return vote_id


def queued_vote(directory, vote_id):
    # Match the application vote, not a heartbeat or a receipt-release message.
    for path in directory.glob("*.json"):
        try:
            record = json.loads(path.read_bytes())
        except FileNotFoundError:
            continue  # The transport can rename queue entries while we read.
        envelope = json.loads(base64.urlsafe_b64decode(record["payload"] + "=="))
        if envelope["t"] == "Vote" and envelope["f"].get("voteId") == vote_id:
            return str(uuid.UUID(record["id"]))
    return None


def queue_recovery_vote(proxy, backends, directory, journal):
    if not journal.is_dir():
        raise AssertionError("Beta has no inbound delivery journal")
    backends[1].simulate_outage(journal)
    vote_id = proxy_vote(proxy, RECOVERY_PLAYER, "FirstSite")
    backends[0].expect(RECOVERY_WIRE)
    verify(backends[0], 1, RECOVERY_PLAYER)
    deadline = time.monotonic() + 30
    while time.monotonic() < deadline:
        delivery_id = queued_vote(directory, vote_id)
        if delivery_id:
            print("Queued HTTP vote", vote_id, "for beta as", delivery_id)
            return vote_id, delivery_id
        time.sleep(.25)
    raise TimeoutError("HTTP recovery vote never reached beta's durable queue")


def describe_delivery(path, journals):
    """Name a stuck delivery and its backend state without printing its fields."""
    delivery_id = str(uuid.UUID(path.stem[-36:]))
    try:
        record = json.loads(path.read_bytes())
        kind = json.loads(base64.urlsafe_b64decode(record["payload"] + "=="))["t"]
    except (OSError, ValueError, KeyError):
        kind = "unreadable"
    states = [entry.suffix[1:] for entry in journals[path.parent.name].glob(delivery_id + ".*")]
    return f"{path.parent.name} {kind} {delivery_id} {states or 'not received'}"


def check_recovery(pending, journals):
    if not pending:
        raise AssertionError("HTTP recovery requires a nonempty queue")
    # An in-flight file can be renamed to a sequenced file during recovery.
    # Track each prior delivery ID across both names in its backend directory.
    deadline = time.monotonic() + 60
    ids = {(path.parent, str(uuid.UUID(path.stem[-36:]))) for path in pending}
    while any(any(directory.glob(f"*{delivery_id}.json")) for directory, delivery_id in ids):
        if time.monotonic() >= deadline:
            stuck = [describe_delivery(path, journals) for directory, delivery_id in ids
                     for path in directory.glob(f"*{delivery_id}.json")]
            raise TimeoutError(f"HTTP deliveries from the previous boot remain unacknowledged: {stuck}")
        time.sleep(.25)
    print("HTTP deliveries cleared after restart:", len(pending))


def wait_for_sockets(ports, *, listening):
    # A clean JVM exit can leave TCP connections in TIME_WAIT. A backend can
    # also print Done before its separate transport listener has started.
    deadline = time.monotonic() + 100
    while True:
        if listening:
            # Inspect the runner's local listeners without sending an invalid
            # connection to any of the three application protocol endpoints.
            rows = subprocess.check_output(["ss", "-Hlnt"], text=True).splitlines()
            active = {int(row.split()[3].rsplit(":", 1)[1]) for row in rows}
            pending = ports - active
        else:
            pending = set()
            for port in ports:
                with socket.socket() as probe:
                    try:
                        probe.bind((HOST, port))
                    except OSError as exc:
                        if exc.errno != errno.EADDRINUSE:
                            raise
                        pending.add(port)
        if not pending:
            return
        if time.monotonic() >= deadline:
            raise TimeoutError(f"Transport ports {pending} did not become "
                               + ("ready" if listening else "available"))
        time.sleep(1)


def signing_keys(data):
    private = subprocess.check_output(["openssl", "genpkey", "-algorithm", "ED25519", "-outform", "DER"])
    public = subprocess.check_output(["openssl", "pkey", "-inform", "DER", "-pubout", "-outform", "DER"],
                                     input=private)
    path = data / "origin.key"
    with open(os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600), "wb") as stream:
        stream.write(base64.b64encode(private))
    return base64.b64encode(public)


@control.private_network()
def network(suite, method):
    bungee = suite == "bungee"
    signed = suite == "neo-brokers"
    neo = signed or suite == "neoforge"
    root = ROOT / method
    names = ("alpha", "neoforge" if neo else "beta")
    db = database("vp" + method.lower())
    folder = root / "proxy"
    data, cmd = install_proxy(folder, bungee, names)
    sockets = {name: dict(Host=HOST, Port=1298+i) for i, name in enumerate(names)}
    ports = {1297, *(entry["Port"] for entry in sockets.values())}
    if signed:
        verifier = signing_keys(data)
        sockets["neoforge"]["ProxySigningKeyFile"] = "origin.key"
    elif neo:
        (data / "neo.key").write_bytes(base64.b64encode(os.urandom(32)))
        sockets["neoforge"]["AuthenticationKeyFile"] = "neo.key"
    config = dict(Database=db, BungeeMethod=method, ProxyServerName="proxy1",
                  AllowUnJoined=True, OnlineMode=False, UUIDLookup=False,
                  Debug=True, SendVotesToAllServers=True, WaitForUserOnline=False,
                  BungeeManageTotals=not neo, PointsOnVote=3, BlockedServers=[],
                  WhiteListedServers=list(names), BungeeServer=dict(Host=HOST, Port=1297),
                  SpigotServers=sockets, Redis=dict(Host=HOST, Port=6379),
                  HTTP=dict(Host=HOST, Port=1297, PublicEndpoint="https://127.0.0.1:1297/"),
                  MQTT=dict(ClientID="proxy", BrokerURL="tcp://127.0.0.1:1883"))
    # The dedicated calendar networks exercise scheduled resets. Keep initial
    # empty-calendar transitions out of transport outage and shutdown checks.
    config["AutomaticTimeChanges"] = dict(Day=False, Week=False, Month=False)
    if method == "MYSQL":
        # Fresh MySQL authentication after a service restart on this disposable loopback DB.
        db["PublicKeyRetrieval"] = True
    if signed:
        config.update(VoteCacheUseMySQL=False, MultiProxySupport=False)
    if bungee:
        config["WaitUntilVoteDelay"] = {"FirstSite": dict(ServiceSite="FirstSite", VoteDelay=24)}
    if neo:
        config["ProxyBroadcast"] = dict(Enabled=True, Scope=dict(Mode="ALL_EXCEPT", Servers=["neoforge"]))
    peer = control.Control(data, host=control.NETWORK)
    config["Control"] = dict(control.connect("proxy1", control.NETWORK), Hosted=peer.hosted)
    write(data / "bungeeconfig.yml", config)
    private = method == "HTTP"
    outgoing = data / "http/outgoing-v1"
    recovery = None
    launches = {}
    journals = {}
    completed = []
    if method == "PLUGINMESSAGING":
        subprocess.run(["npm", "install", "--ignore-scripts", "--no-audit", "--no-fund",
                        "minecraft-protocol@1.68.0"], cwd=root, check=True)
        shutil.copy(os.path.join(os.path.dirname(__file__), "clients.cjs"), root)

    # Stop clients, both servers and the proxy between votes. Reuse all files,
    # including enrolled HTTP identities, and the same database for both boots.
    for index, site in enumerate(SITES, 1):
        if method == "SOCKETS":
            wait_for_sockets(ports, listening=False)
        with ExitStack() as stack:
            pending = []
            if private and index == 2:
                if not recovery or queued_vote(outgoing / "beta", recovery[0]) != recovery[1]:
                    raise AssertionError("Pending HTTP vote did not survive proxy shutdown")
                pending = list(outgoing.glob("*/*.json"))
            proxy = stack.enter_context(server(folder, cmd, "Listening on",
                                               "end" if bungee else "shutdown",
                                               True, recovering=bool(pending)))
            proxy.expect("Checking status with method: " + method, "votingpluginproxy status")
            backends = []
            for i, name in enumerate(names):
                target = root / name
                is_mod = name == "neoforge"
                if index == 1:
                    backend, launch = install_backend(target, "neoforge" if is_mod else "paper", 25566+i, "1.21.8")
                    settings = dict(UseBungeecord=True, BungeeMethod=method, Server=name,
                                    BungeeDebug=True, Redis=dict(Host=HOST, Port=6379),
                                    MQTT=dict(BrokerURL="tcp://127.0.0.1:1883", ClientID=name))
                    if method == "SOCKETS":
                        shutil.copy(data / "secretkey.key", backend)
                        settings.update(BungeeServer=dict(Host=HOST, Port=1297, Name="proxy1"),
                                        SpigotServer=dict(Host=HOST, Port=1298+i))
                        if is_mod:
                            shutil.copy(data / "neo.key", backend)
                            settings["SocketAuthenticationKeyFile"] = "neo.key"
                    if private:
                        proxy.send("votingpluginproxy httpcode " + name)
                        code = proxy.expect(r"(\S{60,})$").group(1)
                        settings["HTTP"] = dict(ConnectionCode=code)
                    if signed and is_mod:
                        (backend / "origin.pub").write_bytes(verifier)
                        settings.update(BungeeServer=dict(Name="proxy1"), ProxyVerificationKeyFile="origin.pub")
                        shutil.copy(data / "secretkey.key", backend)
                    # Paper's MySQL messenger uses the active user storage pool.
                    # NeoForge keeps SQLite receipts and opens a separate broker connection.
                    mysql_users = not neo or (signed and method == "MYSQL" and not is_mod)
                    configure(backend, db if mysql_users else None, settings, automatic=is_mod)
                    if signed and method == "MYSQL" and is_mod:
                        path = backend / "Config.yml"
                        write(path, dict(yaml.safe_load(path.read_text()), Database=db))
                    if not is_mod:
                        if method in ("MYSQL", "MQTT", "REDIS"):
                            shutil.copy(data / "secretkey.key", backend)
                        control.backend(backend, name, host=control.NETWORK)
                        if method == "REDIS" and not neo:
                            path = backend / "VoteSites.yml"
                            sites = yaml.safe_load(path.read_text())
                            first = sites["VoteSites"]["FirstSite"]
                            first["Name"] = "Source Site" if name == "alpha" else "Destination Site"
                            first["Rewards"] = {"Commands": ["say CI-" + name]}
                            write(path, sites)
                    launches[name] = backend, launch
                    journals[name] = backend / "http/http-transport-inbound-deliveries"
                backend, launch = launches[name]
                ready = "VotingPlugin NeoForge started.*proxy (?:delivery active|transport initialized)" if is_mod else r"Done \("
                proc = stack.enter_context(server(target, launch, ready, private=True))
                if is_mod:
                    mod_data = backend
                else:
                    backends.append(proc)
            if method == "PLUGINMESSAGING":
                clients = stack.enter_context(server(root, ["node", "clients.cjs"], "Clients ready"))
                for i, backend in enumerate(backends):
                    backend.expect(f"Carrier{i} joined the game")
            if method == "SOCKETS":
                wait_for_sockets(ports, listening=True)
            control.network(peer, data, launches, index, method)
            proxy.send("votingpluginproxy status")
            proxy.expect("Checking status with method: " + method)
            proxy.send(f"votingpluginproxy vote {PLAYER}")
            proxy.expect("Usage: vote <player> <site>")
            if index == 2:
                if private:
                    check_recovery(pending, journals)
                    if not backends[1].recovery_seen:
                        backends[1].expect(RECOVERY_WIRE)
                    for backend in backends:
                        verify(backend, 1, RECOVERY_PLAYER)
                    print("Recovered HTTP vote on beta", recovery[0], recovery[1])
                for backend in backends:
                    verify(backend, 1)
                if neo:
                    neo_receipt(mod_data, 1, completed)
                print("Restart preserved first vote", method)
            if index == 2 and method in ("REDIS", "MYSQL") and not bungee:
                # Drop existing connections with the JVMs still running.
                if method == "REDIS":
                    subprocess.run(["docker", "restart", "redis"], check=True, timeout=60)
                else:
                    subprocess.run(["sudo", "systemctl", "restart", "mysql"], check=True, timeout=90)
                wait_for_sockets({6379 if method == "REDIS" else 3306}, listening=True)
                for backend in backends:
                    verify(backend, 1)
            if index == 2 and neo:
                # The completed ID from before the restart cannot be entered again. The
                # following vote is the processing barrier for the final receipt count.
                proxy.send(f"votingpluginproxy vote {PLAYER} FirstSite {completed[0]}")
                proxy.expect("Vote IDs are not accepted")
            if index == 2 and bungee:
                proxy.send(f"votingpluginproxy vote {PLAYER} FirstSite")
                proxy.expect(f"Vote sent for {PLAYER} on FirstSite")
            proxy.send(f"votingpluginproxy vote {PLAYER} {site}")
            proxy.expect(f"Vote sent for {PLAYER} on {site}")
            for backend in backends:
                backend.expect(f"wire vote received from {PLAYER}/.* on {site}", timeout=90)
                verify(backend, index)
            if neo:
                proc.expect(f"CI-Reward-{PLAYER}-{site}")
                completed = neo_receipt(mod_data, index, completed)
            if private and index == 1:
                recovery = queue_recovery_vote(proxy, backends, outgoing / "beta", journals["beta"])
            if index == 2 and method == "PLUGINMESSAGING":
                # Send a vote to an online player, then confirm the same account
                # and balance from the destination after a real proxy transfer.
                proxy.send("votingpluginproxy vote Carrier0 FirstSite")
                proxy.expect("Vote sent for Carrier0 on FirstSite")
                for backend in backends:
                    backend.expect("wire vote received from Carrier0/.* on FirstSite", timeout=90)
                    verify(backend, 1, "Carrier0")
                clients.send("switch")
                backends[1].expect("Carrier0 joined the game")
                verify(backends[1], 1, "Carrier0")
            if index == 2 and method == "REDIS" and not neo:
                control.switch(peer, data, proxy, launches, backends, verify)
        control.wait("proxy shutdown", lambda: control.closed(control.NETWORK), 30)
    if neo:
        # Check on-disk state after the proxy and mod have both stopped.
        neo_receipt(mod_data, 2, completed)
        log = "\n".join((root / "neoforge" / file).read_text(errors="replace")
                        for file in ("first-boot.log", "console.log"))
        for site in SITES:
            if log.count(f"CI-Reward-{PLAYER}-{site}") != 1:
                raise AssertionError(f"Expected one NeoForge reward for {site}")


def main(suite):
    if suite == "sql-recovery":
        stages = {"Paper SQL recovery": lambda: startup_recovery("paper", "26.4.1"),
                  "Folia SQL recovery": lambda: startup_recovery("folia", "1.21.11")}
    elif suite == "standalone":
        stages = {"Paper SQLite": lambda: standalone("paper", "sqlite", "26.4.1"),
                  "Paper MySQL": lambda: standalone("paper", "mysql", "26.4.1"),
                  "Folia SQLite": lambda: standalone("folia", "sqlite", "1.21.11")}
    else:
        methods = {"velocity": ["REDIS", "MYSQL", "MQTT", "SOCKETS", "HTTP", "PLUGINMESSAGING"],
                   "bungee": ["REDIS"], "neoforge": ["SOCKETS"],
                   "neo-brokers": ["REDIS", "MQTT", "MYSQL"]}[suite]
        stages = {m: lambda m=m: network(suite, m) for m in methods}
    if suite == "standalone":
        stages["Control lifecycle"] = lambda: control.standalone(server, configure, verify, install_backend)
        stages["NuVotifier and player features"] = lambda: features.network_votes(server, configure, verify, False)
    elif suite == "bungee":
        for storage in ("sqlite", "mysql"):
            stages["Upgrade " + storage] = lambda storage=storage: features.upgrade(server, configure, verify, storage)
    elif suite == "neoforge":
        stages["Concurrent VotifierPlus"] = lambda: features.network_votes(server, configure, verify, True)
        stages["External Control"] = lambda: control.external(server, configure, verify, install_backend)
        stages["Control startup failures"] = lambda: control.host_failures(server, configure, verify, install_backend)
    elif suite == "velocity":
        for method in older.METHODS:
            stages["7.1.1 backend " + method] = (
                lambda method=method: older.backend(server, configure, verify, SITES, method))
    if suite == "standalone":
        stages["Calendar boundaries"] = lambda: rollovers.run(server, configure, verify, suite)
    elif suite in ("velocity", "bungee"):
        for enabled in (False, True):
            stages[f"Calendar GlobalData={enabled}"] = (
                lambda enabled=enabled: rollovers.run(server, configure, verify, suite, enabled))
    if suite in ("standalone", "velocity", "bungee"):
        stages["OnlineMode off and on"] = lambda: identity.run(suite, server, configure, verify, PLAYER)
    summary_path = os.environ.get("GITHUB_STEP_SUMMARY")
    failed = []
    for name, run in stages.items():
        started = time.monotonic()
        print(f"::group::{suite} {name}")
        try:
            run()
        except Exception:
            traceback.print_exc()
            failed.append(name)
        finally:
            print("::endgroup::")
        result = "FAIL" if name in failed else "PASS"
        print(name, result)
        if summary_path:
            elapsed = round(time.monotonic() - started)
            with open(summary_path, "a", encoding="utf-8") as summary:
                print(f"- {suite} / {name} — **{result}** ({elapsed}s)", file=summary)
    if failed:
        raise SystemExit(f"Failed stages: {failed}")


if __name__ == "__main__":
    main(sys.argv[1])
