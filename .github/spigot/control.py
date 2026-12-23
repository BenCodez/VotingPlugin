"""Live Control peer for disposable CI servers. Never log credentials or response bodies."""
import base64
import hashlib
import http.cookiejar
import http.client
import json
import os
import secrets
import select
import shutil
import socket
import subprocess
import time
from contextlib import contextmanager
from pathlib import Path
import urllib.error
import urllib.request

import yaml

from features import vote
from platforms import ROOT, database, download, write

URL = "https://github.com/BenCodez/VotingPlugin-Control/releases/download/v1.1.3/votingplugin-control.jar"
SHA = "1066abe848f51bd12230770ef5434a8021d979f4b89abbd453e2e57e64fc8638"
LOCAL = "127.0.0.1"
NETWORK = "10.254.231.19"
PORT = 18080


@contextmanager
def private_network():
    # HostedControlManager intentionally refuses backend enrollment through
    # 127/8. Assign a private host-only address on this disposable CI runner.
    args = [NETWORK + "/32", "dev", "lo", "scope", "host"]
    subprocess.run(["sudo", "ip", "address", "add", *args], check=True)
    try:
        yield
    finally:
        subprocess.run(["sudo", "ip", "address", "del", *args], check=True)


def wait(label, probe, seconds=90):
    deadline = time.monotonic() + seconds
    while time.monotonic() < deadline:
        result = probe()
        if result:
            return result
        time.sleep(.5)
    raise TimeoutError("Control " + label)


def closed(host=LOCAL):
    with socket.socket() as sock:
        sock.settimeout(1)
        return sock.connect_ex((host, PORT)) != 0


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def connect(node, host=LOCAL):
    return dict(Enabled=True, Endpoint=f"http://{host}:{PORT}", NodeId=node, HeartbeatSeconds=10)


def backend(data, name, hosted=None, host=LOCAL):
    path = data / "Config.yml"
    config = yaml.safe_load(path.read_text())
    config["Control"] = dict(Backend=connect(name, host))
    if hosted:
        config["Control"]["Hosted"] = hosted
    write(path, config)


class Control:
    def __init__(self, data, *, provision=False, host=LOCAL):
        self.endpoint = f"http://{host}:{PORT}"
        self.data = data / "control/data"
        self.jar = data / "control/votingplugin-control.jar"
        self.password = secrets.token_urlsafe(24)
        self.credentials = {}
        self.canary = secrets.token_hex(16)
        self.hosted = dict(Enabled=True, Host=host, Port=PORT, AutoUpdate=False,
                           AutoDownload=provision, DownloadUrl=URL, Sha256=SHA)
        if not provision:
            self.jar.parent.mkdir(exist_ok=True)
            shutil.copyfile(download(URL, ROOT / "control.jar", SHA), self.jar)

    def api(self, path, body=None, *, deny=(), method=None, csrf=True):
        headers = {"Content-Type": "application/json"}
        if self.csrf and csrf:
            headers["X-CSRF-Token"] = self.csrf
        req = urllib.request.Request(self.endpoint + "/api/v1/" + path,
                                     json.dumps(body).encode() if body is not None else None,
                                     headers, method=method)
        try:
            with self.client.open(req, timeout=15) as response:
                raw = response.read()
        except urllib.error.HTTPError as error:
            if error.code in deny:
                return
            raise RuntimeError(f"Control {path} HTTP {error.code}") from None
        if deny:
            raise AssertionError("Unexpected success " + path)
        if any(secret.encode() in raw for secret in [self.password, self.canary, *self.credentials.values()]):
            raise AssertionError("Control exposed a private value")
        return json.loads(raw) if raw else None

    def login(self, first, *, previous_launch=None):
        self.client = urllib.request.build_opener(urllib.request.ProxyHandler({}),
                                                   urllib.request.HTTPCookieProcessor(http.cookiejar.CookieJar()))
        self.csrf = None

        def healthy():
            try:
                health = self.api("health")
                if previous_launch is not None and health.get("launchId") in (None, previous_launch):
                    return False
                return health
            except (OSError, http.client.IncompleteRead):
                return False

        wait("startup", healthy, 120)
        assert digest(self.jar) == SHA
        self.api("nodes", deny=(401, 403))
        if first:
            code = self.data / "web-setup-code.txt"
            setup = dict(setupCode=code.read_text().strip(), password=self.password)
            session = self.api("auth/setup", setup)
            assert self.api("auth/setup")["required"] is False
            self.api("auth/setup", setup, deny=(409,))
        else:
            session = self.api("auth/login", dict(password=self.password))
        self.csrf = session["csrfToken"]
        assert self.api("auth/session")["csrfToken"] == self.csrf
        self.api("enrollments", {"nodeId": "invalid-csrf"}, csrf=False, deny=(401, 403))

    def rotation(self):
        first = self.api("enrollments", dict(nodeId="spare"))
        second = self.api("enrollments", dict(nodeId="spare"))
        assert first["credential"] != second["credential"]
        assert "spare" in self.api("enrollments")["nodeIds"]
        assert self.api("enrollments/spare", method="DELETE")["revoked"]
        assert "spare" not in self.api("enrollments")["nodeIds"]

    def nodes(self, paths):
        def registered():
            nodes = {n["nodeId"]: n for n in self.api("nodes")["items"] if n["online"]}
            return nodes if set(nodes) == set(paths) else None

        try:
            nodes = wait("online " + ",".join(paths), registered, 90)
        except TimeoutError:
            enrolled = self.api("enrollments")["nodeIds"]
            online = [n["nodeId"] for n in self.api("nodes")["items"] if n["online"]]
            for node, data in paths.items():
                key = data / "control/control-credential.txt"
                print(node, "credential present", key.exists() and key.stat().st_size > 0,
                      "enrolled", node in enrolled, "online", node in online)
            raise
        assert set(self.api("enrollments")["nodeIds"]) == set(paths)
        for name, data in paths.items():
            key = (data / "control/control-credential.txt").read_text().strip()
            assert key and self.credentials.setdefault(name, key) == key
            assert nodes[name]["acceptedCapabilities"]
        assert len(set(self.credentials.values())) == len(self.credentials)
        print("Control online with distinct persistent credentials", sorted(nodes))
        return nodes

    def inspect(self, node, kind, **filters):
        print("Control inspection", node, kind)
        result = self.api("inspections", dict(nodeId=node, query=dict(kind=kind, filters=filters)))
        result = self.finish("inspections/" + result["inspectionId"])
        assert result["result"]["success"]
        data = result["result"]["data"]
        if isinstance(data, str):
            data = json.loads(data)
        assert data["kind"] == kind
        return data["result"]

    def finish(self, path, expected="SUCCEEDED"):
        def complete():
            result = self.api(path)
            return result if result["state"] != "RUNNING" else None

        result = wait(path, complete, 130)
        if result["state"] != expected:
            codes = [v.get("code") for v in result.get("results", {}).values()]
            raise AssertionError(f"{path} {result['state']} {codes} expected {expected}")
        return result

    def configuration(self, phase, nodes=None, config=None, *, approval=None, expected="SUCCEEDED"):
        print("Control", phase, nodes, (config or {}).get("preset") or (config or {}).get("fileName"))
        body = approval or dict(nodeIds=nodes, configuration=config)
        op = self.api("configuration/" + phase, body)
        return self.finish("operations/" + op["operationId"], expected)

    def preview(self, nodes, config):
        result = self.configuration("preview", nodes, config)
        assert set(result["results"]) == set(nodes)
        return dict(previewOperationId=result["operationId"], approvalToken=result["approvalToken"])

    def apply(self, approval):
        result = self.configuration("apply", approval=approval)
        assert all(row["success"] for row in result["results"].values())
        self.api("configuration/apply", approval, deny=(400, 403, 409, 422))
        return result

    def read(self, nodes, file):
        return self.configuration("read", nodes, dict(domain="file", fileName=file))

    def logging(self):
        overview = self.inspect("local", "overview")
        assert overview["voteLoggingEnabled"] and overview["voteLogReadable"]
        entries = wait("logged network vote", lambda: self.inspect(
            "local", "vote-log-search", player="ShopTester", limit="10")["entries"])
        summary = self.inspect("local", "vote-log-summary", days="30")
        assert summary["total"] >= 1 and summary["uniqueVoters"] >= 1
        vote_id = entries[0]["voteId"]
        trace = self.inspect("local", "vote-trace", voteId=vote_id)
        assert trace["found"] and any(e["voteId"] == vote_id for e in trace["events"])

    def doctor(self, nodes):
        for node, details in nodes.items():
            assert "data.network-health.v1" in details["acceptedCapabilities"]
            self.inspect(node, "network-health")
        report = self.api("network-doctor")
        assert report["registrySnapshot"] and report["checks"]

    def logout(self):
        self.api("auth/logout", {})
        self.api("nodes", deny=(401, 403))


def content(read, node):
    return read["results"][node]["configuration"]["content"]


def quick(preset, **options):
    return dict(domain="quick-setup", preset=preset, options=options)


def network(control, data, launches, index, method):
    control.login(index == 1)
    paths = {"proxy1": data, **{n: pair[0] for n, pair in launches.items() if n != "neoforge"}}
    nodes = control.nodes(paths)
    if index == 1:
        control.doctor(nodes)
        assert "BungeeMethod" in content(control.read(["proxy1"], "bungeeconfig.yml"), "proxy1")
        targets = [name for name in paths if name != "proxy1"]
        read = control.read(targets, "VoteSites.yml")
        assert all("FirstSite" in content(read, name) for name in targets)
        if method == "REDIS" and len(targets) == 2:
            sync(control, launches)
        elif len(targets) == 2:
            control.preview(["beta"], quick("sync-vote-sites", sourceContent=content(read, "alpha")))
    control.logout()


def network_reward(peer, data, console, verify, server):
    folder = data.parent.parent
    proposal = json.dumps(dict(scope="site", site="ControlSite",
                               commands=["say CI-Control-%player%"], playerMessages=["Thanks %player%"],
                               broadcastMessages=[], items=[], money=0, permissions=[],
                               chancePercent=100, onlineOnly=True))
    path = data / "VoteSites.yml"
    before = path.read_bytes()
    simulation = peer.inspect("local", "reward-simulation", proposal=proposal)
    assert simulation["valid"] and not simulation["sideEffects"] and not simulation["wouldExecute"]
    approval = peer.preview(["local"], quick("reward-builder", proposal=proposal))
    assert path.read_bytes() == before
    peer.apply(approval)
    key = folder / "public.der"
    key.write_bytes(base64.b64decode((data.parent / "Votifier/rsa/public.key").read_bytes()))
    vote(key, "ShopTester", "ControlSite")
    verify(console, 1, "ShopTester")
    marker = "[Server] CI-Control-ShopTester"
    log = folder / "console.log"
    assert marker not in log.read_text(errors="replace")
    client = folder / "client"
    client.mkdir()
    with server(client, ["node", folder / "shop.cjs"], "Player ready", private=True):
        wait("offline reward", lambda: marker in log.read_text(errors="replace"))
        verify(console, 1, "ShopTester")
    assert log.read_text(errors="replace").count(marker) == 1


def exercise(peer, data, console, verify, server):
    nodes = peer.nodes({"local": data})
    peer.rotation()
    named_reward(peer, data)
    peer.doctor(nodes)
    assert peer.inspect("local", "overview")["pluginVersion"]
    peer.inspect("local", "diagnostics")
    site_path = data / "VoteSites.yml"
    before = site_path.read_bytes()
    missing = peer.inspect("local", "vote-site-resolution", serviceSite="ControlSite")
    assert not missing["matched"] and not missing["sideEffects"] and before == site_path.read_bytes()
    site = quick("vote-site", name="ControlSite", displayName="Control Site",
                 serviceSite="ControlSite", voteUrl="https://example.invalid/control",
                 voteDelay="24", priority="1", material="DIAMOND", enabled="true", hidden="false")
    approval = peer.preview(["local"], site)
    assert before == site_path.read_bytes()
    peer.apply(approval)
    peer.nodes({"local": data})
    resolved = peer.inspect("local", "vote-site-resolution", serviceSite="ControlSite")
    assert resolved["matched"] and not resolved["sideEffects"]
    health = peer.inspect("local", "vote-site-health", days="30")
    assert "ControlSite" in json.dumps(health["sites"])
    network_reward(peer, data, console, verify, server)
    peer.logging()
    player = peer.inspect("local", "player", name="ShopTester")
    assert player["found"] and int(player["points"]) == 3
    assert not peer.inspect("local", "player", name="NoSuchVoter")["found"]
    read = peer.read(["local"], "Config.yml")
    snapshot = peer.api("snapshots", dict(name="baseline", operationId=read["operationId"]))
    peer.snapshot = snapshot["snapshotId"]
    config = content(read, "local")
    assert "__VOTINGPLUGIN_CONTROL_REDACTED__" in config
    assert "PointsOnVote: 3" in config
    proposal = dict(domain="file", fileName="Config.yml",
                    content=config.replace("PointsOnVote: 3", "PointsOnVote: 5", 1))
    approval = peer.preview(["local"], proposal)
    path = data / "Config.yml"
    original = path.read_text()
    path.write_text(original.replace("PointsOnVote: 3", "PointsOnVote: 4", 1))
    stale = peer.configuration("apply", approval=approval, expected="COMPLETED_WITH_ERRORS")
    assert stale["results"]["local"]["code"] == "STALE_REVISION"
    assert yaml.safe_load(path.read_text())["PointsOnVote"] == 4
    peer.apply(peer.preview(["local"], proposal))
    assert yaml.safe_load(path.read_text())["Database"]["Password"] == peer.canary
    console.send("adminvote vote ShopTester FirstSite")
    verify(console, 2, "ShopTester", 8)
    changed = peer.inspect("local", "player", name="ShopTester")
    assert changed["totals"]["allTime"] == 2 and changed["points"] == 8
    peer.logout()


def standalone(server, configure, verify, install_backend):
    folder = ROOT / "control-live"
    data, cmd = install_backend(folder, "paper", 25566, "1.21.8")
    configure(data)
    download("https://github.com/NuVotifier/NuVotifier/releases/download/v2.7.3/nuvotifier.jar",
             data.parent / "NuVotifier.jar")
    receiver = data.parent / "Votifier"
    receiver.mkdir()
    write(receiver / "config.yml", {"host": "127.0.0.1", "port": 8192, "disable-v1-protocol": False,
                                    "forwarding": {"method": "none"}})
    subprocess.run(["npm", "install", "--ignore-scripts", "--no-audit", "--no-fund",
                    "mineflayer@4.39.1"], cwd=folder, check=True)
    shutil.copy(Path(__file__).with_name("shop.cjs"), folder)
    (data / "Rewards").mkdir(exist_ok=True)
    write(data / "Rewards/Live.yml", {"Commands": ["say before-live"]})
    peer = Control(data, provision=True)
    backend(data, "local", peer.hosted)
    path = data / "Config.yml"
    config = yaml.safe_load(path.read_text())
    config["Database"] = {"Password": peer.canary}
    config["VoteLogging"] = dict(Enabled=True, UseMainMySQL=False, PurgeDays=30, **database("controlvotes"))
    write(path, config)
    with server(folder, cmd, private=True) as console:
        peer.login(True)
        exercise(peer, data, console, verify, server)
    wait("shutdown", closed, 30)
    # Keep the connector enabled but deliberately start without the service.
    config = yaml.safe_load(path.read_text())
    config["Control"]["Hosted"]["Enabled"] = False
    write(path, config)
    with server(folder, cmd, private=True) as console:
        assert closed()
        verify(console, 2, "ShopTester", 8)
        console.send("adminvote vote ShopTester SecondSite")
        verify(console, 3, "ShopTester", 13)
        console.send("adminvote reload")
        console.expect("VotingPlugin v.+ reloaded!")
        verify(console, 3, "ShopTester", 13)
    config["Control"]["Hosted"]["Enabled"] = True
    write(path, config)
    with server(folder, cmd, private=True) as console:
        peer.login(False)
        peer.nodes({"local": data})
        assert peer.api("snapshots/" + peer.snapshot)["name"] == "baseline"
        history = peer.api("operations")["items"]
        assert any(entry["recovered"] and not entry["retryable"] for entry in history)
        assert "ControlSite" in content(peer.read(["local"], "VoteSites.yml"), "local")
        verify(console, 3, "ShopTester", 13)
        peer.logout()
    wait("shutdown", closed, 30)


def switch(peer, data, proxy, launches, backends, verify):
    """Use the existing Redis network only after all original restart checks."""
    peer.login(False)
    targets = ["proxy1", "alpha", "beta"]
    routing = peer.configuration("read", ["proxy1"])
    assert routing["results"]["proxy1"]["configuration"]["sendVotesToAllServers"]
    for method in ("MYSQL", "REDIS"):
        approval = peer.preview(targets, quick("proxy-method", method=method))
        # Control acknowledges the final proxy result before reloadCore(true)
        # stops its child JVM. Never resubmit the write across that boundary.
        previous = peer.api("health")["launchId"]
        op = peer.api("configuration/apply", approval)
        peer.login(False, previous_launch=previous)
        result = peer.finish("operations/" + op["operationId"])
        assert result["recovered"] and set(result["results"]) == set(targets)
        assert all(row["success"] for row in result["results"].values())
        peer.nodes({"proxy1": data, **{name: pair[0] for name, pair in launches.items()}})
        proxy.expect("Checking status with method: " + method, "votingpluginproxy status", timeout=90)
        for backend_data, _ in launches.values():
            assert yaml.safe_load((backend_data / "BungeeSettings.yml").read_text())["BungeeMethod"] == method
        name = "Switch" + method
        proxy.send(f"votingpluginproxy vote {name} SecondSite")
        proxy.expect(f"Vote sent for {name} on SecondSite")
        for console in backends:
            console.expect(f"wire vote received from {name}/.* on SecondSite", timeout=90)
            verify(console, 1, name)
    peer.logout()


def sync(peer, launches):
    source, target = [launches[n][0] / "VoteSites.yml" for n in ("alpha", "beta")]
    before = source.read_bytes()
    original = yaml.safe_load(target.read_text())["VoteSites"]["FirstSite"]["Rewards"]
    source_content = content(peer.read(["alpha"], "VoteSites.yml"), "alpha")
    peer.apply(peer.preview(["beta"], quick("sync-vote-sites", sourceContent=source_content)))
    assert before == source.read_bytes()
    first = yaml.safe_load(target.read_text())["VoteSites"]["FirstSite"]
    assert first["Name"] == "Source Site" and first["Rewards"] == original
    targets = ["alpha", "beta"]
    # Make one target stale after approval. Only the failed target may be retried.
    approval = peer.preview(targets, quick("auto-create-vote-sites", enabled="false"))
    config = launches["beta"][0] / "Config.yml"
    original = config.read_bytes()
    concurrent = original + b"\n# concurrent operator edit\n"
    config.write_bytes(concurrent)
    failed = peer.configuration("apply", approval=approval, expected="COMPLETED_WITH_ERRORS")
    assert failed["retryable"] and failed["results"]["alpha"]["success"]
    assert failed["results"]["beta"]["code"] == "STALE_REVISION"
    assert config.read_bytes() == concurrent
    config.write_bytes(original)
    retry = peer.api("operations/" + failed["operationId"] + "/retry", {})
    retried = peer.finish("operations/" + retry["operationId"])
    assert set(retried["results"]) == {"beta"} and retried["sourceOperationId"] == failed["operationId"]
    for node in targets:
        assert peer.inspect(node, "overview")["autoCreateVoteSites"] is False


def named_reward(peer, data):
    file = "Rewards/Live.yml"
    assert "Live" in json.dumps(peer.inspect("local", "reward-file-inventory")["files"])
    original = content(peer.read(["local"], file), "local")
    assert "before-live" in original
    proposal = dict(domain="file", fileName=file, content=original.replace("before-live", "after-live"))
    peer.apply(peer.preview(["local"], proposal))
    assert "after-live" in (data / file).read_text()
    assert "after-live" in content(peer.read(["local"], file), "local")


def platform(peer, data, first):
    peer.login(first)
    peer.nodes({"local": data})
    assert peer.inspect("local", "overview")["pluginVersion"]
    if first:
        for preset in ("common-settings", "vote-party", "vote-logging", "auto-create-vote-sites"):
            result = peer.configuration("read", ["local"], quick(preset))
            assert result["results"]["local"]["configuration"]["options"]
        path = data / "VoteSites.yml"
        before = path.read_bytes()
        result = peer.configuration("preview", ["local"], dict(domain="file", fileName=path.name,
                                    content="VoteSites: [invalid"), expected="COMPLETED_WITH_ERRORS")
        assert not result.get("approvalToken") and before == path.read_bytes()
    peer.logout()


@contextmanager
def external_process(peer, first):
    env = dict(os.environ, CONTROL_HOST=LOCAL, CONTROL_PORT=str(PORT),
               CONTROL_DATA_DIR=str(peer.data), CONTROL_OFFLINE_TIMEOUT_SECONDS="30")
    with subprocess.Popen(["java", "-XX:ActiveProcessorCount=2", "-Xmx256M", "-jar", peer.jar],
                          env=env, stdout=subprocess.DEVNULL, stderr=subprocess.STDOUT) as proc:
        try:
            peer.login(first)
            yield
        finally:
            proc.terminate()
            try:
                proc.wait(timeout=20)
            except subprocess.TimeoutExpired:
                proc.kill()
                raise
    wait("external shutdown", closed, 20)


def external(server, configure, verify, install_backend):
    """Keep Paper running while an independently managed Control stops and comes back."""
    folder = ROOT / "external"
    data, cmd = install_backend(folder, "paper", 25566, "1.21.8")
    configure(data)
    backend(data, "remote")
    peer = Control(folder)
    (data / "control").mkdir()
    key = data / "control/control-credential.txt"
    with external_process(peer, True):
        peer.api("auth/login", dict(password=secrets.token_hex(20)), deny=(401,))
        credential = peer.api("enrollments", dict(nodeId="remote"))["credential"]
        key.write_text(credential)
        peer.logout()
    with server(folder, cmd, private=True) as console:
        console.send("adminvote vote RemoteVoter FirstSite")
        verify(console, 1, "RemoteVoter")
        with external_process(peer, False):
            old = peer.nodes({"remote": data})["remote"]["sessionId"]
            assert peer.inspect("remote", "player", name="RemoteVoter")["points"] == 3
            peer.logout()
        console.send("adminvote vote RemoteVoter SecondSite")
        verify(console, 2, "RemoteVoter")
        with external_process(peer, False):
            current = peer.nodes({"remote": data})["remote"]["sessionId"]
            assert current == old  # Only the external service restarted.
            verify(console, 2, "RemoteVoter")
            assert peer.inspect("remote", "player", name="RemoteVoter")["points"] == 6
            replacement = peer.api("enrollments", dict(nodeId="remote"))["credential"]
            assert replacement != credential
            key.write_text(replacement)
            del peer.credentials["remote"]
            console.send("adminvote reload")
            console.expect("VotingPlugin v.+ reloaded!")
            wait("rotated connector", lambda: any(n["sessionId"] != current and n["online"]
                 for n in peer.api("nodes")["items"]))
            peer.nodes({"remote": data})
            assert peer.inspect("remote", "player", name="RemoteVoter")["points"] == 6
            assert peer.api("enrollments/remote", method="DELETE")["revoked"]
            assert not peer.api("enrollments")["nodeIds"]
            verify(console, 2, "RemoteVoter")
            peer.logout()


def hosted_child(parent, jar):
    # Linux CI only. A pidfd stays bound to this process even if its PID is reused.
    children = subprocess.check_output(["ps", "--ppid", str(parent), "-o", "pid="], text=True)
    matches = []
    for pid in children.split():
        try:
            args = Path(f"/proc/{pid}/cmdline").read_bytes().split(b"\0")
        except FileNotFoundError:
            continue  # An unrelated short-lived child exited after ps ran.
        if args[1:3] == [b"-jar", os.fsencode(jar.resolve())]:
            matches.append(int(pid))
    if len(matches) != 1:
        raise AssertionError(f"Expected one Control child, found {len(matches)}")
    return os.pidfd_open(matches[0])


def host_failures(server, configure, verify, install_backend):
    """Exercise failures on a disposable server without changing global release metadata."""
    folder = ROOT / "control-unavailable"
    data, cmd = install_backend(folder, "paper", 25566, "1.21.8")
    peer = Control(data, provision=True)
    peer.hosted.update(JarFile="private/peer.jar", DataDirectory="private/state", StartupTimeoutSeconds=10)
    peer.jar = data / peer.hosted["JarFile"]
    peer.data = data / peer.hosted["DataDirectory"]
    peer.jar.parent.mkdir()
    log = folder / "console.log"

    def reject(player, reason):
        configure(data)
        path = data / "Config.yml"
        config = yaml.safe_load(path.read_text())
        config["Control"] = {"Hosted": peer.hosted}
        write(path, config)
        with server(folder, cmd, private=True) as console:
            wait("host failure " + player, lambda: reason in log.read_text(errors="replace"))
            console.send(f"adminvote vote {player} FirstSite")
            verify(console, 1, player)
            assert "WebUI is available" not in log.read_text(errors="replace")

    peer.hosted.update(AutoDownload=False)
    reject("MissingJar", "does not match its pin")
    assert not peer.jar.exists()
    peer.jar.write_bytes(b"damaged")
    reject("BrokenJar", "does not match its pin")
    assert peer.jar.read_bytes() == b"damaged"
    peer.jar.unlink()
    peer.hosted.update(AutoDownload=True, Sha256="0" * 64)
    reject("BadDigest", "failed SHA-256 verification")
    assert not peer.jar.exists() and not list(peer.jar.parent.glob("*.staged-*"))
    shutil.copyfile(download(URL, ROOT / "control.jar", SHA), peer.jar)
    peer.hosted.update(AutoDownload=False, Sha256=SHA)
    with socket.socket() as occupied:
        occupied.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        occupied.bind((LOCAL, PORT))
        occupied.listen()
        reject("BusyPort", "Control could not be provisioned or started")
    configure(data)
    backend(data, "local", peer.hosted)
    with server(folder, cmd, private=True) as console:
        peer.login(True)
        peer.nodes({"local": data})
        launch = peer.api("health")["launchId"]
        for player in ("MissingJar", "BrokenJar", "BadDigest", "BusyPort"):
            verify(console, 1, player)
        for _ in range(20):
            session = peer.api("nodes")["items"][0]["sessionId"]
            console.send("adminvote reload")
            console.expect("VotingPlugin v.+ reloaded!")
            wait("connector after reload", lambda: any(n["online"] and n["sessionId"] != session
                 for n in peer.api("nodes")["items"]))
        assert peer.api("health")["launchId"] == launch
        assert peer.inspect("local", "overview")["pluginVersion"]
        assert log.read_text(errors="replace").count("WebUI is available") == 1
        peer.logout()
        child = hosted_child(console.process.pid, peer.jar)
        try:
            exited = select.poll()
            exited.register(child, select.POLLIN)
            assert not exited.poll(0)
            console.simulate_outage()
            if not any(flags & select.POLLIN for _, flags in exited.poll(45000)):
                raise TimeoutError("Hosted Control process survived parent crash")
        finally:
            os.close(child)
    wait("hosted listener shutdown after parent crash", closed, 10)
