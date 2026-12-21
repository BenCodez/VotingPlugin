"""Live Control peer for disposable CI servers. Never log credentials or response bodies."""
import hashlib
import http.cookiejar
import json
import secrets
import shutil
import socket
import time
import urllib.error
import urllib.request

import yaml

from platforms import ROOT, download, write

URL = "https://github.com/BenCodez/VotingPlugin-Control/releases/download/v1.1.3/votingplugin-control.jar"
SHA = "1066abe848f51bd12230770ef5434a8021d979f4b89abbd453e2e57e64fc8638"
ENDPOINT = "http://127.0.0.1:18080"


def wait(label, probe, seconds=90):
    deadline = time.monotonic() + seconds
    while time.monotonic() < deadline:
        result = probe()
        if result:
            return result
        time.sleep(.5)
    raise TimeoutError("Control " + label)


def closed():
    with socket.socket() as sock:
        sock.settimeout(1)
        return sock.connect_ex(("127.0.0.1", 18080)) != 0


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def connect(node):
    return dict(Enabled=True, Endpoint=ENDPOINT, NodeId=node, HeartbeatSeconds=10)


def backend(data, name, hosted=None):
    path = data / "Config.yml"
    config = yaml.safe_load(path.read_text())
    config["Control"] = dict(Backend=connect(name))
    if hosted:
        config["Control"]["Hosted"] = hosted
    write(path, config)


class Control:
    def __init__(self, data, *, provision=False):
        self.data = data / "control/data"
        self.jar = data / "control/votingplugin-control.jar"
        self.password = secrets.token_urlsafe(24)
        self.credentials = {}
        self.hosted = dict(Enabled=True, Port=18080, AutoUpdate=False,
                           AutoDownload=provision, DownloadUrl=URL, Sha256=SHA)
        if not provision:
            self.jar.parent.mkdir(exist_ok=True)
            shutil.copyfile(download(URL, ROOT / "control.jar", SHA), self.jar)

    def api(self, path, body=None, *, deny=(), method=None, csrf=True):
        headers = {"Content-Type": "application/json"}
        if self.csrf and csrf:
            headers["X-CSRF-Token"] = self.csrf
        req = urllib.request.Request(ENDPOINT + "/api/v1/" + path,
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
        if any(secret.encode() in raw for secret in [self.password, *self.credentials.values()]):
            raise AssertionError("Control exposed a private value")
        return json.loads(raw) if raw else None

    def login(self, first):
        self.client = urllib.request.build_opener(urllib.request.ProxyHandler({}),
                                                   urllib.request.HTTPCookieProcessor(http.cookiejar.CookieJar()))
        self.csrf = None

        def healthy():
            try:
                return self.api("health")
            except urllib.error.URLError:
                return False

        wait("startup", healthy, 120)
        assert digest(self.jar) == SHA
        self.api("nodes", deny=(401, 403))
        if first:
            code = self.data / "web-setup-code.txt"
            session = self.api("auth/setup", dict(setupCode=code.read_text().strip(), password=self.password))
        else:
            session = self.api("auth/login", dict(password=self.password))
        self.csrf = session["csrfToken"]
        assert self.api("auth/session")["csrfToken"] == self.csrf
        self.api("enrollments", {"nodeId": "invalid-csrf"}, csrf=False, deny=(401, 403))

    def nodes(self, paths):
        def registered():
            nodes = {n["nodeId"]: n for n in self.api("nodes")["items"] if n["online"]}
            return nodes if set(nodes) == set(paths) else None

        nodes = wait("online " + ",".join(paths), registered, 120)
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

    def doctor(self, nodes):
        for node, details in nodes.items():
            if "data.network-health.v1" in details["acceptedCapabilities"]:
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


def network(control, data, launches, index):
    control.login(index == 1)
    paths = {"proxy1": data, **{n: pair[0] for n, pair in launches.items() if n != "neoforge"}}
    nodes = control.nodes(paths)
    if index == 1:
        control.doctor(nodes)
        assert "BungeeMethod" in content(control.read(["proxy1"], "bungeeconfig.yml"), "proxy1")
        targets = [name for name in paths if name != "proxy1"]
        read = control.read(targets, "VoteSites.yml")
        assert all("FirstSite" in content(read, name) for name in targets)
        if len(targets) == 2:
            control.preview(["beta"], quick("sync-vote-sites", sourceContent=content(read, "alpha")))
    control.logout()


def exercise(peer, data, console, verify):
    nodes = peer.nodes({"local": data})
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
    console.send("adminvote vote ControlVoter ControlSite")
    verify(console, 1, "ControlVoter")
    player = peer.inspect("local", "player", name="ControlVoter")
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
    assert not stale["results"]["local"]["success"]
    assert yaml.safe_load(path.read_text())["PointsOnVote"] == 4
    peer.apply(peer.preview(["local"], proposal))
    assert yaml.safe_load(path.read_text())["Database"]["Password"] == peer.credentials["canary"]
    console.send("adminvote vote ControlVoter FirstSite")
    verify(console, 2, "ControlVoter", 8)
    peer.logout()


def standalone(server, configure, verify, install_backend):
    folder = ROOT / "control-live"
    data, cmd = install_backend(folder, "paper", 25566, "1.21.8")
    configure(data)
    peer = Control(data, provision=True)
    backend(data, "local", peer.hosted)
    path = data / "Config.yml"
    config = yaml.safe_load(path.read_text())
    secret = secrets.token_hex(16)
    config["Database"] = {"Password": secret}
    write(path, config)
    with server(folder, cmd, private=True) as console:
        peer.login(True)
        peer.credentials["canary"] = secret
        exercise(peer, data, console, verify)
    wait("shutdown", closed, 30)
    # Keep the connector enabled but deliberately start without the service.
    config = yaml.safe_load(path.read_text())
    config["Control"]["Hosted"]["Enabled"] = False
    write(path, config)
    with server(folder, cmd, private=True) as console:
        assert closed()
        verify(console, 2, "ControlVoter", 8)
        console.send("adminvote vote ControlVoter SecondSite")
        verify(console, 3, "ControlVoter", 13)
        console.send("adminvote reload")
        console.expect("VotingPlugin v.+ reloaded!")
        verify(console, 3, "ControlVoter", 13)
    config["Control"]["Hosted"]["Enabled"] = True
    write(path, config)
    with server(folder, cmd, private=True) as console:
        peer.login(False)
        peer.nodes({"local": data})
        assert peer.api("snapshots/" + peer.snapshot)["name"] == "baseline"
        assert peer.api("operations")["items"]
        assert "ControlSite" in content(peer.read(["local"], "VoteSites.yml"), "local")
        verify(console, 3, "ControlVoter", 13)
        peer.logout()
    wait("shutdown", closed, 30)
