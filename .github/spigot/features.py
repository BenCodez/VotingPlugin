"""Live standalone scenarios on a client-compatible Paper version."""
import base64
from concurrent.futures import ThreadPoolExecutor
import hashlib
from pathlib import Path
import shutil
import socket
import subprocess
import threading
import time

import yaml

from platforms import HOST, ROOT, PLUGIN, database, download, install_backend, write


def upgrade(server, configure, verify, storage):
    folder = ROOT / ("upgrade-" + storage)
    data, cmd = install_backend(folder, "paper", 25566, "1.21.8")
    configure(data, database("upgrade") if storage == "mysql" else None)
    jar = folder / "plugins" / PLUGIN.name
    old = download("https://nexus.bencodez.com/repository/maven-releases/com/bencodez/"
                   "votingplugin/7.1.1/votingplugin-7.1.1.jar", ROOT / "previous.jar")
    shutil.copy(old, jar)
    with server(folder, cmd) as backend:
        for player, count in [("OldVoter", 2), ("OtherVoter", 1)]:
            for site in ["FirstSite", "SecondSite"][:count]:
                backend.send(f"adminvote vote {player} {site}")
            verify(backend, count, player)
    if "Enabling VotingPlugin v7.1.1" not in (folder / "console.log").read_text():
        raise AssertionError("Expected a real 7.1.1 installation")
    shutil.copy(PLUGIN, jar)
    with server(folder, cmd) as backend:
        verify(backend, 2, "OldVoter")
        verify(backend, 1, "OtherVoter")
        backend.send("adminvote vote OtherVoter SecondSite")
        verify(backend, 2, "OtherVoter")


def install_plugins(plugins):
    for release, name, digest in [
        ("NuVotifier/NuVotifier/releases/download/v2.7.3/nuvotifier.jar", "NuVotifier", None),
        ("MilkBowl/Vault/releases/download/1.7.3/Vault.jar", "Vault", None),
        ("EssentialsX/Essentials/releases/download/2.22.0/EssentialsX-2.22.0.jar", "Essentials",
         "bda4685105977fca2e209820a9f0ad24275bd103390a03236f38e59bfdac58e6"),
        ("PlaceholderAPI/PlaceholderAPI/releases/download/2.12.3/PlaceholderAPI-2.12.3.jar",
         "PlaceholderAPI", "fde03259f5af6938f3c33eeb4d814000a1adabf1d2304ce14970be81f609a437"),
    ]:
        download("https://github.com/" + release, plugins / (name + ".jar"), digest)
    versions = download("https://api.modrinth.com/v2/project/luckperms/version?loaders=%5B%22bukkit%22%5D")
    item = next(v["files"][0] for v in versions if "1.21.8" in v["game_versions"])
    jar = download(item["url"], plugins / "LuckPerms.jar")
    if hashlib.sha512(jar.read_bytes()).hexdigest() != item["hashes"]["sha512"]:
        raise AssertionError("LuckPerms checksum mismatch")


def vote(key, player, site, barrier=None):
    payload = f"VOTE\n{site}\n{player}\n{HOST}\n{int(time.time())}\n"
    packet = subprocess.check_output(["openssl", "pkeyutl", "-encrypt", "-pubin",
                                      "-inkey", key, "-keyform", "DER"], input=payload.encode())
    if barrier:
        barrier.wait(timeout=15)
    with socket.create_connection((HOST, 8192), timeout=10) as sock:
        if not sock.makefile("rb").readline().startswith(b"VOTIFIER "):
            raise AssertionError("Missing Votifier greeting")
        sock.sendall(packet)


def network_votes(server, configure, verify, plus):
    folder = ROOT / ("plus" if plus else "nu")
    data, cmd = install_backend(folder, "paper", 25566, "1.21.8")
    # This fixture checks explicit admin resets. Scheduled rollovers run separately.
    configure(data, automatic=plus)
    plugins = data.parent
    if plus:
        shutil.copy(ROOT / "VotifierPlus.jar", plugins)
    else:
        install_plugins(plugins)
        subprocess.run(["npm", "install", "--ignore-scripts", "--no-audit", "--no-fund",
                        "mineflayer@4.39.1"], cwd=folder, check=True)
        shutil.copy(Path(__file__).with_name("shop.cjs"), folder)
    receiver = plugins / ("VotifierPlus" if plus else "Votifier")
    receiver.mkdir()
    write(receiver / "config.yml", {"host": HOST, "port": 8192, "disable-v1-protocol": False,
                                    "forwarding": {"method": "none"}})
    config = yaml.safe_load((data / "Config.yml").read_text())
    config.update(DelayBetweenUpdates="10s")
    config["Format"]["Commands"]["Vote"]["Total"].append(
        "Periods %DailyTotal% %WeeklyTotal% %MonthlyTotal%")
    write(data / "Config.yml", config)
    sites = yaml.safe_load((data / "VoteSites.yml").read_text())
    for name, site in sites["VoteSites"].items():
        site.update(WaitUntilVoteDelay=True, VoteDelayDaily=name == "SecondSite",
                    VoteDelayDailyHour=(time.gmtime().tm_hour + 12) % 24,
                    WaitUntilVoteDelayRewards={"Commands": ["say CI-rejected-" + name]})
    if not plus:
        sites["VoteSites"]["FirstSite"]["Rewards"] = {"Commands": ["say CI-joined-%player%"]}
        sites["VoteSites"]["SecondSite"]["Rewards"] = {
            "Money": 17, "Commands": ["lp user %player% permission set ci.voted true"]}
        write(data / "Shop.yml", {
            "VoteShop": dict(Enabled=True, Name="VoteShop", RequireConfirmation=False),
            "Shop": {"Diamond": dict(Identifier_Name="Diamond", Cost=3, Permission="",
                                     DisplayItem=dict(Material="DIAMOND", Amount=1, Name="CI Diamond"),
                                     Rewards={"Items": {"Diamond": dict(Material="DIAMOND", Amount=1)}})}})
        write(data / "SpecialRewards.yml", {
            "VoteParty": dict(Enabled=True, VotesRequired=2, CountOfflineVotes=True,
                              GiveAllPlayers=True, GiveOnlinePlayersOnly=True,
                              Rewards={"Commands": ["say CI-party-%player%"]}),
            "VoteMilestones": {"Second": dict(Enabled=True, Total="AllTime", At=2,
                                             Rewards={"Commands": ["say CI-milestone-%player%"]})},
            "VoteStreaks": {"Today": dict(Enabled=True, Type="DAILY",
                                         Requirements=dict(Amount=1, VotesRequired=2),
                                         Rewards={"Commands": ["say CI-streak-%player%"]})}})
    write(data / "VoteSites.yml", sites)
    with server(folder, cmd) as backend:
        key = folder / "public.der"
        key.write_bytes(base64.b64decode((receiver / "rsa/public.key").read_bytes()))
        if plus:
            players = ["Concurrent" + str(i) for i in range(4)]
            barrier = threading.Barrier(len(players))
            with ThreadPoolExecutor(len(players)) as pool:
                futures = [pool.submit(vote, key, player, "FirstSite", barrier) for player in players]
                for task in futures:
                    task.result()
            for player in players:
                verify(backend, 1, player)
            return
        try:
            player_checks(server, verify, folder, backend, key)
        except Exception:
            for line in (folder / "console.log").read_text(errors="replace").splitlines()[-100:]:
                if any(word in line for word in ("ShopTester", "CI-", "Rank ", "ERROR", "WARN", "Balance")):
                    print(line)
            raise


def player_checks(server, verify, folder, backend, key):
    player = "ShopTester"
    log = folder / "console.log"

    def marker(name, expected=1):
        deadline = time.monotonic() + 40
        while True:
            count = log.read_text(errors="replace").count("[Server] CI-" + name)
            if count == expected:
                return
            if count > expected or time.monotonic() > deadline:
                raise AssertionError(f"{name}: expected {expected}, got {count}")
            time.sleep(.25)

    failures = []

    def check_output(pattern, command, timeout=45):
        # Collect independent integration mismatches in one run. Process and
        # plugin errors still abort immediately.
        try:
            backend.expect(pattern, command, timeout=timeout)
        except TimeoutError:
            failures.append(command)
            print("Missing expected output:", command, pattern)

    vote(key, player, "FirstSite")
    verify(backend, 1, player)
    marker("joined-ShopTester", 0)
    client_dir = folder / "client"
    client_dir.mkdir()
    with server(client_dir, ["node", folder / "shop.cjs"], "Player ready") as client:
        marker("joined-ShopTester")
        marker("party-ShopTester", 0)
        # Essentials can accept commands before AdvancedCore has its Vault provider.
        # Check the whole log since the readiness line can precede the server banner.
        deadline = time.monotonic() + 45
        while "Successfully hooked into vault economy!" not in log.read_text(errors="replace"):
            if time.monotonic() >= deadline:
                raise TimeoutError("VotingPlugin Vault economy hook")
            time.sleep(.25)
        backend.send("essentials:eco set ShopTester 0")
        backend.expect(r"Balance of ShopTester: \$0(?:\.00)?(?![\d.,]\d|\d)", "essentials:balance ShopTester")
        vote(key, player, "SecondSite")
        verify(backend, 2, player)
        for reward in ("party", "milestone", "streak"):
            marker(reward + "-ShopTester")
        check_output(r"Balance of ShopTester: \$17(?:\.00)?(?![\d.,]\d|\d)", "essentials:balance ShopTester")
        check_output(r"ci\.voted.*true", "lp user ShopTester permission check ci.voted")
        for site in ("FirstSite", "SecondSite"):
            vote(key, player, site)
            marker("rejected-" + site)
        verify(backend, 2, player)
        backend.send("adminvote backgroundupdate")
        check_output("Rank ShopTester 2 Points 6",
                       "papi parse ShopTester Rank %votingplugin_top_all_1% "
                       "%votingplugin_top_allvotes_1% Points %votingplugin_points%", timeout=90)
        client.send("shop")
        client.expect("Clicked diamond")
        verify(backend, 2, player, 3)
        check_output(r"Found 1 matching item\(s\) on player ShopTester",
                       "minecraft:clear ShopTester minecraft:diamond 0")
        marker("joined-ShopTester")
        marker("party-ShopTester")
    backend.expect("ShopTester left the game")
    for period, values in [("Daily", "0 2 2"), ("Weekly", "0 0 2"), ("Monthly", "0 0 0")]:
        backend.send("adminvote resettotal " + period)
        backend.expect("Cleared totals of")
        backend.expect("Periods " + values, "vote total ShopTester")
        verify(backend, 2, player, 3)
    if failures:
        raise AssertionError(f"Failed feature checks: {failures}")
