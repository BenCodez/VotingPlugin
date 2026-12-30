"""Rewards on real servers with real players: every effect exactly once, also over a restart.

Run only in a disposable directory with VotingPlugin.jar. AdvancedCore's pull requests run this too.
"""
import json
import os
from collections import Counter
from contextlib import contextmanager
from pathlib import Path
import re
import shutil
import subprocess
import sys
import time
import traceback
import zipfile

import yaml

from identity import sql, TABLE
from platforms import JAVA21, ROOT, database, install_backend, write
from smoke import configure, server

VERSION = "1.21.8"
HERE = Path(__file__).parent
THROWING = "com.bencodez.votingplugin.tests.live.CiThrow"
# Long enough to stop the server first, also on a slow runner.
DELAY = 60
POINTS = dict(online=10, queued=10, throws=10, delayed=10)


def reward(name, *commands, **options):
    """Points between two commands, so a reward that stops halfway is noticed."""
    return dict(Commands=[f"say CI-{name}-before-%player%", *commands], Points=POINTS[name],
                Rewards={"Commands": [f"say CI-{name}-after-%player%"]}, **options)


SITES = {
    "OnlineSite": reward("online"),
    # Empty lines used to reach Paper after the first grant. The normal
    # login and restart assertions count both markers and the points exactly once.
    "QueuedSite": reward("queued", "", "   ", "/", "/  "),
    # A blank slot must not end the list or replay the preceding command.
    "CommandSite": dict(Commands=["say CI-command-before-%player%", "", "/ ",
                                  "say CI-command-after-%player%"]),
    # Keep the failed command in slot 3, after a valid command and a blank.
    "ThrowSite": reward("throws", "", "cithrow live"),
    "DelayedSite": reward("delayed", Delayed=dict(Enabled=True, Seconds=DELAY)),
}


class Player:
    """Counts what one player received over every boot and server."""

    def __init__(self, name):
        self.name = name
        self.logs = []

    def effects(self):
        text = "\n".join(log.read_text(errors="replace") for log in self.logs if log.exists())
        return Counter(re.findall(rf"\] CI-(\w+-\w+)-{self.name}\b", text))

    def expect(self, *rewards, timeout=30):
        """The listed rewards were given completely and exactly once, and no others."""
        wanted = Counter(f"{name}-{part}" for name in rewards for part in ("before", "after"))
        deadline = time.monotonic() + timeout
        while self.effects() != wanted and time.monotonic() < deadline:
            time.sleep(.25)
        time.sleep(3)  # A second delivery would follow shortly.
        if self.effects() != wanted:
            raise AssertionError(f"{self.name}: expected {dict(wanted)}, got {dict(self.effects())}")
        print("Verified rewards", self.name, *rewards)


def install_command(folder, command):
    """Compile the throwing command against the API that this server unpacks."""
    jar = command[command.index("-jar") + 1]
    subprocess.run([JAVA21, "-Dpaperclip.patchonly=true", "-jar", jar], cwd=folder, check=True, timeout=300)
    libraries = [str(path) for path in (folder / "libraries").rglob("*.jar")]
    build = folder / "ci-throw"
    subprocess.run([Path(JAVA21).with_name("javac"), "-proc:none", "-cp", os.pathsep.join(libraries), "-d", build,
                    HERE.parents[1] / "VotingPlugin/src/test/java" / (THROWING.replace(".", "/") + ".java")], check=True)
    with zipfile.ZipFile(folder / "plugins/CiThrow.jar", "w") as plugin:
        name = THROWING.replace(".", "/") + ".class"
        plugin.write(build / name, name)
        plugin.writestr("plugin.yml", json.dumps({
            "name": "CiThrow", "main": THROWING, "version": "1", "api-version": "1.21",
            "folia-supported": True, "commands": {"cithrow": {}}}))


def install(folder, kind, port, db, name):
    data, command = install_backend(folder, kind, port, VERSION)
    configure(data, db)
    config = yaml.safe_load((data / "Config.yml").read_text())
    config["PointsOnVote"] = 0
    write(data / "Config.yml", config)
    # Reproduce the reported inline reward exactly, including the empty entry.
    write(data / "VoteSites.yml", {"EverySiteReward": {"Commands": [""]}, "VoteSites": {
        site: dict(Enabled=True, Name=site, ServiceSite=site, VoteURL="https://example.invalid/",
                   VoteDelay=24, Rewards=rewards) for site, rewards in SITES.items()}})
    # On a shared database a delayed reward belongs to the server with this name.
    write(data / "BungeeSettings.yml", {"UseBungeecord": False, "Server": name})
    install_command(folder, command)
    return folder, command, port


def check_legacy_recovery(console):
    """Use a synthetic, never-connected player in this runner's fresh rewards schema."""
    player = "RecoveryTest"
    uid = "ba40530e-b876-43d5-b980-377bee532ee9"
    pending = "%line%".join(["QueuedSite"] * 36)
    later = "%line%".join(["OnlineSite"] * 108)
    sql("rewards", f"INSERT INTO {TABLE} (UUID, PlayerName, OfflineVotes, OfflineVotesRewardPending) "
                   f"VALUES ('{uid}', '{player}', '{pending}%line%{later}', '{pending}')")
    console.expect(f"{uid} pending=36", "av OfflineVoteRecovery list")
    command = f"av OfflineVoteRecovery {player}"
    for action in ("partial", "delivered"):
        console.send(f"{command} status")
        console.expect("pending=36, queued=144, prefixMatches=true")
        console.send(f"{command} {action}")
        console.expect("No changes made.*ALL backend servers")
        console.send(f"{command} {action}")
        console.expect(rf"recovery applied \({action}\) for {uid}")
    remaining = sql("rewards", f"SELECT OfflineVotes FROM {TABLE} WHERE UUID='{uid}' "
                               "AND OfflineVotesRewardPending=''")
    if remaining != [later]:
        raise AssertionError("Expected only the 108 appended votes after legacy recovery")


def install_clients(root):
    clients = root / "clients"
    clients.mkdir()
    subprocess.run(["npm", "install", "--ignore-scripts", "--no-audit", "--no-fund",
                    "minecraft-protocol@1.68.0"], cwd=clients, check=True)
    shutil.copy(HERE / "player.cjs", clients)
    return clients


@contextmanager
def booted(backend, players):
    folder, command, _ = backend
    with server(folder, command) as console:
        for player in players:
            player.logs.append(folder / "console.log")
        yield console
    # The next boot renames the log, so keep this one under its own name.
    saved = folder / f"boot-{len(players[0].logs)}.log"
    shutil.copy(folder / "console.log", saved)
    for player in players:
        player.logs[-1] = saved


@contextmanager
def client(clients, backend, console, player):
    home = clients / f"{player.name}-{time.monotonic_ns()}"
    home.mkdir()
    with server(home, ["node", clients / "player.cjs", str(backend[2]), player.name], "Player ready"):
        console.expect(f"{player.name} joined the game")
        yield
    console.expect(f"{player.name} left the game")


def run(kind, storage):
    root = ROOT / f"rewards-{kind}-{storage}"
    db = database("rewards") if storage == "mysql" else None
    survival = install(root / "survival", kind, 25566, db, "survival")
    lobby = install(root / "lobby", kind, 25567, db, "lobby") if db else None
    clients = install_clients(root)
    online, queued = Player("OnlineVoter"), Player("QueuedVoter")
    # Command-only rewards also resolve vote totals on the player owner after a claim.
    commands = [Player(f"CommandTest{i}") for i in range(3)] if (kind, storage) == ("paper", "sqlite") else []

    def boot(backend):
        return booted(backend, (online, queued, *commands))

    def joined(backend, console, player):
        return client(clients, backend, console, player)

    def points(console, player, amount):
        console.expect(rf"CI-points {player.name} {amount}$", f"vote points {player.name}")

    with boot(survival) as console:
        console.send("adminvote vote QueuedVoter QueuedSite")
        console.expect("CI-total QueuedVoter 1$", "vote total QueuedVoter")
        queued.expect()
        with joined(survival, console, queued):
            queued.expect("queued")
            points(console, queued, 10)
            console.expect("No pending offline reward batch .*Queued votes=0", "av OfflineVoteRecovery QueuedVoter status")
        for player in commands:
            console.send(f"adminvote vote {player.name} CommandSite")
            console.expect(f"CI-total {player.name} 1$", f"vote total {player.name}")
            with joined(survival, console, player):
                player.expect("command")
                console.expect("No pending offline reward batch .*Queued votes=0",
                               f"av OfflineVoteRecovery {player.name} status")
        with joined(survival, console, online):
            console.send("adminvote vote OnlineVoter OnlineSite")
            online.expect("online")
            console.send("adminvote vote OnlineVoter ThrowSite")
            online.expect("online", "throws")
            if "CI command failed for live" not in (survival[0] / "console.log").read_text(errors="replace"):
                raise AssertionError("The failed command was not reported")
            points(console, online, 20)
            console.send("adminvote vote OnlineVoter DelayedSite")
            console.expect("CI-total OnlineVoter 3$", "vote total OnlineVoter")
            due = time.monotonic() + DELAY
    if time.monotonic() >= due:
        raise RuntimeError("The server stopped too late to test a pending reward")
    online.expect("online", "throws")  # Still pending, not given early.

    if lobby:
        with boot(lobby) as console, joined(lobby, console, online):
            time.sleep(max(0, due + 5 - time.monotonic()))
            online.expect("online", "throws")
            points(console, online, 20)
    with boot(survival) as console:
        with joined(survival, console, online):
            online.expect("online", "throws", "delayed", timeout=DELAY + 30)
            points(console, online, 30)
        for player, amount, rewards in ((online, 30, ("online", "throws", "delayed")), (queued, 10, ("queued",))):
            with joined(survival, console, player):
                player.expect(*rewards)
                points(console, player, amount)
        if db:
            check_legacy_recovery(console)
    # Nothing was given again while the players left and the server stopped.
    online.expect("online", "throws", "delayed")
    queued.expect("queued")
    # CiThrow succeeds on a second invocation. Count attempts across all boots
    # so an accidental retry cannot hide behind that success.
    attempts = sum(log.read_text(errors="replace").count("CI-throw-attempt live") for log in online.logs)
    if attempts != 1:
        raise AssertionError(f"Expected one failed command attempt across all boots, got {attempts}")
    for player in commands:
        player.expect("command")


def main():
    failed = []
    stages = {f"{kind.title()} {storage}": lambda kind=kind, storage=storage: run(kind, storage)
              for kind, storage in (("paper", "sqlite"), ("paper", "mysql"), ("folia", "sqlite"))}
    stages["Accepted Votifier votes"] = accepted.standalone
    stages["Accepted proxy votes"] = accepted.proxy
    if len(sys.argv) > 2:  # A local run can name single stages.
        stages = {name: stages[name] for name in sys.argv[2:]}
    for name, stage in stages.items():
        started = time.monotonic()
        print(f"::group::rewards {name}")
        try:
            stage()
        except Exception:
            traceback.print_exc()
            failed.append(name)
        finally:
            print("::endgroup::")
        result = "FAIL" if name in failed else "PASS"
        print(name, result)
        if summary := os.environ.get("GITHUB_STEP_SUMMARY"):
            with open(summary, "a", encoding="utf-8") as file:
                print(f"- rewards / {name} — **{result}** ({round(time.monotonic() - started)}s)", file=file)
    if failed:
        raise SystemExit(f"Failed: {failed}")


if __name__ == "__main__":
    import accepted  # It uses the helpers above.
    main()
