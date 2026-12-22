"""Exercise scheduled calendar changes in disposable JVMs, without admin resets."""
from collections import Counter
from contextlib import ExitStack
from datetime import datetime, timezone
from pathlib import Path
import re
import struct
import subprocess
import time
import uuid

import yaml

from identity import TABLE, sql
from platforms import HOST, ROOT, database, install_backend, install_proxy, write

PLAYER = "CalendarVoter"
NAMES = ("alpha", "beta")
EVENT = re.compile(r"Time change event: (DAY|WEEK|MONTH), Fake: false", re.I)


def position(clock, month, day, minute, second):
    # Update the same mapped file in place. Wall time continues at normal speed.
    target = datetime(2027, month, day, 23, minute, second, tzinfo=timezone.utc)
    with clock.open("r+b") as stream:
        stream.write(struct.pack("q", int(target.timestamp()) - int(time.time())))
    print("Calendar clock positioned at", target.isoformat())


def timed(command, clock):
    # Leave scheduling, watchdogs, file timestamps and the runner clock alone.
    return ["env", f"LD_PRELOAD={clock.with_suffix('.so')}",
            f"VP_CALENDAR_OFFSET={clock}", command[0], "-Duser.timezone=UTC",
            "-Duser.language=en", "-Duser.country=US", *command[1:]]


def totals(backends, verify, count, periods):
    for backend in backends:
        verify(backend, count, PLAYER)
        backend.expect(rf"CI-periods {PLAYER} {periods}$", f"vote total {PLAYER}", timeout=100)
    print("Verified daily / weekly / monthly:", periods, "on", len(backends), "backend(s)")


def vote(proxy, backends, site):
    if proxy:
        proxy.send(f"votingpluginproxy vote {PLAYER} {site} {uuid.uuid4()}")
        proxy.expect(f"Vote sent for {PLAYER} on {site}")
        for backend in backends:
            backend.expect(f"wire vote received from {PLAYER}/.* on {site}", timeout=90)
    else:
        backends[0].send(f"adminvote vote {PLAYER} {site}")


def check_events(logs, expected, coordinated):
    for path, offset in logs.items():
        with path.open("rb") as stream:
            stream.seek(offset)
            lines = stream.read().decode(errors="replace")
        proxy = path.parent.name == "proxy"
        origin = ("Detected time change from bungee: (DAY|WEEK|MONTH)" if coordinated and not proxy
                  else "Detected (day|week|month) changed, processing")
        for pattern in (EVENT, re.compile(origin, re.I)):
            events = Counter(name.upper() for name in pattern.findall(lines))
            if events != Counter(expected):
                raise AssertionError(f"{path}: {pattern.pattern} expected {expected}, got {events}")
        if proxy and not coordinated and lines.count("Global data not enabled, ignoring time change event") != len(expected):
            raise AssertionError("Proxy did not defer resets to local schedulers")
        print(path.parent.name, "automatic events verified", expected)


def staggered_reset(proxy, backends, verify, delayed, schema, month, day):
    alpha, beta = backends
    alpha.expect("Finished processing DAY changes", timeout=150)
    totals([alpha], verify, 1, "0 0 0")
    # Beta is still before midnight. Distinguish the one archived vote from
    # two new votes, and require actual receipts on both servers before release.
    for count, site in enumerate(("SecondSite", "FirstSite"), 2):
        vote(proxy, backends, site)
        totals(backends, verify, count, " ".join([str(count - 1)] * 3))
    print("Both backends received two votes between local resets")
    position(delayed, month, day, 59, 45)
    beta.expect("Finished processing DAY changes", timeout=150)
    totals(backends, verify, 3, "2 2 2")
    rows = sql(schema, f"SELECT DailyTotal, WeeklyTotal, MonthTotal, LastDailyTotal, "
                       f"LastWeeklyTotal, LastMonthTotal, AllTimeTotal, Points FROM {TABLE} "
                       f"WHERE PlayerName='{PLAYER}'")
    if rows != ["2\t2\t2\t1\t1\t1\t3\t9"]:
        raise AssertionError(f"Staggered rollover lost votes or overwrote archives: {rows}")
    vote(proxy, backends, "SecondSite")
    totals(backends, verify, 4, "3 3 3")
    time.sleep(7)
    totals(backends, verify, 4, "3 3 3")


def run(server, configure, verify, suite, coordinated=False):
    network = suite != "standalone"
    root = ROOT / ("calendar" + ("shared" if coordinated else "local"))
    root.mkdir()
    clock = root / "clock"
    clock.write_bytes(struct.pack("q", 0))
    subprocess.run(["gcc", "-O2", "-shared", "-fPIC", "-Wall", "-Werror",
                    Path(__file__).with_name("calendar_clock.c"), "-ldl",
                    "-o", clock.with_suffix(".so")], check=True)
    # Both files resolve to clock.so but only alpha shares the proxy offset.
    delayed = clock.with_suffix(".beta") if network and not coordinated else None
    if delayed:
        delayed.write_bytes(struct.pack("q", 0))
    db = database(root.name) if network else None
    sync = dict(Enabled=coordinated, UseMainMySQL=True)
    proxy = None
    backends = []
    folders = []
    with ExitStack() as stack:
        if network:
            folder = root / "proxy"
            bungee = suite == "bungee"
            data, cmd = install_proxy(folder, bungee, NAMES)
            write(data / "bungeeconfig.yml", dict(
                Database=db, BungeeMethod="REDIS", ProxyServerName="proxy1", AllowUnJoined=True,
                OnlineMode=False, UUIDLookup=False, Debug=True, SendVotesToAllServers=True,
                WaitForUserOnline=False, BungeeManageTotals=True, PointsOnVote=3, BlockedServers=[],
                WhiteListedServers=list(NAMES), Redis=dict(Host=HOST, Port=6379), GlobalData=sync))
            proxy = stack.enter_context(server(folder, timed(cmd, clock), "Listening on",
                                               "end" if bungee else "shutdown"))
            proxy.expect("Checking status with method: REDIS", "votingpluginproxy status")
            folders.append(folder)
        for index, name in enumerate(NAMES if network else NAMES[:1]):
            folder = root / name
            data, cmd = install_backend(folder, "paper", 25566 + index, "26.4.1")
            settings = dict(UseBungeecord=True, BungeeMethod="REDIS", Server=name, BungeeDebug=True,
                            Redis=dict(Host=HOST, Port=6379), GlobalData=sync) if network else None
            configure(data, db, settings)
            config = yaml.safe_load((data / "Config.yml").read_text())
            if delayed:
                # Only beta maintains highest totals. Both backends must share a single streak increment.
                config.update(UseHighestTotals=name == "beta", UseVoteStreaks=True,
                              UseMonthDateTotalsAsPrimaryTotal=False)
            config["Format"]["Commands"]["Vote"]["Total"].append(
                "CI-periods %player% %DailyTotal% %WeeklyTotal% %MonthlyTotal%")
            write(data / "Config.yml", config)
            offset = delayed if delayed and name == "beta" else clock
            backends.append(stack.enter_context(server(folder, timed(cmd, offset))))
            folders.append(folder)

        # US weeks start on Sunday. July 31, 2027 is Saturday, so on the
        # network a single midnight exercises all three transitions together.
        # Standalone isolates each one across Fri/Sat, Sat/Sun and Sun/Mon.
        cases = ([(7, 31, ["MONTH", "WEEK", "DAY"], "0 0 0", "1 1 1")] if network else
                 [(1, 29, ["DAY"], "0 1 1", "1 2 2"),
                  (1, 30, ["WEEK", "DAY"], "0 0 2", "1 1 3"),
                  (1, 31, ["MONTH", "DAY"], "0 1 0", "1 2 1")])
        position(clock, *cases[0][:2], 40, 0)
        if delayed:
            position(delayed, *cases[0][:2], 40, 0)
        # Let first-run marker initialization, GlobalData registration and
        # initial empty-table transitions settle before recording any votes.
        time.sleep(125)
        vote(proxy, backends, "FirstSite")
        totals(backends, verify, 1, "1 1 1")
        # Exercise a populated legacy table on Velocity. Bungee keeps the ordinary InnoDB path.
        legacy = suite == "velocity" and not coordinated
        if legacy:
            schema = db["Database"]
            engine = ("SELECT ENGINE FROM information_schema.TABLES WHERE TABLE_SCHEMA=DATABASE() "
                      f"AND TABLE_NAME='{TABLE}'")
            sql(schema, f"ALTER TABLE {TABLE} ENGINE=MyISAM")
            if sql(schema, engine) != ["MyISAM"]:
                raise AssertionError("Legacy users table fixture was not created")
        for count, (month, day, expected, reset, after) in enumerate(cases, 1):
            logs = {p: p.stat().st_size for p in (f / "console.log" for f in folders)}
            position(clock, month, day, 59, 45)
            if delayed:
                staggered_reset(proxy, backends, verify, delayed, db["Database"], month, day)
                # The late backend sees two current votes, but must rank the single archived vote.
                for name in NAMES:
                    directory = root / name / "plugins/VotingPlugin/TopVoter/Monthly"
                    files = list(directory.glob("*.yml"))
                    if not files:
                        raise AssertionError(f"No monthly archive on {name}")
                    archive = yaml.safe_load(max(files, key=lambda f: f.stat().st_mtime_ns).read_text())
                    if f"1: {PLAYER}: 1" not in archive["Monthly"]:
                        raise AssertionError(f"Wrong monthly award snapshot on {name}: {archive['Monthly']}")
                maintenance = sql(db["Database"], f"SELECT HighestDailyTotal, HighestWeeklyTotal, "
                                  f"HighestMonthlyTotal, WeekVoteStreak, MonthVoteStreak FROM {TABLE} "
                                  f"WHERE PlayerName='{PLAYER}'")
                if maintenance != ["1\t1\t1\t1\t1"]:
                    raise AssertionError(f"Shared period maintenance mismatch: {maintenance}")
                if legacy and sql(schema, engine) != ["InnoDB"]:
                    raise AssertionError("Rollover did not upgrade the legacy users table")
                check_events(logs, expected, coordinated)
                continue
            for backend in backends:
                if not coordinated:
                    backend.expect("Finished processing DAY changes", timeout=150)
                backend.expect("CI-periods " + PLAYER + " 0 ", "vote total " + PLAYER, timeout=150)
            totals(backends, verify, count, reset)
            vote(proxy, backends, "SecondSite" if count % 2 else "FirstSite")
            totals(backends, verify, count + 1, after)
            # Allow another scheduler poll to catch duplicate processing.
            time.sleep(7)
            totals(backends, verify, count + 1, after)
            check_events(logs, expected, coordinated)
