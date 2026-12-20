"""Run against a fresh, disposable server directory prepared by Maven CI."""
import os
import re
import subprocess
import time
from contextlib import contextmanager
from pathlib import Path


def checked_line(raw):
    line = re.sub(r"\x1b\[[0-9;]*m|§.", "", raw).strip()
    print(line, flush=True)
    if ("Detected yml error" in line
            or re.search(r"[ /](?:ERROR|SEVERE)\]:\s*\[VotingPlugin\]", line)
            or "Error occurred while enabling VotingPlugin" in line
            or "Error occurred while disabling VotingPlugin" in line):
        raise RuntimeError(line)
    return line


@contextmanager
def server(boot):
    log = Path(f"boot-{boot}.log")
    with log.open("wb") as output, log.open(errors="replace") as console, subprocess.Popen(
        ["java", "-Xms512M", "-Xmx2G", "-jar", "spigot.jar", "--nojline", "nogui"],
        stdin=subprocess.PIPE, stdout=output, stderr=subprocess.STDOUT, text=True,
    ) as process:
        def send(command):
            print(">", command, flush=True)
            process.stdin.write(command + "\n")
            process.stdin.flush()

        def expect(pattern, command=None, timeout=60):
            deadline = time.monotonic() + timeout
            retry = 0
            partial = ""
            while time.monotonic() < deadline:
                if process.poll() is not None:
                    raise RuntimeError(f"Spigot exited early ({process.returncode})")
                if command and time.monotonic() >= retry:
                    send(command)
                    retry = time.monotonic() + 2
                partial += console.readline()
                if not partial.endswith("\n"):
                    time.sleep(0.1)
                    continue
                line = checked_line(partial)
                partial = ""
                if "Disabling VotingPlugin" in line:
                    raise RuntimeError(line)
                if re.search(pattern, line):
                    return
            raise TimeoutError(f"Missing console response: {pattern}")

        try:
            expect(r"Done \(.*\)! For help", timeout=180)
            yield send, expect
        finally:
            if process.poll() is None:
                try:
                    send("stop")
                    process.wait(timeout=90)
                except (BrokenPipeError, subprocess.TimeoutExpired):
                    process.kill()
                    process.wait()
                    raise
        # A normal stop disables the plugin. Still check for late errors,
        # including shutdown failures that leave the JVM exit code at zero.
        for raw in console:
            checked_line(raw)
        if process.returncode:
            raise RuntimeError(f"Spigot shutdown failed ({process.returncode})")


def verify(expect, votes):
    expect(rf"CI-total SmokeVoter {votes}$", "vote total SmokeVoter")
    expect(rf"CI-points SmokeVoter {votes * 3}$", "vote points SmokeVoter")


def main():
    if os.environ.get("MINECRAFT_EULA_ACCEPTED") != "true":
        raise SystemExit("Minecraft EULA acceptance required for this server")
    Path("eula.txt").write_text("eula=true\n")
    Path("server.properties").write_text(
        "server-ip=127.0.0.1\nonline-mode=false\nview-distance=3\n"
        "simulation-distance=3\ngenerate-structures=false\n"
    )
    plugin = Path("plugins/VotingPlugin")
    plugin.mkdir()
    (plugin / "Config.yml").write_text("""\
DataStorage: SQLITE
OnlineMode: false
AllowUnjoined: true
CountFakeVotes: true
PointsOnVote: 3
DisableUpdateChecking: true
Format:
  Commands:
    Vote:
      Total:
      - 'CI-total %player% %AllTimeTotal%'
      Points: 'CI-points %Player% %Points%'
""")
    (plugin / "VoteSites.yml").write_text("VoteSites:\n" + "".join(
        f"  {site}:\n    Enabled: true\n    Name: {site}\n    ServiceSite: {site}\n"
        f"    VoteURL: https://example.invalid/{site}\n    VoteDelay: 24\n"
        for site in ("FirstSite", "SecondSite")
    ))

    with server(1) as (send, expect):
        # Submit each vote once. Only read-only queries may be retried.
        send("adminvote vote SmokeVoter FirstSite")
        verify(expect, 1)
        send("adminvote reload")
        expect(r"VotingPlugin v.+ reloaded!")
        send("adminvote vote SmokeVoter SecondSite")
        verify(expect, 2)

    with server(2) as (_, expect):
        verify(expect, 2)
    print("Spigot votes, points, reload and restart passed")


if __name__ == "__main__":
    main()
