"""Disposable server installs for the GitHub-hosted integration jobs."""
import hashlib
import json
import os
import shutil
import subprocess
from pathlib import Path

import yaml

ROOT = Path.cwd()
JAVA21 = os.environ.get("JAVA_HOME_21_X64", "/usr/lib/jvm/temurin-21-jdk-amd64") + "/bin/java"
JAVA = ["java", "-XX:ActiveProcessorCount=2", "-Xms256M", "-Xmx1536M"]
PLUGIN = ROOT / "VotingPlugin.jar"
DRIVER = "89f33b8c6ab5778a6d8bfafcc4d9226ddfd3439460863e9bcf3209730ed92596"
NEO = "21.1.211"
HOST = "127.0.0.1"


def download(url, target=None, digest=None):
    args = ["curl", "-fsSL", "--retry", "4", "--max-time", "150", "-A",
            "VotingPlugin-CI/1.0 (https://github.com/BenCodez/VotingPlugin)", url]
    if target is None:
        return json.loads(subprocess.check_output(args))
    if not target.exists():
        temp = target.with_suffix(".part")
        subprocess.run(args + ["-o", temp], check=True)
        if digest and hashlib.sha256(temp.read_bytes()).hexdigest() != digest:
            raise RuntimeError(f"Checksum mismatch for {target}")
        temp.rename(target)
    return target


def fill(project, version):
    jar = ROOT / f"{project}-{version}.jar"
    if jar.exists():
        return jar
    url = f"https://fill.papermc.io/v3/projects/{project}/versions/{version}/builds"
    builds = download(url)
    build = next((b for b in builds if b["channel"] == "STABLE"), builds[0])
    item = build["downloads"]["server:default"]
    print(project, version, build["id"], build["channel"])
    return download(item["url"], jar, item["checksums"]["sha256"])


def write(path, config):
    path.write_text(yaml.safe_dump(config, sort_keys=False))


def database(name):
    # Ubuntu runner's preinstalled MySQL. Use a fresh schema for each stage.
    subprocess.run(["mysql", "-uroot", "-e", f"CREATE DATABASE {name}"],
                   env=dict(os.environ, MYSQL_PWD="root"), check=True)
    return dict(Host=HOST, Port=3306, Database=name, Username="root",
                Password="root", MaxConnections=5, DbType="MYSQL")


def install_backend(folder, kind, port, version, *, online=False):
    if os.environ.get("MINECRAFT_EULA_ACCEPTED") != "true":
        raise RuntimeError("Minecraft EULA acceptance required")
    neo = kind == "neoforge"
    data = folder / ("config/votingplugin" if neo else "plugins/VotingPlugin")
    data.mkdir(parents=True)
    (folder / "eula.txt").write_text("eula=true\n")
    (folder / "server.properties").write_text(
        f"server-ip={HOST}\nserver-port={port}\nonline-mode={str(online).lower()}\n"
        "enforce-secure-profile=false\nview-distance=3\nsimulation-distance=3\n"
        "generate-structures=false\nspawn-protection=0\n")
    if neo:
        url = f"https://maven.neoforged.net/releases/net/neoforged/neoforge/{NEO}"
        jar = download(f"{url}/neoforge-{NEO}-installer.jar", ROOT / "installer.jar",
                       "8c88092ff8761e60331e09cc45fd1e0b78a2f281132e07f8a81ad21d1bf81a0b")
        subprocess.run([JAVA21, "-jar", jar, "--installServer"], cwd=folder,
                       check=True, timeout=600)
        (folder / "mods").mkdir(exist_ok=True)
        shutil.copy(PLUGIN, folder / "mods")
        download("https://github.com/BenCodez/MySQLDriver/releases/download/"
                 "v1.1/NeoForge-MySQLDriver-1.1.jar", folder / "mods/NeoForge-MySQLDriver-1.1.jar",
                 "7b240bad21ce8170728e7ccc5859830d5ee2363f115248ff94da6c34fe7638f7")
        command = [JAVA21, *JAVA[1:], f"@libraries/net/neoforged/neoforge/{NEO}/unix_args.txt", "nogui"]
    else:
        shutil.copy(PLUGIN, folder / "plugins")
        command = [JAVA21 if version.startswith("1.") else "java", *JAVA[1:], "-Dterminal.jline=false", "-Dterminal.ansi=false",
                   "-jar", fill(kind, version), "nogui"]
    return data, command


def install_proxy(folder, bungee, names, *, online=False):
    data = folder / "plugins" / ("VotingPlugin" if bungee else "votingplugin")
    data.mkdir(parents=True)
    shutil.copy(PLUGIN, folder / "plugins")
    addresses = {name: f"{HOST}:{25566+i}" for i, name in enumerate(names)}
    if bungee:
        jar = download("https://ci.md-5.net/job/BungeeCord/lastSuccessfulBuild/artifact/"
                       "bootstrap/target/BungeeCord.jar", ROOT / "bungee.jar")
        write(folder / "config.yml", {
            "online_mode": online, "ip_forward": True,
            "listeners": [{"host": HOST + ":25565", "priorities": list(names),
                           "forced_hosts": {}, "query_enabled": False}],
            "servers": {n: {"address": addr, "restricted": False, "motd": n}
                        for n, addr in addresses.items()}})
    else:
        jar = fill("velocity", "3.5.0-SNAPSHOT")
        driver = download("https://github.com/BenCodez/MySQLDriver/releases/download/"
                          "v1.1/MySQLDriver-1.1.jar", ROOT / "MySQLDriver.jar", DRIVER)
        shutil.copy(driver, folder / "plugins")
        (folder / "velocity.toml").write_text(
            f'config-version = "2.7"\nbind = "127.0.0.1:25565"\nonline-mode = {str(online).lower()}\n'
            'force-key-authentication = false\nplayer-info-forwarding-mode = "NONE"\n'
            '[servers]\n' + ''.join(f'{n} = "{addr}"\n' for n, addr in addresses.items())
            + 'try = ["alpha"]\n[forced-hosts]\n'
            + ''.join(f'"{n}.test" = ["{n}"]\n' for n in names)
            + '[advanced]\nlogin-ratelimit = 0\n')
    return data, [*JAVA, "-Dterminal.jline=false", "-Dterminal.ansi=false", "-jar", jar]
