import os
import sys
import re
import subprocess
import time
from shutil import which
from pathlib import Path
from urllib.request import urlopen
from urllib import error
import json
from io import BytesIO
from http.client import IncompleteRead
import tempfile
import zipfile

import jdk  # requires install-jdk package

mvn_repo: str
homedir: Path


def initialize_paths():
    global mvn_repo, homedir
    homedir = Path.home()
    mvn_repo = os.path.join(homedir, '.m2', 'repository', 'org', 'antlr', 'antlr4')


def latest_version():
    try:
        with urlopen("https://api.github.com/repos/antlr/antlr4/releases/latest", timeout=10) as response:
            s = response.read().decode("UTF-8")
            tag = json.loads(s)['tag_name']
            return tag.lstrip('v')
    except (error.URLError, error.HTTPError, TimeoutError, KeyError):
        pass
    print("Could not get latest version number, attempting to fall back to latest downloaded version...")
    if not os.path.isdir(mvn_repo):
        raise FileNotFoundError(
            f"Could not determine the latest ANTLR4 version and no cached versions were found in '{mvn_repo}'"
        )
    version_dirs = list(filter(lambda directory: re.match(r"[0-9]+\.[0-9]+\.[0-9]+", directory), os.listdir(mvn_repo)))
    version_dirs.sort(reverse=True)
    if len(version_dirs) == 0:
        raise FileNotFoundError("Could not find a previously downloaded antlr4 jar")
    else:
        latest_version_dir = version_dirs[0]
        print(f"Found version '{latest_version_dir}', this version may be out of date")
        return latest_version_dir


def antlr4_jar(version):
    jar = os.path.join(mvn_repo, version, f'antlr4-{version}-complete.jar')
    if os.path.exists(jar) and zipfile.is_zipfile(jar):
        return jar
    if os.path.exists(jar):
        print(f"Cached ANTLR JAR is invalid; replacing {jar}")
    return download_antlr4(jar, version)


def download_antlr4(jar, version):
    # The Maven artifact is named antlr4-<version>-complete.jar, while the
    # website download is named antlr-<version>-complete.jar. Cache either
    # source under the Maven artifact name used by the build templates.
    sources = (
        ("Maven Central", f"https://repo.maven.apache.org/maven2/org/antlr/antlr4/{version}/antlr4-{version}-complete.jar"),
        ("ANTLR website", f"https://github.com/antlr/website-antlr4/raw/refs/heads/gh-pages/download/antlr-{version}-complete.jar"),
    )
    attempts = 5
    missing = set()
    for attempt in range(1, attempts + 1):
        for source, url in sources:
            if source in missing:
                continue
            try:
                with urlopen(url, timeout=60) as response:
                    data = response.read()
                if not zipfile.is_zipfile(BytesIO(data)):
                    raise ValueError("response is not a JAR/ZIP file")
                os.makedirs(os.path.dirname(jar), exist_ok=True)
                temporary = None
                try:
                    with tempfile.NamedTemporaryFile(dir=os.path.dirname(jar),
                                                     prefix=f".antlr4-{version}-",
                                                     suffix=".tmp", delete=False) as output:
                        temporary = output.name
                        output.write(data)
                    os.replace(temporary, jar)
                finally:
                    if temporary and os.path.exists(temporary):
                        os.unlink(temporary)
                print(f"Cached antlr4-{version}-complete.jar from {source}")
                return jar
            except error.HTTPError as exc:
                print(f"{source} HTTP {exc.code} for ANTLR {version}")
                if exc.code == 404:
                    missing.add(source)
                exc.close()
            except (error.URLError, TimeoutError, IncompleteRead, OSError, ValueError) as exc:
                print(f"{source} download failed for ANTLR {version}: {exc}")
        if len(missing) == len(sources):
            break
        if attempt < attempts:
            print("Retrying ANTLR download...")
            time.sleep(20)
    return None


def find_bin_dir(install_dir):
    for root, dirs, files in os.walk(install_dir):
        if root.endswith("bin"):
            return root
    return None


def install_jre(java_version='11'):
    USER_DIR = os.path.expanduser("~")
    JRE_DIR = os.path.join(USER_DIR, ".jre")
    if os.path.exists(JRE_DIR):
        for f in os.listdir(JRE_DIR):
            if f.startswith(f"jdk-{java_version}"):
                install_dir = os.path.join(JRE_DIR, f)
                bindir = find_bin_dir(install_dir)
                java = os.path.join(bindir, 'java')
                return java

    r = input(f"ANTLR tool needs Java to run; install Java JRE 11 yes/no (default yes)? ")
    if r.strip().lower() not in {'yes', 'y', ''}:
        exit(1)
    install_dir = jdk.install(java_version, jre=True)
    print(f"Installed Java in {install_dir}; remove that dir to uninstall")
    bindir = find_bin_dir(install_dir)
    if bindir is None:
        print(f"Can't find bin/java in {install_dir}; installation failed")
        return None
    java = os.path.join(bindir, 'java')
    return java


def install_jre_and_antlr(version):
    jar = antlr4_jar(version)
    java = which("java")
    if java is None:
        java = install_jre()
    if jar is None or java is None:
        exit(1)
    CHECK_JRE_VERSION = False
    if CHECK_JRE_VERSION:
        p = subprocess.Popen([java, '--version'], stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        out, err = p.communicate()
        out = out.decode("UTF-8").split('\n')[0]
        print(f"Running {out}")
    return jar, java


def process_args():
    argv = sys.argv[1:]
    unparsed_args = []
    version = None
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == "-v":
            if i + 1 >= len(argv):
                print("argument -v: expected one argument")
                sys.exit(1)
            version = argv[i + 1]
            i += 2
            continue
        unparsed_args.append(arg)
        i += 1

    return unparsed_args, (
            version or os.environ.get("ANTLR4_TOOLS_ANTLR_VERSION") or latest_version()
    )


def run_cli(entrypoint):
    initialize_paths()
    args, version = process_args()
    print(f"Using ANTLR version {version}")
    jar, java = install_jre_and_antlr(version)
    cp = subprocess.run([java, '-cp', jar, entrypoint] + args)
    sys.exit(cp.returncode)


def tool():
    """Entry point to run antlr4 tool itself"""
    run_cli('org.antlr.v4.Tool')


def interp():
    """Entry point to run antlr4 profiling using grammar and input file"""
    run_cli('org.antlr.v4.gui.Interpreter')


if __name__ == '__main__':
    tool()
