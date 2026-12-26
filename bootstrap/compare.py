"""Compare the 2019 bootstrap with pinned trees from local Git clones."""
import json
from pathlib import Path
import subprocess
import sys

PINS = {
    "oriansj": "9e46a8da1df90032f1d270a49a6ef5d0cc909658",
    "blynn": "a1f1c47c9bb3ff6a45a0735ced84984396560535",
}
STAGES = Path("bootstrap/stages").read_text().split()
SEEDS = ["parenthetically", *STAGES[:3]]


def unpack(source):
    # These revisions use only quote, backslash and newline escapes.
    return "".join(json.loads(line) for line in source.splitlines()
                   if line.startswith(b'"')).encode("ascii")


def compare(name, repo):
    def read(path):
        return subprocess.check_output([
            "git", "--no-replace-objects", "-C", repo, "cat-file", "blob",
            f"{PINS[name]}:{path}",
        ])

    out = Path("build/compare") / name
    src = out / "src"
    src.mkdir(parents=True, exist_ok=True)
    for stage in STAGES[3:]:
        (src / stage).write_bytes(read(stage))

    if name == "oriansj":
        for seed in SEEDS:
            blob = seed.split(".")[0]
            (src / seed).write_bytes(unpack(read(f"blob/{blob}.source")))
    else:
        vm = read("vm.c")
        for seed in SEEDS[:-1]:
            definition = vm.split(f"char *{seed} =".encode(), 1)[1].split(b"\n;", 1)[0]
            (src / seed).write_bytes(unpack(definition))
        # Upstream derives the fourth seed from its readable singularity.
        boot = subprocess.check_output(["bash"], input=read("bootsingularity.sh"), cwd=src)
        (src / "singularity.seed").write_bytes(boot)

    subprocess.run(["sh", "bootstrap/build.sh", src, out], check=True)
    print(f"{'file':28} {'2019':>6} {name:>8}  bytes")
    for seed in SEEDS:
        report(seed, Path("bootstrap/lynn") / seed, src / seed)
    for stage in STAGES:
        path = f"stages/{stage}.ion"
        report(path, Path("build") / path, out / path)
    report("bridge.ion", Path("build/bridge.ion"), out / "bridge.ion")
    if not report("classy", Path("build/classy"), out / "classy"):
        raise SystemExit(f"{name} did not converge")


def report(label, left, right):
    a, b = left.read_bytes(), right.read_bytes()
    print(f"{label:28} {len(a):6} {len(b):8}  {'same' if a == b else 'different'}")
    return a == b


if not any(sys.argv[1:]):
    raise SystemExit("Set ORIANSJ or BLYNN to a local Git clone")
for name, repo in zip(PINS, sys.argv[1:]):
    if repo:
        compare(name, repo)
