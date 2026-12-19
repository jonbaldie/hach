import os, re, statistics, subprocess, sys, tempfile, time, uuid
from pathlib import Path

root = Path(__file__).resolve().parent
scenario, repetitions, *recipes = sys.argv[1:]
cases = {"same": None, "docs": "README.md", "test": "test/Spec.hs", "app": "app/Main.hs"}
target = cases[scenario]
samples = {name: [] for name in recipes}
errors = 0
with tempfile.TemporaryDirectory(dir=root) as d:
    context = Path(d)
    subprocess.run(["git", "checkout-index", "--all", "--prefix=" + d + "/"], check=True)
    initial = (context / target).read_bytes() if target else None
    for i in range(int(repetitions)):
        marker = uuid.uuid4().hex
        if target:
            (context / target).write_bytes(initial + f"\n-- {marker}\n".encode())
        for name in recipes:
            (context / "dev.Dockerfile").write_bytes((root / name).read_bytes())
            log = root / f"{name}-{scenario}-{marker}.log"
            cmd = ["docker", "buildx", "build", "--builder", os.environ["B"], "--progress=plain", "--output=type=cacheonly", "-f", "dev.Dockerfile", "."]
            start = time.monotonic()
            with log.open("w") as output:
                run = subprocess.run(cmd, cwd=context, stdout=output, stderr=subprocess.STDOUT)
            seconds = time.monotonic() - start
            data = log.read_text(errors="replace")
            modules = len(re.findall(r"\[\s*\d+ of\s+\d+\] Compiling ", data))
            errors += int(run.returncode != 0)
            print(log.name, f"{seconds:.2f}s", "modules", modules, "cached", data.count(" CACHED"), "errors", errors, flush=True)
            run.check_returncode()
            samples[name].append((modules, seconds))
for name, values in samples.items():
    for key, vs in zip(("modules", "seconds"), zip(*values)):
        print(name, scenario, len(values), key, "median", round(statistics.median(vs), 2), "range", round(min(vs), 2), round(max(vs), 2), "errors", errors)
