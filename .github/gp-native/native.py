"""Run the JIT GP pool comparison on one native AArch64 runner."""
import csv
import os
import platform
import random
import statistics as stats
import subprocess
import time
import zlib
from pathlib import Path

root = Path(__file__).resolve().parent
if platform.machine() != 'aarch64':
    raise RuntimeError('Native AArch64 required')
cores = os.sched_getaffinity(0)
os.sched_setaffinity(0, {max(cores)})
print('ARM64 CPU', max(cores), platform.platform())
cases = list(csv.DictReader((root / 'inputs.csv').open()))
rng = random.Random(22715)
metrics = {case['case']: [] for case in cases}
for trial in range(12):
    rng.shuffle(cases)
    for case in cases:
        name = case['case']
        script = case['kind'] == 'scripts'
        path = (Path('benchmark') if script else root) / case['script']
        args = [str(path)] + ([] if script else [name]) + ([case['size']] if case['size'] else [])
        ns = {}
        for pool in ([6,8] if trial % 2 == 0 else [8,6]):
            t = time.monotonic_ns()
            p = subprocess.run([f'target/release/gp{pool}', *args], capture_output=True, timeout=60)
            elapsed = time.monotonic_ns() - t
            if p.returncode or b'panicked at' in p.stderr:
                raise RuntimeError((name, p.returncode, p.stderr[-1200:]))
            if script:
                value = zlib.crc32(p.stdout)
                ns[pool] = elapsed
            else:
                warm, ns[pool], value = map(int, p.stdout.split())
            if value != int(case['checksum']):
                raise RuntimeError((name, pool, value, case['checksum']))
        metrics[name].append(ns[8] / ns[6])
        print('PAIR', name, trial, ns[6], ns[8], flush=True)
ratios = []
for name, values in metrics.items():
    ratio = stats.median(values)
    print('ARM64_FIFO', name, round((ratio - 1) * 100, 3))
    if name != 'two_pins':
        ratios.append(ratio)
print('ARM64_FIFO overall', round((stats.geometric_mean(ratios) - 1) * 100, 3))
