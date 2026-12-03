"""Lightweight 60-second system snapshots; no settings are changed."""
import datetime
import json
import pathlib
import subprocess
import sys
import time

output = pathlib.Path(sys.argv[1])
stop = pathlib.Path(sys.argv[2])
commands = [
    ['pmset', '-g', 'batt'],
    ['sysctl', 'vm.swapusage'],
    ['vm_stat'],
    ['memory_pressure', '-Q'],
    ['iostat', '-c', '2', '-w', '1'],
    ['ps', '-axo', 'pid,pcpu,rss,comm'],
]
with output.open('a', buffering=1) as log:
    while not stop.exists():
        sample = {'utc': datetime.datetime.now(datetime.timezone.utc).isoformat()}
        for command in commands:
            try:
                result = subprocess.run(command, capture_output=True, text=True, timeout=10)
                text = result.stdout
                if command[0] == 'ps':
                    lines = text.splitlines()
                    text = '\n'.join(lines[:1] + sorted(lines[1:], key=lambda x: float(x.split()[1]), reverse=True)[:12])
                sample[' '.join(command)] = {'returncode': result.returncode, 'stdout': text, 'stderr': result.stderr}
            except Exception as exc:
                sample[' '.join(command)] = {'error': str(exc)}
        log.write(json.dumps(sample) + '\n')
        for _ in range(60):
            if stop.exists():
                break
            time.sleep(1)
