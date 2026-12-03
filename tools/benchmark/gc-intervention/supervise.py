"""Run the diagnostic with the user's approved, temporary daemon pause."""
import datetime
import json
import os
import pathlib
import signal
import subprocess
import sys

pid = int(sys.argv[1])
arguments = sys.argv[2:]
assert len(arguments) == 7
output = pathlib.Path(arguments[4])
assert not (output / 'STARTED').exists(), 'Choose a fresh attempt directory'
output.mkdir(parents=True, exist_ok=True)

def ps(field):
    return subprocess.check_output(['ps','-p',str(pid),'-o',field+'='],text=True).strip()

assert ps('comm').endswith('/mediaanalysisd'), 'Unexpected process; refusing to signal'
identity = ps('lstart')
assert 'T' not in ps('state'), 'Process was already stopped; preserve its state'
benchmark = monitor = None
paused = False
log = (output / 'supervisor.jsonl').open('a', buffering=1)

def record(event, **details):
    log.write(json.dumps(dict(utc=datetime.datetime.now(datetime.timezone.utc).isoformat(),event=event,**details))+'\n')

def interrupted(signum, frame):
    raise SystemExit(128 + signum)

signal.signal(signal.SIGTERM, interrupted)
signal.signal(signal.SIGINT, interrupted)
try:
    record('before-pause',pid=pid,identity=identity,state=ps('state'),cpu_time=ps('time'))
    os.kill(pid, signal.SIGSTOP)
    paused = True
    record('paused',state=ps('state'),cpu_time=ps('time'))
    monitor = subprocess.Popen(['python3','tools/benchmark/final-comparison-20261203/telemetry.py',str(output/'telemetry.jsonl'),str(output/'monitor-stop')])
    (output/'supervisor.pid').write_text(str(os.getpid())+'\n')
    benchmark = subprocess.Popen(['caffeinate','-i','sh','tools/benchmark/gc-intervention/run.sh',*arguments],start_new_session=True)
    result = benchmark.wait()
    record('benchmark-exit',returncode=result)
    sys.exit(result)
finally:
    # Restoration must run even if a process exits between poll() and killpg().
    signal.signal(signal.SIGTERM, signal.SIG_IGN)
    signal.signal(signal.SIGINT, signal.SIG_IGN)
    try:
        if benchmark is not None and benchmark.poll() is None:
            try:
                os.killpg(benchmark.pid, signal.SIGTERM)
                try: benchmark.wait(timeout=10)
                except subprocess.TimeoutExpired:
                    os.killpg(benchmark.pid,signal.SIGKILL)
                    benchmark.wait()
            except ProcessLookupError:
                pass
        (output/'monitor-stop').touch()
        if monitor is not None:
            try: monitor.wait(timeout=15)
            except subprocess.TimeoutExpired:
                monitor.terminate()
                monitor.wait()
    finally:
        if paused:
            try:
                if ps('lstart') == identity:
                    before = ps('time')
                    os.kill(pid,signal.SIGCONT)
                    record('restored',pid=pid,cpu_time_before_resume=before,state=ps('state'))
                else: record('original-process-gone',pid=pid)
            except (ProcessLookupError,subprocess.CalledProcessError):
                record('original-process-gone',pid=pid)
        log.close()
