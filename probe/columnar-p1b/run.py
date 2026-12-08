"""Run fresh processes serially on the measurement host. See --help to select runs."""

import argparse
from contextlib import contextmanager
from dataclasses import dataclass
from datetime import datetime, timezone
import fcntl
from hashlib import file_digest
import json
import os
from pathlib import Path
import shlex
import signal
import stat
import subprocess
import time


ROOT = Path(__file__).resolve().parent
VARIANTS = ("dev", "boxed", "unboxed")
SHAPES = ("irregular", "mixed", "first-exception", "last-split", "alternating",
          "self-trade", "zero-terms", "unshared")
UPDATES = ("prepend", "append", "large-small", "small-large", "fork")
EXACT_ROWS = (10_000, 100_000)
EXACT_CHUNKS = (1, 8, 32)
EXACT_UPDATES = 200
RUN_LIMIT = 900
TOTAL_LIMIT = 3 * 3600
LOCK_LIMIT = 2 * 3600
LOAD_LIMIT = 15 * 60
UPTIME_LIMIT = 5
SIGNALS = (signal.SIGINT, signal.SIGTERM, signal.SIGHUP)
# Scale runs: companies, estimate (s), per-process limit (s), heap flags. -M
# stops a process before the 36 GB host swaps. GHC compacts the oldest
# generation once live data passes -c percent of -M (default 30), so the
# million-company runs set -c100: live data there reaches about 11 GB.
SCALE_COUNTS = ((100_000, 120, 1800, ("-M30g",)),
                (1_000_000, 1200, 3 * 3600, ("-M34g", "-c100")))


@dataclass(frozen=True)
class Case:
    program: str
    arguments: tuple
    repeats: int
    estimate: int
    variants: tuple = VARIANTS
    rts: tuple = ()
    limit: int = RUN_LIMIT
    binary_suffix: str = ""


CASES = {
    "model": Case("Model", ("10000",), 3, 6),
    "model-n1000": Case("Model", ("1000",), 1, 1),
    "model-n3000": Case("Model", ("3000",), 1, 2),
    "model-1g": Case("Model", ("10000",), 2, 8, rts=("-A1g",)),
    "model-map-closing": Case("Model", ("10000", "--map-closing"), 2, 15),
    "model-bulk": Case("Model", ("10000", "--bulk-query"), 2, 6),
    "model-shared": Case("Model", ("10000", "--shared-columns"), 2, 6),
    "model-bulk-shared": Case("Model", ("10000", "--bulk-query", "--shared-columns"),
                              2, 6),
    "model-bulk-1g": Case("Model", ("10000", "--bulk-query"), 2, 8, rts=("-A1g",)),
    "model-shared-1g": Case("Model", ("10000", "--shared-columns"), 2, 8, rts=("-A1g",)),
    "model-bulk-shared-1g": Case("Model", ("10000", "--bulk-query", "--shared-columns"),
                                 2, 8, rts=("-A1g",)),
    "model-bulk-shared-256m": Case("Model", ("10000", "--bulk-query", "--shared-columns"),
                                   2, 6, rts=("-A256m",)),
    "model-256m": Case("Model", ("10000",), 2, 6, ("dev",), ("-A256m",)),
    "digest": Case("Model", ("10000", "--digest-both"), 1, 30),
    "model-residency": Case("Model", ("10000", "--residency"), 1, 30),
    "model-map-closing-peak": Case("Model", ("10000", "--map-closing", "--peak"), 1, 30),
    "model-peak": Case("Model", ("10000", "--peak"), 1, 30),
    "model-shared-residency": Case("Model", ("10000", "--residency", "--shared-columns"), 1, 30),
    "model-shared-peak": Case("Model", ("10000", "--peak", "--shared-columns"), 1, 30),
    "model-bulk-shared-peak": Case("Model", ("10000", "--peak", "--bulk-query", "--shared-columns"),
                                   1, 30),
    "model-closing-split": Case("Model", ("10000", "--closing-split"), 1, 30),
    "model-closing-split-256m": Case("Model", ("10000", "--closing-split"), 1, 30,
                                    rts=("-A256m",)),
    "model-bulk-shared-closing-split": Case(
        "Model", ("10000", "--closing-split", "--bulk-query", "--shared-columns"), 1, 30),
    "model-bulk-shared-closing-split-256m": Case(
        "Model", ("10000", "--closing-split", "--bulk-query", "--shared-columns"), 1, 30,
        rts=("-A256m",)),
    "fixed-price": Case("FixedPriceIO", ("--time",), 2, 5),
    "fixed-price-digest": Case("FixedPriceIO", ("--digest",), 1, 5),
    **{
        f"exact-{rows}-{chunks}-{direction}-{key}{suffix}": Case(
            "ExactUpdate",
            (str(rows), str(chunks), str(EXACT_UPDATES), direction, key, *preparation),
            2,
            5,
        )
        for rows in EXACT_ROWS
        for chunks in EXACT_CHUNKS
        for direction in ("prepend", "append")
        for key in ("existing", "new")
        for suffix, preparation in (("", ()), ("-prepared", ("prepared",)))
    },
    **{
        f"scale-{count}{suffix}": Case("Model", (str(count), *flags), 1, estimate,
                                       rts=(*extra, *heap), limit=limit)
        for count, estimate, limit, heap in SCALE_COUNTS
        for suffix, flags, extra in (
            ("", (), ()),
            ("-peak", ("--peak",), ()),
            ("-residency", ("--residency",), ()),
            ("-bulk-shared-256m", ("--bulk-query", "--shared-columns"), ("-A256m",)),
            ("-closing-split", ("--closing-split",), ()),
            ("-bulk-shared-closing-split-256m",
             ("--closing-split", "--bulk-query", "--shared-columns"), ("-A256m",)),
        )
    },
    **{shape: Case("Adverse", (shape, "100000"), 2, 5) for shape in SHAPES},
    **{f"{shape}-counts": Case("Adverse", (shape, "100000", "--counts"), 1, 5)
       for shape in SHAPES},
    **{update: Case("Adverse", (update, "100000"), 2, 5) for update in UPDATES},
    **{f"{update}-10000": Case("Adverse", (update, "10000"), 2, 5)
       for update in ("prepend", "append", "fork")},
    **{
        f"owners-{count}{suffix}": Case(
            "Model", (str(count), "--owners", *options), 1, estimate,
            rts=heap, limit=limit, binary_suffix="-owners",
        )
        for count, estimate, limit, heap in (
            (10_000, 60, RUN_LIMIT, ()), (100_000, 600, 1800, ("-M30g",))
        )
        for suffix, options in (("", ()), ("-bulk-shared", ("--bulk-query", "--shared-columns")))
    },
}


def schedule(case_names, versions, rounds, bin_dir):
    for name in case_names:
        case = CASES[name]
        for rep in sorted(set(rounds)):
            if rep > case.repeats:
                continue
            offset = (rep - 1) % len(VARIANTS)
            for variant in VARIANTS[offset:] + VARIANTS[:offset]:
                if variant not in versions or variant not in case.variants:
                    continue
                binary = bin_dir / f"{variant}{case.binary_suffix}-{case.program}"
                rts = ["-N1", "-T"]
                if name != "digest" and not name.endswith(("-counts", "-digest", "-residency")):
                    rts.append("-s")
                command = [str(binary), *case.arguments, "+RTS", *rts, *case.rts]
                yield name, variant, rep, command


def pause(deadline, interval, error):
    remaining = deadline - time.monotonic()
    if remaining <= 0:
        raise TimeoutError(error)
    time.sleep(min(remaining, interval))
    if time.monotonic() >= deadline:
        raise TimeoutError(error)


def remove_stale_lock(lock):
    try:
        lock_fd = os.open(lock, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW)
    except OSError:
        return None
    try:
        # Serialize cleaners on this directory inode, even if the path is reused.
        fcntl.flock(lock_fd, fcntl.LOCK_EX | fcntl.LOCK_NB)
        if os.listdir(lock_fd) != ["owner"]:
            return None
        owner_fd = os.open("owner", os.O_RDONLY | os.O_NOFOLLOW | os.O_NONBLOCK, dir_fd=lock_fd)
        with os.fdopen(owner_fd, "rb") as owner:
            original = os.fstat(owner_fd)
            if not stat.S_ISREG(original.st_mode):
                return None
            contents = owner.read(4097)
            fields = [field[4:] for field in contents.split() if field.startswith(b"pid=")]
            if len(contents) > 4096 or len(fields) != 1 or not fields[0].isdigit():
                return None
            pid_text = fields[0].lstrip(b"0")
            if not 1 <= len(pid_text) <= 10:
                return None
            pid = int(pid_text)
            if pid > 2**31 - 1:
                return None
            try:
                os.kill(pid, 0)
            except ProcessLookupError:
                pass
            else:
                return None
            current = os.stat("owner", dir_fd=lock_fd, follow_symlinks=False)
            if (not os.path.samestat(original, current)
                    or original.st_ctime_ns != current.st_ctime_ns
                    or not os.path.samestat(os.fstat(lock_fd), lock.lstat())):
                return None
            os.unlink("owner", dir_fd=lock_fd)
        if not os.path.samestat(os.fstat(lock_fd), lock.lstat()):
            return None
        lock.rmdir()
    except OSError:
        return None
    finally:
        os.close(lock_fd)
    return pid


@contextmanager
def measurement_lock(deadline, recovery_log):
    lock = Path.home() / ".ea-measure.lock"
    owner = lock / "owner"
    locked = False
    acquired_by = min(deadline, time.monotonic() + LOCK_LIMIT)
    wait_error = f"lock wait limit reached for {lock}"
    try:
        while not locked:
            previous_mask = signal.pthread_sigmask(signal.SIG_BLOCK, SIGNALS)
            try:
                lock.mkdir()
                locked = True
            except FileExistsError:
                stale_pid = remove_stale_lock(lock)
                if stale_pid is not None:
                    recovered_at = datetime.now(timezone.utc).isoformat()
                    message = f"{recovered_at} removed stale measurement lock {lock} (pid={stale_pid})"
                    print(message, flush=True)
                    with recovery_log.open("a", encoding="utf-8") as log:
                        print(message, file=log)
                    if time.monotonic() >= acquired_by:
                        raise TimeoutError(wait_error)
                    continue
            finally:
                signal.pthread_sigmask(signal.SIG_SETMASK, previous_mask)
            if not locked:
                WAIT_DIR.mkdir(exist_ok=True)
                WAIT_MARK.write_text(f"session=columnar-p1b pid={os.getpid()}\n")
                print(f"waiting for {lock}", flush=True)
                pause(acquired_by, 60, wait_error)
        WAIT_MARK.unlink(missing_ok=True)
        started = datetime.now(timezone.utc).isoformat()
        owner.write_text(f"session=columnar-p1b start={started} pid={os.getpid()}\n")
        yield
    finally:
        if locked:
            previous_mask = signal.pthread_sigmask(signal.SIG_BLOCK, SIGNALS)
            try:
                owner.unlink(missing_ok=True)
                lock.rmdir()
            finally:
                signal.pthread_sigmask(signal.SIG_SETMASK, previous_mask)
        WAIT_MARK.unlink(missing_ok=True)
        if locked and others_waiting():
            cooldown = min(90, deadline - time.monotonic())
            if cooldown > 0:
                print(f"another session is waiting; yielding the lock for {cooldown:.0f} s", flush=True)
                time.sleep(cooldown)


WAIT_DIR = Path.home() / ".ea-measure.wait"
WAIT_MARK = WAIT_DIR / "columnar-p1b"


def others_waiting():
    """Report whether another session with a live process waits for the lock."""
    if not WAIT_DIR.is_dir():
        return False
    for mark in WAIT_DIR.iterdir():
        if mark.name == "columnar-p1b":
            continue
        text = mark.read_text(errors="replace")
        pid = next((field[4:] for field in text.split() if field.startswith("pid=")), "")
        if pid.isdigit():
            try:
                os.kill(int(pid), 0)
            except ProcessLookupError:
                continue
            except PermissionError:
                pass
            return True
    return False


def wait_for_load(deadline):
    load_deadline = min(deadline, time.monotonic() + LOAD_LIMIT)
    while os.getloadavg()[0] >= 2.5:
        pause(load_deadline, 10, "load did not fall below 2.5 before the deadline")


def uptime(timeout):
    if timeout <= 0:
        return None
    try:
        return subprocess.check_output(["uptime"], timeout=min(timeout, UPTIME_LIMIT),
                                       text=True).strip()
    except (OSError, subprocess.SubprocessError):
        return None


def read_metadata(stem):
    try:
        return json.loads(stem.with_suffix(".json").read_text())
    except (FileNotFoundError, json.JSONDecodeError):
        return {}


def save_metadata(stem, metadata):
    temporary = stem.with_suffix(".json.tmp")
    temporary.write_text(json.dumps(metadata, indent=2) + "\n")
    temporary.replace(stem.with_suffix(".json"))


def complete(stem, metadata, command, checksum):
    return metadata.get("exit") == 0 and same_sample(stem, metadata, command, checksum)


def same_sample(stem, metadata, command, checksum):
    return (metadata.get("command") == command and metadata.get("binary_sha256") == checksum
            and stem.with_suffix(".log").is_file())


def first_sample_ratio(logs, case, variant, first_commands, checksums):
    duration = None
    successes = []
    for version in CASES[case].variants:
        command = first_commands[case, version]
        stem = logs / f"{case}-{version}-1"
        metadata = read_metadata(stem)
        status = metadata.get("exit")
        if status in (0, 124) and Path(command[0]).is_file() and same_sample(
            stem, metadata, command, checksum_for(command[0], checksums)
        ):
            if status == 0:
                successes.append(metadata["seconds"])
            if version == variant:
                duration = metadata["seconds"]
    if duration is not None and successes and min(successes) > 0:
        return duration / min(successes)
    return 0.0


def checksum_for(binary, checksums):
    if binary not in checksums:
        with Path(binary).open("rb") as source:
            checksums[binary] = file_digest(source, "sha256").hexdigest()
    return checksums[binary]


def run_sample(stem, command, checksum, deadline, limit=RUN_LIMIT):
    wait_for_load(deadline)
    before = uptime(deadline - time.monotonic())
    print(stem.name, before, flush=True)
    remaining = deadline - time.monotonic() - UPTIME_LIMIT
    if before is None or remaining <= 0:
        raise TimeoutError("could not record pre-run uptime within the deadline")
    start = time.monotonic()
    status = None
    try:
        with stem.with_suffix(".log").open("w") as output:
            try:
                status = subprocess.run(command, stdout=output, stderr=subprocess.STDOUT,
                                        timeout=min(limit, remaining)).returncode
            except subprocess.TimeoutExpired:
                status = 124
            except OSError as error:
                print(error, file=output)
                status = 126
    except SystemExit as error:
        status = error.code
        raise
    finally:
        seconds = time.monotonic() - start
        after = None
        try:
            after = uptime(deadline - time.monotonic())
        except SystemExit as error:
            status = error.code
            raise
        finally:
            save_metadata(stem, {
                "exit": status,
                "uptime_before": before,
                "uptime_after": after,
                "command": command,
                "binary_sha256": checksum,
                "seconds": seconds,
            })
    return status


def run_all(jobs, logs, first_commands, total_limit=TOTAL_LIMIT):
    started = time.monotonic()
    deadline = started + total_limit
    checksums = {}
    failed = False
    for case, variant, rep, command in jobs:
        if time.monotonic() >= deadline:
            raise TimeoutError(f"{total_limit // 3600}-hour measurement deadline")
        stem = logs / f"{case}-{variant}-{rep}"
        checksum = checksum_for(command[0], checksums)
        if complete(stem, read_metadata(stem), command, checksum):
            print(f"{stem.name}: cached")
            continue
        with measurement_lock(deadline, logs / "lock-recovery.log"):
            if complete(stem, read_metadata(stem), command, checksum):
                continue
            ratio = first_sample_ratio(logs, case, variant, first_commands, checksums) if rep > 1 else 0
            if ratio >= 10:
                reason = f"first process elapsed {ratio:.1f}x the fastest version"
                save_metadata(stem, {"exit": None, "skip": reason, "command": command,
                                     "binary_sha256": checksum})
                print(f"{stem.name}: {reason}", flush=True)
                continue
            status = run_sample(stem, command, checksum, deadline, CASES[case].limit)
        if status != 0:
            failed = True
            print(f"{stem.name}: exit {status}; see {stem.with_suffix('.log')}", flush=True)
    print(f"Elapsed wall time: {time.monotonic() - started:.1f} s.")
    return int(failed)


def interrupted(signum, _frame):
    raise SystemExit(128 + signum)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    default_cases = [name for name, case in CASES.items() if not case.binary_suffix]
    parser.add_argument("--cases", nargs="+", choices=CASES, default=default_cases)
    parser.add_argument("--versions", nargs="+", choices=VARIANTS, default=VARIANTS)
    parser.add_argument("--rounds", type=int, nargs="+", choices=(1, 2, 3), default=(1, 2, 3))
    parser.add_argument("--bin-dir", type=Path, default=ROOT / "bin")
    parser.add_argument("--logs", type=Path, default=ROOT / "runs")
    parser.add_argument("--dry-run", action="store_true")
    parser.add_argument("--total-hours", type=int, default=TOTAL_LIMIT // 3600)
    args = parser.parse_args()

    bin_dir = args.bin_dir.resolve()
    jobs = list(schedule(args.cases, args.versions, args.rounds, bin_dir))
    if args.dry_run:
        for case, variant, rep, command in jobs:
            print(f"{case}-{variant}-{rep}: {shlex.join(command)}")
        estimate = sum(CASES[case].estimate for case, *_ in jobs)
        cap_text = str(RUN_LIMIT)
        total_hours = TOTAL_LIMIT // 3600
        if any(CASES[case].binary_suffix for case in args.cases):
            cap_text = "/".join(str(cap) for cap in sorted({CASES[case].limit for case in args.cases}))
            total_hours = args.total_hours
        print(f"{len(jobs)} processes, roughly {estimate / 60:.1f} min of process time "
              f"(planning estimates, excluding lock/load waits), "
              f"{cap_text}s per process and {total_hours}h overall caps.")
        return 0

    missing = sorted({cmd[0] for *_, cmd in jobs if not os.access(cmd[0], os.X_OK)})
    if missing:
        parser.error("missing executables: " + ", ".join(missing))
    args.logs.mkdir(parents=True, exist_ok=True)
    for signum in SIGNALS:
        signal.signal(signum, interrupted)
    first_commands = {(case, variant): command
                      for case, variant, _, command in schedule(CASES, VARIANTS, (1,), bin_dir)}
    try:
        return run_all(jobs, args.logs, first_commands, args.total_hours * 3600)
    except (OSError, TimeoutError) as error:
        parser.exit(1, f"{error}\n")


if __name__ == "__main__":
    raise SystemExit(main())
