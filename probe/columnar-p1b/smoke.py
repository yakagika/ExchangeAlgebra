from pathlib import Path
import subprocess
import sys

probe = Path(__file__).resolve().parent
out = probe / "build" / "smoke-100"
out.mkdir(parents=True, exist_ok=True)
conditions = [("plain", []), ("shared", ["--shared-columns"]),
              ("bulk-shared", ["--bulk-query", "--shared-columns"])]
reference = {}
variants = ["dev", "boxed", "unboxed"]
for variant in variants:
    def run(name, args):
        cmd = [str(probe / "bin" / f"{variant}-{name}"), *args, "+RTS", "-N1", "-T"]
        return subprocess.run(cmd, check=True, capture_output=True, timeout=295).stdout

    def verify(key, data):
        if variant == "dev":
            reference[key] = data
        elif reference[key] != data:
            raise ValueError(f"{variant} {key} differs from dev")

    with (out / f"{variant}.tsv").open("wb") as combined:
        for key, flags in conditions:
            data = run("Model", ["100", "--digest", *flags])
            (out / f"{variant}-{key}.digest").write_bytes(data)
            rows = [row.split() for row in data.splitlines()]
            if len(rows) != 4 or any(len(row) != 6 or row[0] != b"digest" for row in rows):
                raise ValueError(f"unexpected digest in {variant}/{key}")
            verify(key, [row[:-1] for row in rows])
            combined.write(run("Model", ["100", "--observe", *flags]))
        data = run("FixedPriceIO", ["--digest"])
        (out / f"{variant}-fixed.digest").write_bytes(data)
        if len(data.splitlines()) != 8:
            raise ValueError("missing fixed-price terms")
        verify("fixed", data)
        combined.write(run("FixedPriceIO", ["--observe"]))
    print(f"PASS {variant}: 3 sparse scenarios x 4 terms, 2 fixed-price scenarios x 4 terms", flush=True)
subprocess.run([sys.executable, "-B", str(probe / "compare_observations.py"), str(out)], check=True)
