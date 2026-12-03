"""Print Markdown tables from completed measurement and digest logs."""

import argparse
from collections import defaultdict
from decimal import Decimal
import json
from pathlib import Path
import re
from statistics import median

from run import CASES, ROOT, SHAPES, UPDATES, VARIANTS


STAGES = ("build", "norm", "transfer", "query", "closing")
TERMS = (2, 3, 4)
ALL_TERMS = (1, *TERMS)
DIGEST_CONDITIONS = {"default": "既定条件", "shared": "共有列"}
TOTAL = "5 段の和 (ms)"
LIVE = "常駐 (byte/posting)"
CHUNKS = "塊に入った posting (%)"
MAX_LIVE = "最大生存量 (B)"
RESIDENCY = re.compile(r"^\s*([\d,]+) bytes maximum residency\b", re.MULTILINE)
TERM_METRIC = re.compile(r"term ([1-4]) (\w+) (-?\d+)(?: -?\d+)?")
SINGLE_METRIC = re.compile(r"(\w+) (-?\d+)")


def max_residency(log):
    match = RESIDENCY.search(log)
    if match is None:
        raise ValueError("RTS maximum residency missing")
    return int(match[1].replace(",", ""))


def model_sample(log, companies):
    if not re.search(rf"^validated sparse-trade-model N={companies} .* T=4 ", log, re.MULTILINE):
        raise ValueError(f"successful validation of the {companies}-company model missing")
    metrics = {term: {} for term in TERMS}
    for line in log.splitlines():
        match = TERM_METRIC.fullmatch(line)
        if match and int(match[1]) in metrics:
            metrics[int(match[1])][match[2]] = int(match[3])
    sample = {f"{stage} (ms)": median(row[stage] for row in metrics.values()) / 1e6
              for stage in STAGES}
    sample[TOTAL] = median(sum(row[stage] for stage in STAGES) for row in metrics.values()) / 1e6
    sample[LIVE] = median(row["ledger_live_bytes"] / row["postings"] for row in metrics.values())
    sample[MAX_LIVE] = max_residency(log)
    return sample


def digest_sample(log):
    conditions = {key: {} for key in DIGEST_CONDITIONS}
    for line in log.splitlines():
        fields = line.split()
        if not fields or fields[0] != "digest":
            continue
        _, condition, term, postings, norm, grouped_hash, chunk_postings = fields
        metrics = conditions[condition]
        term, postings, chunk_postings = int(term), int(postings), int(chunk_postings)
        if term in metrics or not 0 <= chunk_postings <= postings or postings == 0:
            raise ValueError("invalid digest counts")
        metrics[term] = ((postings, Decimal(norm), grouped_hash), 100 * chunk_postings / postings)
    if any(set(metrics) != set(ALL_TERMS) for metrics in conditions.values()):
        raise ValueError("four per-term digests required for each condition")
    return conditions


def shape_counts(log):
    match = re.search(r"^counts (\d+) (\d+)$", log, re.MULTILINE)
    if match is None:
        raise ValueError("counts missing")
    chunk, total = int(match[1]), int(match[2])
    if not 0 <= chunk <= total or total == 0:
        raise ValueError("invalid shape counts")
    return chunk, total


def adverse_sample(log, case, counts):
    values = {match[1]: int(match[2]) for line in log.splitlines()
              if (match := SINGLE_METRIC.fullmatch(line))}
    sample = {"時間 (ms)": values["elapsed_ns"] / 1e6,
              "区間内割当量 (B)": values["allocated_bytes"],
              "構築による常駐増分 (B)" if case in SHAPES else "操作後の常駐 (B)":
                  values["live_bytes"],
              MAX_LIVE: max_residency(log)}
    if counts:
        sample[LIVE] = values["live_bytes"] / counts[1]
    if case in UPDATES:
        sample["操作前の常駐 (B)"] = values["before_live_bytes"]
        sample[LIVE] = values["live_bytes"] / values["postings"]
    if case == "fork":
        sample["分岐後の常駐 (親を保持, B)"] = values["with_parent_live_bytes"]
    return sample


def read_runs(directory):
    samples = defaultdict(list)
    outcomes = defaultdict(list)
    counts = {}
    digests = defaultdict(dict)
    errors = []
    records = []
    for path in sorted(directory.glob("*.json")):
        case, _, tail = path.stem.rpartition("-")
        case, _, variant = case.rpartition("-")
        if case not in CASES or variant not in VARIANTS or not tail.isdigit():
            continue
        try:
            metadata = json.loads(path.read_text())
            if metadata.get("skip"):
                outcomes[case, variant].append(f"第 {tail} 回を省略 ({metadata['skip']})")
            elif metadata["exit"] != 0:
                outcomes[case, variant].append(f"第 {tail} 回 exit={metadata['exit']}")
            else:
                records.append((case, variant, path))
        except (ValueError, KeyError, OSError) as error:
            errors.append(f"{path.name} — {error}")

    # Counts come from separate processes and must be parsed before the timing logs.
    for case, variant, path in sorted(records, key=lambda rec: not rec[0].endswith("-counts")):
        try:
            log = path.with_suffix(".log").read_text()
            if case == "digest":
                for condition, metrics in digest_sample(log).items():
                    digests[condition][variant] = metrics
            elif case.startswith("model"):
                samples[case, variant].append(model_sample(log, CASES[case].arguments[0]))
            elif case.endswith("-counts"):
                counts[case.removesuffix("-counts"), variant] = shape_counts(log)
            else:
                sample = adverse_sample(log, case, counts.get((case, variant)))
                samples[case, variant].append(sample)
        except (ValueError, KeyError, ArithmeticError, OSError) as error:
            errors.append(f"{path.name} — {error}")
    return samples, outcomes, counts, digests, errors


def fmt(value):
    if abs(value) >= 1e4:
        return f"{value:,.0f}"
    return f"{value:.3f}"


def markdown_table(title, rows):
    return "\n".join([f"### {title}", "", "| 指標 | dev | boxed | unboxed |",
                      "|---|---:|---:|---:|",
                      *("| " + " | ".join(row) + " |" for row in rows)])


def sample_table(case, samples, outcomes, counts):
    keys = dict.fromkeys(key for variant in VARIANTS
                         for sample in samples[case, variant] for key in sample)
    rows = []
    for key in keys:
        base = [sample[key] for sample in samples[case, "dev"] if key in sample]
        baseline = median(base) if base else None
        cells = []
        for variant in VARIANTS:
            values = [sample[key] for sample in samples[case, variant] if key in sample]
            if not values:
                cells.append("未測定" if variant in CASES[case].variants else "対象外")
                continue
            value = median(values)
            ratio = f", {value / baseline:.3f}×" if variant != "dev" and baseline else ""
            cells.append(f"{fmt(value)} (n={len(values)}{ratio})")
        rows.append([key, *cells])
    if case in SHAPES:
        cells = []
        for variant in VARIANTS:
            pair = counts.get((case, variant))
            cells.append(f"{100 * pair[0] / pair[1]:.3f} ({pair[0]:,}/{pair[1]:,})"
                         if pair else "未測定")
        rows.append([CHUNKS, *cells])
    if any(outcomes[case, variant] for variant in VARIANTS):
        rows.append(["省略・異常終了", *("、".join(outcomes[case, variant]) or "—"
                                     for variant in VARIANTS)])
    if case in SHAPES and any(outcomes[f"{case}-counts", variant] for variant in VARIANTS):
        rows.append(["塊の件数を調べる実行", *("、".join(outcomes[f"{case}-counts", variant]) or "—"
                                              for variant in VARIANTS)])
    if rows:
        return markdown_table(case, rows)
    return ""


def digest_table(title, digests, outcomes):
    reference = digests.get("dev")
    rows = []
    for term in ALL_TERMS:
        comparisons, fractions = [], []
        for variant in VARIANTS:
            digest = digests.get(variant)
            if digest is None:
                comparisons.append("未測定")
                fractions.append("未測定")
            else:
                comparison = "dev 未測定"
                observed, fraction = digest[term]
                if reference is not None:
                    comparison = "一致" if observed == reference[term][0] else "不一致"
                comparisons.append(comparison)
                fractions.append(fmt(fraction))
        rows.extend([[f"第 {term} 期 digest", *comparisons],
                     [f"第 {term} 期の{CHUNKS}", *fractions]])
    rows.append([f"第 2–4 期の{CHUNKS}の中央値",
                 *(fmt(median(digests[v][t][1] for t in TERMS)) if v in digests else "未測定"
                   for v in VARIANTS)])
    if any(outcomes["digest", variant] for variant in VARIANTS):
        rows.append(["異常終了", *("、".join(outcomes["digest", variant]) or "—"
                                  for variant in VARIANTS)])
    return markdown_table(title, rows)


def default_baseline_table(samples):
    cases = (case for case in CASES if case.startswith("model")
             and CASES[case].arguments[0] == CASES["model"].arguments[0])
    baselines = samples["model", "dev"]
    if not baselines:
        return ""
    rows = []
    for case in cases:
        for variant in VARIANTS:
            if not (variant_samples := samples[case, variant]):
                continue
            cells = []
            for key in ("build (ms)", TOTAL, LIVE, MAX_LIVE):
                baseline = median(sample[key] for sample in baselines)
                value = median(sample[key] for sample in variant_samples)
                cells.append(f"{value / baseline:.3f}×" if baseline else "—")
            rows.append("| " + " | ".join([case, variant, *cells]) + " |")
    return "\n".join(["### 既定条件の dev に対する比", "",
                      "| 条件 | 版 | 構築 | 5 段の和 | byte/posting | 最大生存量 |",
                      "|---|---|---:|---:|---:|---:|", *rows])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--logs", type=Path, default=ROOT / "runs")
    args = parser.parse_args()
    samples, outcomes, counts, digests, errors = read_runs(args.logs)
    if not (samples or outcomes or counts or digests or errors):
        print(f"計測結果がありません ({args.logs})")
        return 0
    print("各プロセスで第 2–4 期の中央値を求め、プロセス間の中央値を表示します。"
          "5 段の和は期ごとに計算します。表中の倍率は同じ条件の dev に対する比です。\n")
    sections = [sample_table(case, samples, outcomes, counts) for case in CASES
                if case != "digest" and not case.endswith("-counts")]
    sections.append(default_baseline_table(samples))
    sections.extend(digest_table(f"参照 model の別実行 ({label})", digests[condition], outcomes)
                    for condition, label in DIGEST_CONDITIONS.items())
    if errors:
        sections.append("### 読み取れなかった結果\n\n" + "\n".join(f"- {e}" for e in errors))
    print("\n\n".join(filter(None, sections)))
    mismatched = any(
        variant[t][0] != condition["dev"][t][0]
        for condition in digests.values() if "dev" in condition
        for variant in condition.values() for t in ALL_TERMS
    )
    return int(bool(errors or mismatched))


if __name__ == "__main__":
    raise SystemExit(main())
