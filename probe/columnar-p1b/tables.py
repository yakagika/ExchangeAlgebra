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
PEAK_STAGES = ("before", *STAGES, "validation")
CLOSING_INTERVALS = ("closing_to_alg", "closing_entries", "closing_plus",
                     "closing_bar", "closing_force")
DIGEST_CONDITIONS = {"default": "既定条件", "shared": "共有列"}
FIXED_SCENARIOS = ("default-prod", "plus-prod")
FIXED_STAGES = ("build", "read")
TOTAL = "5 段の和 (ms)"
LIVE = "常駐 (byte/posting)"
CHUNKS = "塊に入った posting (%)"
MAX_LIVE = "最大生存量 (B)"
RESIDENCY = re.compile(r"^\s*([\d,]+) bytes maximum residency\b", re.MULTILINE)
TERM_METRIC = re.compile(r"term ([1-4]) (\w+) (-?\d+)(?: (-?\d+))?")
TERM_GC = re.compile(r"term ([1-4]) gc_(\w+) (\d+) (\d+) (\d+)")
SINGLE_METRIC = re.compile(r"(\w+) (-?\d+)")


def max_residency(log):
    match = RESIDENCY.search(log)
    if match is None:
        raise ValueError("RTS maximum residency missing")
    return int(match[1].replace(",", ""))


def model_metrics(log, companies, terms):
    if not re.search(rf"^validated sparse-trade-model N={companies} .* T=4 ", log, re.MULTILINE):
        raise ValueError(f"successful validation of the {companies}-company model missing")
    metrics = {term: {} for term in terms}
    for line in log.splitlines():
        match = TERM_METRIC.fullmatch(line)
        if match and int(match[1]) in metrics:
            row = metrics[int(match[1])]
            if match[2] in row:
                raise ValueError(f"duplicate metric {match[2]} in term {match[1]}")
            row[match[2]] = int(match[3])
            if match[4] is not None:
                row[f"{match[2]}_alloc"] = int(match[4])
    return metrics


def model_sample(log, companies):
    metrics = model_metrics(log, companies, TERMS)
    sample = {f"{stage} (ms)": median(row[stage] for row in metrics.values()) / 1e6
              for stage in STAGES}
    sample[TOTAL] = median(sum(row[stage] for stage in STAGES) for row in metrics.values()) / 1e6
    sample[LIVE] = median(row["ledger_live_bytes"] / row["postings"] for row in metrics.values())
    sample[MAX_LIVE] = max_residency(log)
    for stage in STAGES:
        sample[f"{stage} の確保量 (B)"] = median(
            row[f"{stage}_alloc"] for row in metrics.values()
        )
    sample["5 段の確保量 (B)"] = median(
        sum(row[f"{stage}_alloc"] for stage in STAGES) for row in metrics.values()
    )
    return sample


def model_residency(log, companies):
    baseline = re.search(r"^residency_baseline (\d+)$", log, re.MULTILINE)
    if baseline is None:
        raise ValueError("missing residency baseline")
    base = int(baseline[1])
    sample = {"入力と振替表の baseline (B)": base}
    for term, row in model_metrics(log, companies, ALL_TERMS).items():
        carried = row["residency_carried"]
        prequery = row["residency_prequery"]
        query = row["residency_query"]
        compatibility = row["residency_compat"]
        postings = row["postings"]
        sample.update({
            f"第 {term} 期 (2) 繰越込み (B)": carried,
            f"第 {term} 期 (2) 入力との差 (byte/posting)": (carried - base) / postings,
            f"第 {term} 期 照会直前 (B)": prequery,
            f"第 {term} 期 (3) 最初の照会後 (B)": query,
            f"第 {term} 期 (3) 入力との差 (byte/posting)": (query - base) / postings,
            f"第 {term} 期 照会直前との差 (byte/posting)": (query - prequery) / postings,
            f"第 {term} 期 (4) toList 後 (B)": compatibility,
            f"第 {term} 期 照会後からの差 (B)": compatibility - query,
        })
    return sample


def model_peak(log, companies):
    sample = {}
    for term, row in model_metrics(log, companies, ALL_TERMS).items():
        before = row["peak_before"]
        previous = before
        sample[f"第 {term} 期 開始前 (B)"] = before
        for stage in PEAK_STAGES[1:]:
            peak = row[f"peak_{stage}"]
            if peak < previous:
                raise ValueError("process peak decreased")
            sample[f"第 {term} 期 {stage} 後 (B)"] = peak
            sample[f"第 {term} 期 {stage} で更新 (B)"] = peak - previous
            previous = peak
    sample[MAX_LIVE] = max_residency(log)
    return sample


def model_closing_split(log, companies):
    collections = {}
    for line in log.splitlines():
        if match := TERM_GC.fullmatch(line):
            key = int(match[1]), match[2]
            if key in collections:
                raise ValueError(f"duplicate GC measurement for term {key[0]} {key[1]}")
            counts = tuple(map(int, match.groups()[2:]))
            if counts[1] > counts[0]:
                raise ValueError(f"major GC count exceeds total for term {key[0]} {key[1]}")
            collections[key] = counts
    sample = {}
    for term, row in model_metrics(log, companies, ALL_TERMS).items():
        for interval in CLOSING_INTERVALS:
            sample[f"第 {term} 期 {interval} (ns)"] = row[interval]
            sample[f"第 {term} 期 {interval} の確保量 (B)"] = row[f"{interval}_alloc"]
        for stage in STAGES:
            counts = collections[term, stage]
            for metric, value in zip(("gcs", "major_gcs", "gc_elapsed_ns"), counts):
                sample[f"第 {term} 期 {stage} {metric}"] = value
    return sample


def exact_sample(log, updates, prepared=False):
    values = {match[1]: int(match[2]) for line in log.splitlines()
              if (match := SINGLE_METRIC.fullmatch(line))}
    warm = values["warm_operations"]
    if warm != int(updates) - 1:
        raise ValueError("unexpected number of warm queries")
    sample = {}
    if prepared:
        sample["追加前の照会 (µs)"] = values["prepare_ns"] / 1e3
        sample["追加前の照会 (B)"] = values["prepare_query_bytes"]
    sample["初回 (µs)"] = values["first_ns"] / 1e3
    sample["2 回目以降 (µs/回)"] = values["warm_ns"] / 1e3 / warm
    # Historical cold logs recorded the combined time only.
    if prepared or "first_add_bytes" in values:
        sample["初回の追加 (B)"] = values["first_add_bytes"]
        sample["初回の照会 (B)"] = values["first_query_bytes"]
        sample["2 回目以降の追加 (B/回)"] = values["warm_add_bytes"] / warm
        sample["2 回目以降の照会 (B/回)"] = values["warm_query_bytes"] / warm
    return sample


def fixed_time_sample(log):
    metrics = {}
    for line in log.splitlines():
        if line.startswith("fixed_time "):
            _, scenario, term, stage, ns, allocated = line.split()
            key = scenario, int(term), stage
            if key in metrics:
                raise ValueError(f"duplicate FixedPriceIO timing {key}")
            metrics[key] = int(ns), int(allocated)
    required = {(scenario, term, stage)
                for scenario in FIXED_SCENARIOS
                for term in ALL_TERMS
                for stage in FIXED_STAGES}
    if set(metrics) != required:
        raise ValueError("missing or unexpected FixedPriceIO timing")
    sample = {}
    for scenario in FIXED_SCENARIOS:
        for stage in FIXED_STAGES:
            values = [metrics[scenario, term, stage] for term in TERMS]
            sample[f"{scenario} {stage} (ms)"] = median(ns for ns, _ in values) / 1e6
            sample[f"{scenario} {stage} の確保量 (B)"] = median(
                allocated for _, allocated in values
            )
        sample[f"{scenario} 2 段の和 (ms)"] = median(
            sum(metrics[scenario, term, stage][0] for stage in FIXED_STAGES)
            for term in TERMS
        ) / 1e6
    return sample


def fixed_digest_sample(log):
    metrics = {}
    for line in log.splitlines():
        if line.startswith("fixed_digest "):
            _, scenario, term, postings, norm, grouped_hash = line.split()
            key = scenario, int(term)
            if key in metrics or int(postings) <= 0:
                raise ValueError(f"invalid FixedPriceIO digest {key}")
            metrics[key] = int(postings), Decimal(norm), grouped_hash
    if set(metrics) != {(scenario, term) for scenario in FIXED_SCENARIOS for term in ALL_TERMS}:
        raise ValueError("four FixedPriceIO digests required for each scenario")
    return metrics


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
    fixed_digests = {}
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
            elif case.endswith("-residency"):
                samples[case, variant].append(model_residency(log, CASES[case].arguments[0]))
            elif case.startswith("model") and case.endswith("-peak"):
                samples[case, variant].append(model_peak(log, CASES[case].arguments[0]))
            elif "--closing-split" in CASES[case].arguments:
                samples[case, variant].append(model_closing_split(log, CASES[case].arguments[0]))
            elif case.startswith("model"):
                samples[case, variant].append(model_sample(log, CASES[case].arguments[0]))
            elif case.startswith("exact-"):
                samples[case, variant].append(
                    exact_sample(log, CASES[case].arguments[2], case.endswith("-prepared"))
                )
            elif case == "fixed-price":
                samples[case, variant].append(fixed_time_sample(log))
            elif case == "fixed-price-digest":
                fixed_digests[variant] = fixed_digest_sample(log)
            elif case.endswith("-counts"):
                counts[case.removesuffix("-counts"), variant] = shape_counts(log)
            else:
                sample = adverse_sample(log, CASES[case].arguments[0], counts.get((case, variant)))
                samples[case, variant].append(sample)
        except (ValueError, KeyError, ArithmeticError, OSError) as error:
            errors.append(f"{path.name} — {error}")
    return samples, outcomes, counts, digests, fixed_digests, errors


def fmt(value):
    if abs(value) >= 1e4:
        return f"{value:,.0f}"
    return f"{value:.3f}"


def markdown_table(title, rows):
    return "\n".join([f"### {title}", "", "| 指標 | dev | boxed | unboxed |",
                      "|---|---:|---:|---:|",
                      *("| " + " | ".join(row) + " |" for row in rows)])


def sample_rows(case, samples):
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
    return rows


def sample_table(case, samples, outcomes, counts):
    rows = sample_rows(case, samples)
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
             and not case.endswith(("-residency", "-peak"))
             and "--closing-split" not in CASES[case].arguments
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


def exact_table(samples, outcomes):
    rows = []
    for case, config in CASES.items():
        if config.program != "ExactUpdate":
            continue
        size, chunks, _, direction, key, *preparation = config.arguments
        condition = [f"{int(size):,}", chunks, direction, key, "あり" if preparation else "なし"]
        rows.extend([*condition, *row] for row in sample_rows(case, samples))
        if any(outcomes[case, variant] for variant in VARIANTS):
            rows.append([*condition, "省略・異常終了",
                         *("、".join(outcomes[case, variant]) or "—" for variant in VARIANTS)])
    if not rows:
        return ""
    return "\n".join([
        "### 1 件追加後の完全一致照会",
        "",
        "| 初期 posting 数 | 塊 | 追加方向 | 基底 | 追加前照会 | 指標 | dev | boxed | unboxed |",
        "|---:|---:|---|---|---|---|---:|---:|---:|",
        *("| " + " | ".join(row) + " |" for row in rows),
    ])


def fixed_digest_table(digests, outcomes):
    reference = digests.get("dev")
    rows = []
    if digests:
        for scenario in FIXED_SCENARIOS:
            for term in ALL_TERMS:
                key = scenario, term
                cells = []
                for variant in VARIANTS:
                    digest = digests.get(variant)
                    if digest is None:
                        cells.append("未測定")
                    elif reference is None:
                        cells.append("dev 未測定")
                    else:
                        cells.append("一致" if digest[key] == reference[key] else "不一致")
                rows.append([f"{scenario} 第 {term} 期", *cells])
    if any(outcomes["fixed-price-digest", variant] for variant in VARIANTS):
        rows.append(["異常終了", *("、".join(outcomes["fixed-price-digest", variant]) or "—"
                                  for variant in VARIANTS)])
    return markdown_table("第 2 の model の digest (別実行)", rows) if rows else ""


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--logs", type=Path, default=ROOT / "runs")
    args = parser.parse_args()
    samples, outcomes, counts, digests, fixed_digests, errors = read_runs(args.logs)
    if not (samples or outcomes or counts or digests or fixed_digests or errors):
        print(f"計測結果がありません ({args.logs})")
        return 0
    print("各プロセスで第 2–4 期の中央値を求め、プロセス間の中央値を表示します。"
          "5 段の和は期ごとに計算します。表中の倍率は同じ条件の dev に対する比です。"
          "決算の内訳と GC の差分は各期を表示します。\n")
    sections = [sample_table(case, samples, outcomes, counts) for case in CASES
                if case != "digest"
                and not case.startswith("exact-")
                and not case.endswith(("-counts", "-digest"))]
    sections.append(exact_table(samples, outcomes))
    sections.append(default_baseline_table(samples))
    sections.extend(digest_table(f"参照 model の別実行 ({label})", digests[condition], outcomes)
                    for condition, label in DIGEST_CONDITIONS.items())
    sections.append(fixed_digest_table(fixed_digests, outcomes))
    if errors:
        sections.append("### 読み取れなかった結果\n\n" + "\n".join(f"- {e}" for e in errors))
    print("\n\n".join(filter(None, sections)))
    mismatched = any(
        variant[t][0] != condition["dev"][t][0]
        for condition in digests.values() if "dev" in condition
        for variant in condition.values() for t in ALL_TERMS
    )
    if "dev" in fixed_digests:
        mismatched |= any(digest != fixed_digests["dev"] for digest in fixed_digests.values())
    return int(bool(errors or mismatched))


if __name__ == "__main__":
    raise SystemExit(main())
