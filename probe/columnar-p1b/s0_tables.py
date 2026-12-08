"""Validate and print the S0 tables for four fresh run.py owner logs."""

import argparse
from collections.abc import Iterable, Sequence
from pathlib import Path

STAGES = (
    "opening",
    "built",
    "transfer",
    "inventory",
    "profit",
    "first",
    "all",
    "closing_input",
    "entries",
    "joined",
    "bar",
    "carry",
)
STRUCTURES = (
    "amount",
    "codes",
    "order",
    "dictionary",
    "direct",
    "opening_map",
    "reverse_rows",
    "reverse_map",
    "bar_map",
    "note",
)


def require(condition: bool, message: object) -> None:
    if not condition:
        raise ValueError(message)


def read_sample(
    path: Path, count: int, options: str, prototype: bool = True
) -> list[dict[str, int]]:
    """Read one validated process and reconcile both heap partitions at every checkpoint."""
    rows = [{} for _ in range(5)]
    expected = f"validated sparse-trade-model N={count} E={count * 10} T=4 options={options}"
    lines = path.read_text().splitlines()
    require(lines.count(expected) == 1, f"{path}: incomplete run or wrong condition")
    for line in lines:
        if not line.startswith("term "):
            continue
        _, term, name, value = line.split()
        data = rows[int(term)]
        require(name not in data, f"{path}: duplicate {term} {name}")
        data[name] = int(value)
    for term, data in enumerate(rows):
        previous = rows[0]
        before = "baseline"
        for stage in STAGES if term else ("baseline",):
            a = data[f"a_{stage}"]
            if term:
                require(
                    a - previous[f"a_{before}"] == data[f"delta_{stage}"],
                    (path, term, stage),
                )
            if prototype:
                prefix = f"b_{stage}_"
                b = data[prefix + "sum"]
                for part in ("struct_", "owners_"):
                    subtotal = sum(v for k, v in data.items() if k.startswith(prefix + part))
                    require(subtotal == b, (path, term, stage, part))
                for part in STRUCTURES:
                    require(prefix + "struct_" + part in data, (path, term, stage, part))
                if term:
                    explained = b - previous[f"b_{before}_sum"]
                    require(
                        explained == data[f"explained_{stage}"],
                        (path, term, stage, "B"),
                    )
                    require(
                        data[f"delta_{stage}"] - explained == data[f"gap_{stage}"],
                        (path, term, stage, "gap"),
                    )
            before, previous = stage, data
        if term and prototype:
            for part in ("hash", "keys", "amounts"):
                require(data[f"capacity_{part}"] > 0, (path, term, part))
    return rows


def table(headers: Sequence[str], records: Iterable[Sequence[int | str]]) -> None:
    print("| " + " | ".join(headers) + " |")
    print("|" + "---|" * len(headers))
    for record in records:
        print("| " + " | ".join(f"{v:,}" if isinstance(v, int) else v for v in record) + " |")
    print()


def report(rows: list[dict[str, int]]) -> None:
    """Print term-level byte counts, including exclusive and shared reachability."""
    base = rows[0]
    print(
        f"入力準備後の A は {base['a_baseline']:,} B, "
        f"B の和は {base['b_baseline_sum']:,} B. 各期の opening の差はこの値を起点とする.\n"
    )
    intervals = []
    for term, values in enumerate(rows[1:], 1):
        for stage in STAGES:
            delta = values[f"delta_{stage}"]
            gap = values[f"gap_{stage}"]
            flag = "*" if 100 * abs(gap) > 15 * abs(delta) else ""
            intervals.append(
                (
                    term,
                    stage,
                    values[f"a_{stage}"],
                    delta,
                    values[f"b_{stage}_sum"],
                    values[f"explained_{stage}"],
                    gap,
                    flag,
                )
            )
    table(("期", "時点", "A (B)", "ΔA", "ΣB", "ΔΣB", "差", ">15%"), intervals)

    print("構築直後の構造別生存量 (B).\n")
    fields = ("codes", "amount", "order", "dictionary", "direct", "opening_map", "note")
    table(
        (
            "期",
            "項数",
            "番号列",
            "金額列",
            "行順序",
            "順引き辞書",
            "直接格納列",
            "繰越写像",
            "note 層",
        ),
        [
            (i, v["postings"], *(v["b_built_struct_" + key] for key in fields))
            for i, v in enumerate(rows[1:], 1)
        ],
    )

    print(
        "照会で生きる逆引きと配列共有 (B). 配列の 2 列は台帳の各位置の金額と成分からたどった内訳.\n"
    )
    table(
        (
            "期",
            "時点",
            "逆引きの写像等",
            "逆引きの行番号配列",
            "1 フィールドの配列",
            "複数フィールド共有の配列",
        ),
        [
            (
                i,
                stage,
                *(
                    v[f"b_{stage}_" + key]
                    for key in (
                        "struct_reverse_map",
                        "struct_reverse_rows",
                        "field_arrays_single",
                        "field_arrays_shared",
                    )
                ),
            )
            for i, v in enumerate(rows[1:], 1)
            for stage in ("built", "profit", "first", "all")
        ],
    )

    print("各結果を加えた時の到達量 (B). 共有はその時点の他の root のいずれかとも共有する byte.\n")
    table(
        ("期", "結果", "専有", "共有", "台帳と共有しない分"),
        [
            (
                i,
                stage,
                v[f"b_{stage}_only_{stage}"],
                v[f"b_{stage}_shared_{stage}"],
                v.get(f"b_{stage}_outside_ledger_{stage}", ""),
            )
            for i, v in enumerate(rows[1:], 1)
            for stage in ("transfer", "inventory", "profit", "entries", "bar")
        ],
    )

    print("決算の残差表の最大容量と, 決算後に残った写像 (B). 容量の 3 列は ΔΣB に足さない.\n")
    table(
        (
            "期",
            "hash slot",
            "key ページ",
            "金額 slot",
            "次期繰越写像",
            "次期繰越専有",
            "入力との共有",
        ),
        [
            (
                i,
                *(v["capacity_" + key] for key in ("hash", "keys", "amounts")),
                v["b_carry_struct_bar_map"],
                v["b_carry_only_bar"],
                v["b_carry_shared_bar"],
            )
            for i, v in enumerate(rows[1:], 1)
        ],
    )

    print("<details><summary>全期・全時点の構造別内訳 (B)</summary>\n")
    detail = []
    for i, v in enumerate(rows[1:], 1):
        for stage in STAGES:
            prefix = f"b_{stage}_struct_"
            other = sum(
                value for k, value in v.items() if k.startswith(prefix) and k.endswith("_other")
            )
            detail.append(
                (
                    i,
                    stage,
                    v[prefix + "input"],
                    *(v[prefix + k] for k in STRUCTURES),
                    other,
                )
            )
    table(
        (
            "期",
            "時点",
            "入力",
            "金額",
            "番号",
            "行順",
            "辞書",
            "直接",
            "期首写像",
            "逆引き配列",
            "逆引き写像",
            "決算後写像",
            "note",
            "残り",
        ),
        detail,
    )
    print("</details>\n")


def summarize(samples: list[tuple[str, str, list[dict[str, int]]]]) -> None:
    """Report ledger bytes per posting and group large reconciliation gaps by stage."""
    print("## 第 2 期の台帳の到達量\n")
    print(
        "固定入力からも届く object を除き, 各集合から届く byte の和をその期の項数で割った. "
        "単位は byte/posting. 照会後は最初の会社の残高を強制した時点を指す.\n"
    )
    records = []
    for variant, options, rows in samples:
        values = rows[2]

        def rate(stage: str, selected: set[str]) -> str:
            prefix = f"b_{stage}_owners_"
            total = 0
            for key, value in values.items():
                if key.startswith(prefix):
                    owners = set(key[len(prefix) :].split("+"))
                    if owners & selected and "input" not in owners:
                        total += value
            return f"{total / values['postings']:.2f}"

        records.append(
            (
                variant,
                options,
                values["postings"],
                rate("built", {"ledger"}),
                rate("first", {"ledger"}),
                rate("first", {"ledger", "transfer", "inventory", "profit"}),
                rate("carry", {"bar"}),
            )
        )
    table(
        (
            "版",
            "option",
            "項数",
            "構築後の台帳",
            "照会後の台帳",
            "照会後の台帳・振替・照会用 2 値の和集合",
            "次期繰越",
        ),
        records,
    )

    print("## 増分の差が 15% を超えた時点\n")
    flags = {}
    for _, _, rows in samples:
        for values in rows[1:]:
            for stage in STAGES:
                delta = values[f"delta_{stage}"]
                gap = values[f"gap_{stage}"]
                if 100 * abs(gap) > 15 * abs(delta):
                    flags.setdefault(stage, []).append((delta, gap))
    print("下表は 4 条件・全 4 期の該当区間をまとめたもの. 個別の値は後続の表に星印で示す.\n")
    table(
        ("時点", "該当区間数", "ΔA 最小", "ΔA 最大", "差の最小", "差の最大"),
        [
            (
                stage,
                len(items),
                min(d for d, _ in items),
                max(d for d, _ in items),
                min(g for _, g in items),
                max(g for _, g in items),
            )
            for stage, items in flags.items()
        ],
    )


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("logs", type=Path)
    parser.add_argument("count", type=int, choices=(10_000, 100_000))
    args = parser.parse_args()
    samples = []
    for variant in ("unboxed", "boxed"):
        for suffix, options in (
            ("", "none"),
            ("-bulk-shared", "bulk-query,shared-columns"),
        ):
            path = args.logs / f"owners-{args.count}{suffix}-{variant}-1.log"
            rows = read_sample(path, args.count, options)
            samples.append((variant, options, rows))
    summarize(samples)
    for variant, options, rows in samples:
        print(f"## {variant}, {options}\n")
        report(rows)


if __name__ == "__main__":
    main()
