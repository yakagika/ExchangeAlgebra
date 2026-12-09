"""Calculate dense global index bytes and comparisons for the HashLookup sweeps."""

from statistics import mean, median

MODULUS = 1 << 64
FIBONACCI = 0x9E3779B97F4A7C15
QUERIES = 4096
OFFSET_BYTES = 4


def floor_sum(n, m, a, b):
    """Sum floor((a*i + b)/m) over 0 <= i < n by Euclidean reduction."""
    total = 0
    while True:
        q, a = divmod(a, m)
        total += q * n * (n - 1) // 2
        q, b = divmod(b, m)
        total += q * n
        n, b = divmod(a * n + b, m)
        if n == 0:
            return total
        m, a = a, m


def candidate_count(n, multiplier, span, row):
    """Count rows whose mixed hash falls in the queried row's bucket."""
    start = ((row * multiplier % MODULUS) // span) * span
    end = start + span
    # The difference of the two floors for a row is one exactly when its
    # modular hash is in [start, end). This avoids a per-bucket histogram.
    return (floor_sum(n, MODULUS, multiplier, MODULUS - start)
            - floor_sum(n, MODULUS, multiplier, MODULUS - end))


def main():
    print("rows\tkeys\tdivisor\tbuckets\tpayload_bytes\tmean\tmedian\tmax")
    for n in (100_000, 1_000_000, 10_000_000):
        queried = [(j * 65_537 + 1) % n for j in range(QUERIES)]
        for keys, step in (("uniform", 1), ("stride", 8192)):
            multiplier = (step * FIBONACCI) % MODULUS
            for divisor in (1, 2, 4):
                width = 1 << ((n // divisor).bit_length() - 1)
                span = MODULUS // width
                counts = [candidate_count(n, multiplier, span, row) for row in queried]
                # A terminator follows the bucket offsets.
                payload_bytes = OFFSET_BYTES * (n + width + 1)
                print(f"{n}\t{keys}\t{divisor}\t{width}\t{payload_bytes}\t"
                      f"{mean(counts):.3f}\t{median(counts):.0f}\t{max(counts)}")


if __name__ == "__main__":
    main()
