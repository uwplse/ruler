"""Check the exact test-point prefixes embedded in src/bv.rs using rational arithmetic."""
from fractions import Fraction
from itertools import product
from pathlib import Path
import re


def inverse(matrix):
    n = len(matrix)
    rows = [[Fraction(v) for v in row] + [Fraction(i == j) for j in range(n)]
            for i, row in enumerate(matrix)]
    for j in range(n):
        i = next(i for i in range(j, n) if rows[i][j])
        rows[i], rows[j] = rows[j], rows[i]
        pivot = rows[j][j]
        rows[j] = [v / pivot for v in rows[j]]
        for i, row in enumerate(rows):
            if i != j and row[j]:
                rows[i] = [a - row[j] * b for a, b in zip(row, rows[j])]
    return [row[n:] for row in rows]


def verify(points, degree):
    powers = [alpha for alpha in product(range(degree + 1), repeat=3) if sum(alpha) <= degree]

    def evaluate(x, y):
        a, b, c = x & ~y, y & ~x, x & y
        return [a**i * b**j * c**k for i, j, k in powers]

    nodes = points[:len(powers)]
    assert (0, 0) in nodes
    coefficients = list(zip(*inverse([evaluate(x, y) for x, y in nodes])))
    for x, y in nodes:
        for i, j in product(range(2), repeat=2):
            row = evaluate(2*x+i, 2*y+j)
            for col in coefficients:
                weight = sum(a*b for a, b in zip(row, col))
                assert weight.denominator % 2 == 1, (degree, x, y, i, j, weight)
    print(f"degree {degree}: {len(nodes)} points, all four digit extensions certified")


if __name__ == "__main__":
    source = (Path(__file__).resolve().parents[1] / "src/bv.rs").read_text()
    table = source.split("const MBA_POINTS:", 1)[1].split("= [", 1)[1].split("];", 1)[0]
    points = [(int(x), int(y)) for x, y in re.findall(r"\((\d+),\s*(\d+)\)", table)]
    assert len(points) == 35
    for degree in range(5):
        verify(points, degree)
