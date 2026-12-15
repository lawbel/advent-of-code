"""Day 1: Dusty Shed"""

import collections
import pathlib


def main() -> None:
    inputs = pathlib.Path("inputs/day_01.txt")
    text = inputs.read_text()
    print(part_1(text))
    print(part_2(text))


def part_1(text: str) -> int:
    values = parse(text)
    counts = collections.Counter(values)

    result = 1
    for value, _count in counts.most_common(3):
        result *= value

    return result


def part_2(text: str) -> int:
    values = parse(text)

    negative_counts = collections.Counter()
    negative_counts.subtract(values)
    least_common = negative_counts.most_common

    result = 1
    for value, _count in least_common(3):
        result *= value

    return result


def parse(text: str) -> list[int]:
    return [int(n) for n in text.split()]
