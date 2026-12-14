import collections
import pathlib

inputs = pathlib.Path("inputs/day_01.txt")


def main() -> None:
    text = inputs.read_text()
    print(part_1(text))
    _ = part_2(text)


def part_1(text: str) -> int:
    values = parse(text)
    counts = collections.Counter(values)

    result = 1
    for num, _count in counts.most_common(3):
        result *= num

    return result


def part_2(text: str) -> None:
    pass


def parse(text) -> list[int]:
    return [int(n) for n in text.split()]
