"""Day 4: Perilous Pier"""

from __future__ import annotations

import itertools
import pathlib
from collections.abc import Iterable
from enum import StrEnum


def main() -> None:
    inputs = pathlib.Path("inputs/day_04.txt")
    text = inputs.read_text()
    print(part_1(text))
    print(part_2(text))


def part_1(text: str) -> int:
    barcodes = parse(text)
    return sum(minimum_printer_instructions(barcode) for barcode in barcodes)


def minimum_printer_instructions(barcode: list[Colour]) -> int:
    limit = len(barcode)

    for instructions in range(1, limit):
        batched = itertools.batched(barcode, instructions)
        groups = transpose(batched, fillvalue=Colour.illegible)
        criteria = [Colour.choose(group) for group in groups]
        if None not in criteria:
            return instructions

    return limit


def transpose[T](
    matrix: Iterable[Iterable[T]],
    fillvalue: T,
) -> Iterable[Iterable[T]]:
    return itertools.zip_longest(*matrix, fillvalue=fillvalue)


def part_2(text: str) -> int:
    trimmed = text.strip()
    joined = "".join(trimmed.splitlines())
    barcode = parse_line(joined)
    return minimum_printer_instructions(barcode)


class Colour(StrEnum):
    red = "r"
    orange = "o"
    yellow = "y"
    green = "g"
    blue = "b"
    violet = "v"
    illegible = "?"

    @staticmethod
    def choose(options: Iterable[Colour]) -> Colour | None:
        """
        Choose a colour that matches every option given. Any illegible colours
        are ignored / trivially matched.

        Returns:
            * a specific colour (not illegible) when only that colour matches;
            * illegible to indicate that any colour will match;
            * `None` to indicate that no colour will match.
        """
        uniques = {col for col in options if col != Colour.illegible}
        match len(uniques):
            case 0:
                return Colour.illegible
            case 1:
                return uniques.pop()
            case _:
                return None


def parse(text: str) -> list[list[Colour]]:
    trimmed = text.strip()
    return [parse_line(line) for line in trimmed.splitlines()]


def parse_line(line: str) -> list[Colour]:
    return [Colour(c) for c in line]
