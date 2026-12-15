"""Day 3: Foggy Forest"""

from __future__ import annotations

import pathlib
from dataclasses import dataclass
from enum import StrEnum


def main() -> None:
    inputs = pathlib.Path("inputs/day_03.txt")
    text = inputs.read_text()
    print(part_1(text))


def part_1(text: str) -> int:
    grid = parse(text)
    return count_tree_squares(grid)


def count_tree_squares(grid: list[list[Tile]]) -> int:
    width = len(grid[0]) if grid else 0
    height = len(grid)

    squares = 0

    # We can skip checking the final row or column, as there's no more room
    # for a square to occupy.
    for y, row in enumerate(grid[:-1]):
        for x, tile in enumerate(row[:-1]):
            if tile != Tile.Tree:
                continue

            max_width = (width - 1) - x
            max_height = (height - 1) - y
            max_size = min(max_width, max_height)

            for size in range(1, max_size + 1):
                corners = [
                    Coord(x + size, y),
                    Coord(x, y + size),
                    Coord(x + size, y + size),
                ]
                if all(grid[pt.y][pt.x] == Tile.Tree for pt in corners):
                    squares += 1

    return squares


def part_2(text: str) -> None:
    pass


@dataclass
class Coord:
    x: int
    y: int


class Tile(StrEnum):
    Tree = "#"
    Ground = "."


def parse(text: str) -> list[list[Tile]]:
    trimmed = text.strip()
    return [[Tile(c) for c in line] for line in trimmed.splitlines()]
