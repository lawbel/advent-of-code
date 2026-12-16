"""Day 3: Foggy Forest"""

from __future__ import annotations

import itertools
import pathlib
from dataclasses import dataclass
from enum import StrEnum


def main() -> None:
    inputs = pathlib.Path("inputs/day_03.txt")
    text = inputs.read_text()
    print(part_1(text))
    print(part_2(text))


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

            max_width = width - x
            max_height = height - y
            max_size = min(max_width, max_height)

            top_left = Coord(x, y)
            for size in range(1, max_size):
                corners = [
                    top_left + Coord(size, 0),
                    top_left + Coord(0, size),
                    top_left + Coord(size, size),
                ]
                if all(grid[pt.y][pt.x] == Tile.Tree for pt in corners):
                    squares += 1

    return squares


def part_2(text: str) -> int:
    grid = parse(text)
    return count_tree_squares_rotated(grid)


def count_tree_squares_rotated(grid: list[list[Tile]]) -> int:
    width = len(grid[0]) if grid else 0
    height = len(grid)

    squares = 0

    for y, row in enumerate(grid):
        for x, tile in enumerate(row):
            if tile != Tile.Tree:
                continue

            max_width = width - x
            max_height = height - y
            base = Coord(x, y)

            # We disallow steps going straight down, to avoid double-counting.
            # The key point is to accept steps in a quarter of the plane such
            # as θ ∈ [0, 90°) - to use a range which is inclusive at one end,
            # and exclusive at the other.
            for coord_x, coord_y in itertools.product(
                range(1, max_width),
                range(max_height),
            ):
                step_south_east = Coord(coord_x, coord_y)
                step_south_west = step_south_east.rot_90_clockwise()
                complete_the_square = step_south_east + step_south_west

                corners = [
                    base + step_south_east,
                    base + step_south_west,
                    base + complete_the_square,
                ]
                if all(
                    (0 <= pt.x < width and 0 <= pt.y < height)
                    and grid[pt.y][pt.x] == Tile.Tree
                    for pt in corners
                ):
                    squares += 1

    return squares


@dataclass
class Coord:
    x: int
    y: int

    def __add__(self, other: Coord) -> Coord:
        return Coord(self.x + other.x, self.y + other.y)

    def rot_90_clockwise(self) -> Coord:
        return Coord(self.y, -self.x)


class Tile(StrEnum):
    Tree = "#"
    Ground = "."


def parse(text: str) -> list[list[Tile]]:
    trimmed = text.strip()
    return [[Tile(c) for c in line] for line in trimmed.splitlines()]
