"""Day 2: Fulminating Farmland"""

import pathlib

WAYPOINTS = "roygbv"
INDEX = {char: i for i, char in enumerate(WAYPOINTS)}
LOOP = len(WAYPOINTS)


def main() -> None:
    inputs = pathlib.Path("inputs/day_02.txt")
    text = inputs.read_text()
    print(part_1(text))


def part_1(text: str) -> int:
    prog = text.strip()
    return run_program(prog)


def run_program(prog: str) -> int:
    distance = 0
    current = WAYPOINTS[0]

    for char in prog:
        this = INDEX[current]
        next = INDEX[char]

        # Adding and subtracting 1 like this has the effect of changing
        # 0 to <modulus>, whilst leaving all other values the same. Exactly
        # what we need here, as travelling e.g. r -> r requires a
        # full 6 steps, not 0.
        step = 1 + (next - this - 1) % LOOP

        current = char
        distance += step

    return distance


def part_2(text: str) -> None:
    pass
