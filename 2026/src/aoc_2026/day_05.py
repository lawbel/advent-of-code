"""Day 5: Rhythmic Factory"""

from __future__ import annotations

import itertools
import math as maths
import pathlib
from dataclasses import dataclass


def main() -> None:
    inputs = pathlib.Path("inputs/day_05.txt")
    text = inputs.read_text()
    print(part_1(text))
    print(part_2(text))


def part_1(text: str) -> int:
    buttons = parse_many(text)
    return sum_reachable_in_upto_n_button_presses(buttons, n=3)


def part_2(text: str) -> int:
    buttons = parse_many(text)
    return sum_reachable_below_limit(buttons, limit=10_000)


def sum_reachable_in_upto_n_button_presses(
    buttons: list[Button],
    n: int,
    init_value: int = 0,
) -> int:
    reachable = {init_value}

    for size in range(1, n + 1):
        for sequence in itertools.product(buttons, repeat=size):
            value = init_value
            for button in sequence:
                value = press(value, button)
            reachable.add(value)

    return sum(reachable)


def sum_reachable_below_limit(
    buttons: list[Button],
    limit: int,
    init_value: int = 0,
) -> int:
    reachable = {init_value}
    current_candidates = {init_value}

    while current_candidates:
        next_candidates: set[int] = set()

        for candidate in current_candidates:
            for button in buttons:
                new = press(candidate, button)
                if new < limit and new not in reachable:
                    reachable.add(new)
                    next_candidates.add(new)

        current_candidates = next_candidates

    return sum(reachable)


def press(value: int, button: Button) -> int:
    match button:
        case Append(0):
            return value * 10
        case Append(digits) if not value:
            return digits
        case Append(digits):
            shift = maths.floor(maths.log10(digits)) + 1
            return value * pow(10, shift) + digits

        case Backspace():
            return value // 10
        case Divide(num):
            return value // num
        case Multiply(num):
            return value * num

        case Replace(orig, new):
            digits = str(value)
            replaced = digits.replace(orig, new)
            return int(replaced)

        case Octal():
            octal = oct(value)[2:]
            return int(octal)


def parse_many(text: str) -> list[Button]:
    return [parse(block) for block in text.strip().split()]


def parse(text: str) -> Button:
    core = text.lstrip("[").rstrip("]")

    if core.startswith("/"):
        value = int(core[1:])
        return Divide(value)
    elif core.startswith("*"):
        value = int(core[1:])
        return Multiply(value)

    elif "->" in core:
        orig, new = core.split("->")
        return Replace(orig, new)

    elif core.lower() == "oct":
        return Octal()
    elif core.lower() == "bksp":
        return Backspace()

    value = int(core)
    return Append(value)


type Button = Append | Multiply | Divide | Replace | Octal | Backspace


@dataclass
class Append:
    value: int


@dataclass
class Multiply:
    value: int


@dataclass
class Divide:
    value: int


@dataclass
class Replace:
    orig: str
    new: str


@dataclass
class Octal:
    pass


@dataclass
class Backspace:
    pass
