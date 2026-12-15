from aoc_2026 import day_01


def test_part_1() -> None:
    assert day_01.part_1(example) == 186_276


def test_part_2() -> None:
    assert day_01.part_2(example) == 193_050


example = """
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
"""
