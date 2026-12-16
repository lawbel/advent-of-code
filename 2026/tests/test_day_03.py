from aoc_2026 import day_03


def test_part_1() -> None:
    for grid in one_squares:
        assert day_03.part_1(grid) == 1
    for grid in two_squares:
        assert day_03.part_1(grid) == 2
    assert day_03.part_1(five_squares) == 5
    assert day_03.part_1(thirty_squares) == 30


def test_part_2() -> None:
    for grid in one_squares_rotated:
        assert day_03.part_2(grid) == 1
    for grid in six_squares_rotated:
        assert day_03.part_2(grid) == 6
    assert day_03.part_2(five_squares_rotated) == 5
    assert day_03.part_2(hundred_ninety_six_squares_rotated) == 196


one_square_a = """
#...#
.....
.....
.....
#...#
"""

one_square_b = """
.#..#
.....
.....
.#..#
.....
"""

one_square_c = """
.....
.....
.##..
.##..
.....
"""

one_square_d = """
#.###
.##.#
##.##
.#.#.
.##.#
"""

one_squares = [
    one_square_a,
    one_square_b,
    one_square_c,
    one_square_d,
]


two_squares_a = """
#..#
.##.
.##.
#..#
"""

two_squares_b = """
#...#
.....
..#.#
.....
#.#.#
"""

two_squares_c = """
#...#..
.......
..#...#
.......
#...#..
.......
..#...#
"""

two_squares_d = """
.##..
.##.#
.....
#.##.
..##.
"""

two_squares = [
    two_squares_a,
    two_squares_b,
    two_squares_c,
    two_squares_d,
]


five_squares = """
#.#.#
.....
#.#.#
.....
#.#.#
"""

thirty_squares = """
#####
#####
#####
#####
#####
"""


one_square_rotated_a = """
#...#
.....
.....
.....
#...#
"""

one_square_rotated_b = """
.#...
....#
.....
#....
...#.
"""

one_square_rotated_c = """
..#..
.....
#...#
.....
..#..
"""

one_square_rotated_d = """
....#..
.......
#......
.......
......#
.......
..#....
"""

one_squares_rotated = [
    one_square_rotated_a,
    one_square_rotated_b,
    one_square_rotated_c,
    one_square_rotated_d,
]


six_squares_rotated_a = """
#..#..#
.......
.......
#..#..#
.......
.......
#..#..#
"""

six_squares_rotated_b = """
..#....
....#..
.#....#
...#...
#....#.
..#....
....#..
"""

six_squares_rotated = [
    six_squares_rotated_a,
    six_squares_rotated_b,
]


five_squares_rotated = """
#.###
.##.#
##.##
.#.#.
.##.#
"""

hundred_ninety_six_squares_rotated = """
#######
#######
#######
#######
#######
#######
#######
"""
