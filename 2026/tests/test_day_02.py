from aoc_2026 import day_02


def test_part_1() -> None:
    assert day_02.part_1("obbvb") == 16
    assert day_02.part_1("roygbv") == 11
    assert day_02.part_1("vbgyor") == 30
    assert day_02.part_1("vvvvvv") == 35


def test_part_2() -> None:
    assert day_02.part_2("rybryb") == 32
    assert day_02.part_2("vrvbvg") == 33
    assert day_02.part_2("groovyyoyo") == 55
    assert day_02.part_2("roygbvroygbvroygbv") == 103
