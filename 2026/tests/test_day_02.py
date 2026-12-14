from aoc_2026 import day_02


def test_part_1() -> None:
    assert 16 == day_02.part_1("obbvb")
    assert 11 == day_02.part_1("roygbv")
    assert 30 == day_02.part_1("vbgyor")
    assert 35 == day_02.part_1("vvvvvv")


def test_part_2() -> None:
    assert 32 == day_02.part_2("rybryb")
    assert 33 == day_02.part_2("vrvbvg")
    assert 55 == day_02.part_2("groovyyoyo")
    assert 103 == day_02.part_2("roygbvroygbvroygbv")
