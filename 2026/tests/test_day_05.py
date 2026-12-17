from aoc_2026 import day_05


def test_parser():
    assert day_05.parse_many("[9] [*9] [/2] [1->9] [oct] [bksp]") == [
        day_05.Append(9),
        day_05.Multiply(9),
        day_05.Divide(2),
        day_05.Replace("1", "9"),
        day_05.Octal(),
        day_05.Backspace(),
    ]


def test_button_presses() -> None:
    assert day_05.press(0, day_05.parse("[3]")) == 3
    assert day_05.press(3, day_05.parse("[3]")) == 33

    assert day_05.press(0, day_05.parse("[*11]")) == 0
    assert day_05.press(123, day_05.parse("[*11]")) == 1353

    assert day_05.press(118, day_05.parse("[/7]")) == 16
    assert day_05.press(16, day_05.parse("[/7]")) == 2

    assert day_05.press(101, day_05.parse("[1->8]")) == 808
    assert day_05.press(0, day_05.parse("[0->8]")) == 8

    assert day_05.press(123, day_05.parse("[oct]")) == 173
    assert day_05.press(173, day_05.parse("[oct]")) == 255

    assert day_05.press(26, day_05.parse("[bksp]")) == 2
    assert day_05.press(2, day_05.parse("[bksp]")) == 0
    assert day_05.press(0, day_05.parse("[bksp]")) == 0


def test_part_1() -> None:
    assert day_05.part_1("[9] [*9] [/2] [1->9] [oct] [bksp]") == 4268


def test_part_2() -> None:
    assert day_05.part_2("[9] [*9] [/2] [1->9] [oct] [bksp]") == 35_332_647
