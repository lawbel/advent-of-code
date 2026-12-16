from aoc_2026 import day_04


def test_part_1() -> None:
    for text, expected in barcodes.items():
        barcode = day_04.parse_line(text)
        assert day_04.minimum_printer_instructions(barcode) == expected


def test_part_2() -> None:
    pass


barcodes = {
    "rgbrgbrgbr": 3,
    "?rv": 2,
    "o??v???y": 5,
    "??bg?v??": 4,
    "??b?????": 1,
    "???": 1,
}
