from aoc_2026 import day_04


def test_part_1() -> None:
    for text, expected in barcodes.items():
        barcode = day_04.parse_line(text)
        assert day_04.minimum_printer_instructions(barcode) == expected


def test_part_2() -> None:
    text = "".join(barcodes_16_combined)
    barcode = day_04.parse_line(text)
    assert day_04.minimum_printer_instructions(barcode) == 16


barcodes = {
    "rgbrgbrgbr": 3,
    "?rv": 2,
    "o??v???y": 5,
    "??bg?v??": 4,
    "??b?????": 1,
    "???": 1,
}


barcodes_16_combined = [
    "rro??",
    "?g",
    "?g???",
    "??r?????",
    "??g?",
    "??",
    "yy?v?o",
    "???v",
    "b?g??",
    "?y??v?or",
    "????r?o",
    "??",
    "?????",
    "?r??v?r",
]
