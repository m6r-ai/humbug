"""Sharing the width of the tab area among its columns."""

import math


def fit_column_widths(wanted: list[int], minimums: list[int], floor: int, available: int) -> list[int]:
    """
    Share the available width among columns in proportion to the widths they want, each kept to its minimum.

    A column whose share would fall below its minimum is given its minimum, and the others share
    what is left.  When even the minimums do not fit, the columns whose minimums are above the
    floor give up the difference in proportion to how far above it they are, so a column that
    asked for more room is narrowed only once every other column is at the floor.

    Args:
        wanted: The width each column would like
        minimums: The narrowest each column should be, each at least floor
        floor: The narrowest any column may be
        available: The width to share among the columns, without the handles between them

    Returns:
        Each column's width
    """
    excess = sum(minimums) - available
    if excess > 0:
        above = [minimum - floor for minimum in minimums]
        total_above = sum(above)
        if total_above == 0:
            return list(minimums)

        return [
            max(floor, minimum - math.ceil(excess * share / total_above))
            for minimum, share in zip(minimums, above)
        ]

    pinned = [False] * len(wanted)
    scale = 0.0
    while True:
        free_wanted = sum(width for width, held in zip(wanted, pinned) if not held)
        remaining = available - sum(minimum for minimum, held in zip(minimums, pinned) if held)
        scale = remaining / free_wanted if free_wanted else 0.0
        newly_pinned = [
            index for index, held in enumerate(pinned)
            if not held and wanted[index] * scale < minimums[index]
        ]
        if not newly_pinned:
            break

        for index in newly_pinned:
            pinned[index] = True

    return [
        minimum if held else max(minimum, math.ceil(width * scale))
        for width, minimum, held in zip(wanted, minimums, pinned)
    ]
