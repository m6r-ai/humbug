"""Tests for sharing the tab area's width among its columns."""

from desktop.tab_manager.column_widths import fit_column_widths


class TestFitColumnWidths:
    """Columns share the width in proportion to what they want, each kept to its minimum."""

    def test_columns_share_in_proportion_to_what_they_want(self) -> None:
        """With no minimum in the way, each column gets its proportional share."""
        assert fit_column_widths([1000, 500], [200, 200], 200, 900) == [600, 300]

    def test_a_column_is_not_narrowed_below_its_minimum(self) -> None:
        """A column whose share would fall below its minimum keeps the minimum, and the others take the rest."""
        widths = fit_column_widths([1100, 1024], [1020, 200], 200, 1400)

        assert widths == [1020, 380]

    def test_several_columns_give_way_to_a_protected_one(self) -> None:
        """Every unprotected column shrinks before the protected column does."""
        widths = fit_column_widths([1100, 1024, 1024], [1020, 200, 200], 200, 1600)

        assert widths[0] == 1020
        assert widths[1] == widths[2] == 290

    def test_when_minimums_do_not_fit_the_protected_column_gives_up_the_difference(self) -> None:
        """If even the minimums are too wide, the columns above the floor are narrowed and the rest stay at it."""
        widths = fit_column_widths([1100, 1024, 1024], [1020, 200, 200], 200, 1100)

        assert widths == [700, 200, 200]

    def test_minimums_all_at_the_floor_stay_at_the_floor(self) -> None:
        """Columns that are all at the floor are not narrowed further, however little room there is."""
        assert fit_column_widths([1024, 1024], [200, 200], 200, 300) == [200, 200]

    def test_spare_room_is_shared_out(self) -> None:
        """When there is more room than the columns want, each grows in proportion."""
        assert fit_column_widths([400, 200], [200, 200], 200, 900) == [600, 300]
