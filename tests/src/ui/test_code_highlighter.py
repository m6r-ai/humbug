"""Tests for colouring code line by line."""

import syntax.parser_imports  # pylint: disable=unused-import

from syntax.lexer import TokenType
from syntax.programming_language import ProgrammingLanguage
from syntax.token_style import TOKEN_STYLES
from ui.code_highlighter import CodeHighlighter


KEYWORD = TOKEN_STYLES[TokenType.KEYWORD]
STRING = TOKEN_STYLES[TokenType.STRING]
COMMENT = TOKEN_STYLES[TokenType.COMMENT]


def _styles(spans: list[list[int]], line: str) -> list[tuple[str, int]]:
    """Return a line's runs as the text each covers and its style."""
    runs = []
    position = 0
    for length, style in spans:
        runs.append((line[position:position + length], style))
        position += length

    return runs


def _full(text: str, language: ProgrammingLanguage = ProgrammingLanguage.PYTHON) -> list[list[list[int]]]:
    """Colour a text from nothing and return every line's colours."""
    change = CodeHighlighter(language).update(text)
    assert change is not None
    return change[2]


class TestColouring:
    """How a line is coloured."""

    def test_runs_cover_the_whole_line_in_characters(self):
        """A line's runs add up to its length in characters, and the space before a token takes its colour."""
        line = 'x = "héllo 😀"  # note'
        spans = _full(line)[0]

        assert sum(length for length, _ in spans) == len(line)
        assert (' "héllo 😀"', STRING) in _styles(spans, line)
        assert _styles(spans, line)[-1] == ("  # note", COMMENT)

    def test_keywords_are_coloured_as_keywords(self):
        """A language's keywords take the keyword style."""
        assert _styles(_full("def f():")[0], "def f():")[0] == ("def", KEYWORD)

    def test_a_line_continues_from_the_state_the_line_before_ended_in(self):
        """A string opened on one line colours the lines it runs on through."""
        lines = _full('x = """\nnot code\n"""')

        assert _styles(lines[1], "not code") == [("not code", STRING)]

    def test_empty_lines_have_no_runs(self):
        """An empty line has nothing to colour."""
        assert _full("a\n\nb")[1] == []

    def test_text_with_no_language_is_one_run(self):
        """Text in no particular language is one run per line, all in one colour."""
        lines = _full("hello world\nbye", ProgrammingLanguage.TEXT)

        assert [len(spans) for spans in lines] == [1, 1]
        assert lines[0][0][0] == 11


class TestChanges:
    """Colouring again after the text changes."""

    def test_the_first_colouring_covers_every_line(self):
        """Colouring a text from nothing gives every line, replacing none."""
        change = CodeHighlighter(ProgrammingLanguage.PYTHON).update("a = 1\nb = 2")

        assert change is not None
        assert (change[0], change[1], len(change[2])) == (0, 0, 2)

    def test_an_unchanged_text_gives_nothing(self):
        """Colouring the same text again changes nothing."""
        highlighter = CodeHighlighter(ProgrammingLanguage.PYTHON)
        highlighter.update("a = 1")

        assert highlighter.update("a = 1") is None

    def test_editing_one_line_colours_only_that_line(self):
        """A change inside a line that leaves the parser where it was colours that line alone."""
        highlighter = CodeHighlighter(ProgrammingLanguage.PYTHON)
        highlighter.update("a = 1\nb = 2\nc = 3")
        change = highlighter.update("a = 1\nb = 22\nc = 3")

        assert change is not None
        assert (change[0], change[1], len(change[2])) == (1, 1, 1)

    def test_inserted_and_removed_lines_are_spliced(self):
        """Inserting lines replaces none and adds them; removing lines replaces them with none."""
        highlighter = CodeHighlighter(ProgrammingLanguage.PYTHON)
        highlighter.update("a = 1\nc = 3")
        inserted = highlighter.update("a = 1\nb = 2\nx = 4\nc = 3")
        removed = highlighter.update("a = 1\nc = 3")

        assert inserted is not None and (inserted[0], inserted[1], len(inserted[2])) == (1, 0, 2)
        assert removed is not None and (removed[0], removed[1], removed[2]) == (1, 2, [])

    def test_a_change_that_alters_later_lines_colours_them_too(self):
        """Opening a string colours every line after it that it now runs through."""
        highlighter = CodeHighlighter(ProgrammingLanguage.PYTHON)
        highlighter.update("x = 1\ny = 2\nz = 3")
        change = highlighter.update('x = """\ny = 2\nz = 3')

        assert change is not None
        assert (change[0], change[1]) == (0, 3)
        assert _styles(change[2][2], "z = 3") == [("z = 3", STRING)]

    def test_colours_after_changes_match_colouring_from_nothing(self):
        """However a text was reached, its colours are those it has when coloured from nothing."""
        highlighter = CodeHighlighter(ProgrammingLanguage.PYTHON)
        held: list = []
        texts = [
            "def f():\n    return 1\n",
            'def f():\n    """doc\n    return 1\n',
            'def f():\n    """doc"""\n    return 1\n',
            "class A:\n    x = 'a'\n\n# end\n",
            "",
        ]
        for text in texts:
            change = highlighter.update(text)
            if change is not None:
                start, removed, lines = change
                held[start:start + removed] = lines

            assert held == _full(text)
