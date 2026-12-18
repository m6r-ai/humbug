import logging

from syntax.lexer import TokenType
from syntax.parser import ParserState
from syntax.parser_registry import ParserRegistry
from syntax.programming_language import ProgrammingLanguage
from syntax.token_style import TOKEN_STYLES


Span = list[int]


class CodeHighlighter:
    """
    Colour a text line by line, and after it changes, colour again only the lines that need it.

    Each line is coloured from the parser state the line before it ended in, as
    the Qt desktop's highlighter does.  After a change, colouring starts at the
    first line that differs and stops at the first unchanged line after the
    change that starts from the same state as before: every line after it
    would be coloured as it already is.

    A line's colours are runs of [length, style], with lengths counted in
    characters and covering the whole line, and styles as `TOKEN_STYLES` gives
    them.
    """

    def __init__(self, language: ProgrammingLanguage) -> None:
        """
        Initialise the highlighter with nothing coloured.

        Args:
            language: The language the text is written in.
        """
        self._language = language
        self._logger = logging.getLogger("CodeHighlighter")
        self._lines: list[str] = []
        self._spans: list[list[Span]] = []
        self._states: list[ParserState | None] = []

    def update(self, text: str) -> tuple[int, int, list[list[Span]]] | None:
        """
        Colour the text, as far as it differs from the text last coloured.

        Args:
            text: The whole text.

        Returns:
            None if the text has not changed.  Otherwise the first changed line,
            how many of the previously coloured lines from there are replaced,
            and the colours of the lines that replace them.
        """
        old = self._lines
        new = text.split("\n")
        shortest = min(len(old), len(new))
        prefix = 0
        while prefix < shortest and old[prefix] == new[prefix]:
            prefix += 1

        suffix = 0
        while suffix < shortest - prefix and old[-1 - suffix] == new[-1 - suffix]:
            suffix += 1

        if prefix == len(old) == len(new):
            return None

        shift = len(old) - len(new)
        state = self._states[prefix - 1] if prefix > 0 else None
        spans: list[list[Span]] = []
        states: list[ParserState | None] = []
        end = prefix
        while end < len(new):
            if end >= len(new) - suffix and state == self._starting_state(end + shift):
                break

            line_spans, state = self._colour(state, new[end])
            spans.append(line_spans)
            states.append(state)
            end += 1

        removed = end + shift - prefix
        self._lines = new
        self._spans[prefix:prefix + removed] = spans
        self._states[prefix:prefix + removed] = states
        return prefix, removed, spans

    def _starting_state(self, index: int) -> ParserState | None:
        """Return the state the previously coloured line at an index started from."""
        return self._states[index - 1] if index > 0 else None

    def _colour(self, state: ParserState | None, line: str) -> tuple[list[Span], ParserState | None]:
        """Colour one line, starting from the state the line before it ended in."""
        spans: list[Span] = []
        position = 0
        end_state: ParserState | None = None
        parser = ParserRegistry.create_parser(self._language)
        try:
            if parser is not None:
                end_state = parser.parse(state, line)
                while (token := parser.get_next_token()) is not None:
                    # The gap before a token takes the token's colour, as it does in the Qt desktop.
                    end = token.start + len(token.value)
                    if end > position:
                        self._add(spans, end - position, TOKEN_STYLES.get(token.type, 0))
                        position = end

        except Exception:
            # A parser that fails leaves the rest of the line uncoloured, as the Qt desktop's does.
            self._logger.exception("highlighting exception")

        if position < len(line):
            self._add(spans, len(line) - position, TOKEN_STYLES[TokenType.TEXT])

        return spans, end_state

    @staticmethod
    def _add(spans: list[Span], length: int, style: int) -> None:
        """Add a run to a line's colours, joining it to the run before if they look the same."""
        if spans and spans[-1][1] == style:
            spans[-1][0] += length

        else:
            spans.append([length, style])
