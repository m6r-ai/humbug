"""Tests for the Markdown tree the window draws."""

# pylint: disable=unused-import
import syntax.parser_imports
# pylint: enable=unused-import

from ui.markdown_tree import markdown_tree


def _strip(node: dict) -> dict:
    """Return a node without source lines, for comparing structure."""
    stripped = {key: value for key, value in node.items() if key not in ("line", "children")}
    stripped["children"] = [_strip(child) for child in node["children"]]
    return stripped


def _text(text: str) -> dict:
    return {"kind": "text", "text": text, "children": []}


def test_inline_formatting_is_nested_in_its_paragraph():
    """Bold, emphasis, code and links sit inside the paragraph, holding their text."""
    tree = markdown_tree("Some **bold**, *em*, `code` and [a link](b.md \"Title\")\n", "/m/a.md")

    assert _strip(tree) == {"kind": "document", "children": [{
        "kind": "paragraph",
        "children": [
            _text("Some "),
            {"kind": "bold", "children": [_text("bold")]},
            _text(", "),
            {"kind": "emphasis", "children": [_text("em")]},
            _text(", "),
            {"kind": "inline_code", "text": "code", "children": []},
            _text(" and "),
            {"kind": "link", "url": "b.md", "title": "Title", "children": [_text("a link")]},
        ],
    }]}


def test_blocks_carry_their_kind_details_and_source_line():
    """Headings, lists and code blocks say what they need to be drawn, and where they start."""
    tree = markdown_tree("## Part one\n\n3. three\n\n```python\nprint(1)\n```\n", "/m/a.md")
    heading, ordered, code = tree["children"]

    assert (heading["kind"], heading["level"], heading["anchor"], heading["line"]) == ("heading", 2, "part-one", 0)
    assert (ordered["kind"], ordered["start"]) == ("ordered_list", 3)
    assert ordered["children"][0]["line"] == 2
    assert (code["kind"], code["language"], code["text"], code["line"]) == ("code_block", "python", "print(1)", 4)


def test_a_code_block_in_a_language_humbug_colours_carries_its_colours():
    """A code block's lines are coloured as an editor's would be: runs covering each line."""
    tree = markdown_tree("```python\nx = 1\nprint(x)\n```\n", "/m/a.md")
    code = tree["children"][0]

    assert len(code["lines"]) == 2
    assert [sum(length for length, _ in line) for line in code["lines"]] == [5, 8]
    assert len({style for line in code["lines"] for _, style in line}) > 1


def test_a_code_block_in_plain_text_or_an_unknown_language_has_no_colours():
    """Only languages Humbug colours are given colours."""
    tree = markdown_tree("```\nplain\n```\n\n```nosuchlanguage\nplain\n```\n", "/m/a.md")

    assert all("lines" not in code for code in tree["children"])


def test_a_table_keeps_its_header_and_alignment():
    """Table cells say whether they are headers and how they are aligned."""
    tree = markdown_tree("| A | B |\n|---|--:|\n| 1 | 2 |\n", "/m/a.md")
    table = tree["children"][0]
    header_row = table["children"][0]["children"][0]
    body_row = table["children"][1]["children"][0]

    assert table["kind"] == "table"
    assert [(cell["header"], cell["align"]) for cell in header_row["children"]] == [(True, "left"), (True, "right")]
    assert [(cell["header"], cell["align"]) for cell in body_row["children"]] == [(False, "left"), (False, "right")]


def test_a_relative_image_is_resolved_against_the_source_folder():
    """An image path relative to the Markdown file becomes absolute, since the window cannot resolve it."""
    tree = markdown_tree("![a picture](img/p.png)\n", "/m/docs/a.md")
    image = tree["children"][0]["children"][0]

    assert (image["kind"], image["url"], image["alt"]) == ("image", "/m/docs/img/p.png", "a picture")


def test_web_and_absolute_images_are_kept():
    """Images on the web, or at absolute paths, keep their URLs."""
    tree = markdown_tree("![w](https://example.com/p.png) ![f](/abs/p.png) ![u](file:///abs/q.png)\n", "/m/a.md")
    urls = [node["url"] for node in tree["children"][0]["children"] if node["kind"] == "image"]

    assert urls == ["https://example.com/p.png", "/abs/p.png", "/abs/q.png"]


def test_quotes_and_rules_are_blocks():
    """Blockquotes and horizontal rules are their own blocks."""
    tree = markdown_tree("> quoted\n\n---\n", "/m/a.md")

    assert [child["kind"] for child in tree["children"]] == ["blockquote", "horizontal_rule"]
