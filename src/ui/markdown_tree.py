import os
from typing import Any

from markdown_.markdown_ast_builder import MarkdownASTBuilder
from markdown_.markdown_ast_node import (
    MarkdownASTBlockquoteNode, MarkdownASTBoldNode, MarkdownASTCodeBlockNode, MarkdownASTDocumentNode,
    MarkdownASTEmphasisNode, MarkdownASTHeadingNode, MarkdownASTHorizontalRuleNode, MarkdownASTImageNode,
    MarkdownASTInlineCodeNode, MarkdownASTLineBreakNode, MarkdownASTLinkNode, MarkdownASTListItemNode,
    MarkdownASTNode, MarkdownASTOrderedListNode, MarkdownASTParagraphNode, MarkdownASTStrikethroughNode,
    MarkdownASTTableBodyNode, MarkdownASTTableCellNode, MarkdownASTTableHeaderNode, MarkdownASTTableNode,
    MarkdownASTTableRowNode, MarkdownASTTextNode, MarkdownASTUnorderedListNode,
)
from syntax.programming_language import ProgrammingLanguage
from syntax.programming_language_utils import ProgrammingLanguageUtils

from ui.code_highlighter import CodeHighlighter


NodeTree = dict[str, Any]

# Nodes the window draws only from their kind and children.
_SIMPLE_KINDS: dict[type, str] = {
    MarkdownASTParagraphNode: "paragraph",
    MarkdownASTListItemNode: "list_item",
    MarkdownASTBoldNode: "bold",
    MarkdownASTEmphasisNode: "emphasis",
    MarkdownASTStrikethroughNode: "strikethrough",
    MarkdownASTLineBreakNode: "line_break",
    MarkdownASTTableNode: "table",
    MarkdownASTTableHeaderNode: "table_header",
    MarkdownASTTableBodyNode: "table_body",
    MarkdownASTTableRowNode: "table_row",
    MarkdownASTHorizontalRuleNode: "horizontal_rule",
    MarkdownASTBlockquoteNode: "blockquote",
}


def markdown_tree(text: str, source_path: str) -> NodeTree:
    """
    Parse Markdown into the tree of nodes the window draws.

    The parsing is Humbug's own, as the Qt desktop uses, so both show the same
    structure.  Each node is a dictionary with a "kind", its "children", the
    0-based source line it starts on where it has one, and whatever else its
    kind needs.  A relative image path is resolved against the source file's
    folder, because the window cannot resolve it.

    Args:
        text: The Markdown.
        source_path: The file the Markdown came from.

    Returns:
        The document node.
    """
    document = MarkdownASTBuilder(True).build_ast(text)
    return _encode(document, os.path.dirname(source_path))


def _encode(node: MarkdownASTNode, source_dir: str) -> NodeTree:
    """Encode a node and its children."""
    encoded: NodeTree = {"kind": _kind(node)}
    encoded.update(_attributes(node, source_dir))
    if node.line_start is not None:
        encoded["line"] = node.line_start

    encoded["children"] = [_encode(child, source_dir) for child in node.children]
    return encoded


def _kind(node: MarkdownASTNode) -> str:
    """Return the name the window knows a node's kind by."""
    simple = _SIMPLE_KINDS.get(type(node))
    if simple is not None:
        return simple

    kinds: list[tuple[type, str]] = [
        (MarkdownASTDocumentNode, "document"),
        (MarkdownASTHeadingNode, "heading"),
        (MarkdownASTOrderedListNode, "ordered_list"),
        (MarkdownASTUnorderedListNode, "unordered_list"),
        (MarkdownASTTextNode, "text"),
        (MarkdownASTInlineCodeNode, "inline_code"),
        (MarkdownASTLinkNode, "link"),
        (MarkdownASTImageNode, "image"),
        (MarkdownASTCodeBlockNode, "code_block"),
        (MarkdownASTTableCellNode, "table_cell"),
    ]
    for node_type, kind in kinds:
        if isinstance(node, node_type):
            return kind

    raise ValueError(f"Unknown Markdown node: {type(node).__name__}")


def _attributes(node: MarkdownASTNode, source_dir: str) -> NodeTree:
    """Return what a node's kind needs beyond its children."""
    if isinstance(node, MarkdownASTHeadingNode):
        return {"level": node.level, "anchor": node.anchor_id}

    if isinstance(node, MarkdownASTOrderedListNode):
        return {"start": node.start}

    if isinstance(node, (MarkdownASTTextNode, MarkdownASTInlineCodeNode)):
        return {"text": node.content}

    if isinstance(node, MarkdownASTLinkNode):
        return {"url": node.url, "title": node.title}

    if isinstance(node, MarkdownASTImageNode):
        return {"url": _image_url(node.url, source_dir), "alt": node.alt_text, "title": node.title}

    if isinstance(node, MarkdownASTCodeBlockNode):
        return _code_block(node)

    if isinstance(node, MarkdownASTTableCellNode):
        return {"header": node.is_header, "align": node.alignment}

    return {}


def _code_block(node: MarkdownASTCodeBlockNode) -> NodeTree:
    """
    Return a code block's language and text, and its colours if its language is one Humbug colours.

    The colours are those an editor's text is given, so code looks the same in
    a conversation, a preview and an editor.
    """
    block: NodeTree = {"language": node.language_name, "text": node.content}
    language = ProgrammingLanguageUtils.from_name(node.language_name)
    if language not in (ProgrammingLanguage.TEXT, ProgrammingLanguage.UNKNOWN):
        coloured = CodeHighlighter(language).update(node.content)
        if coloured is not None:
            block["lines"] = coloured[2]

    return block


def _image_url(url: str, source_dir: str) -> str:
    """Return an image's URL with a relative file path made absolute."""
    if url.startswith(("http://", "https://", "data:")):
        return url

    if url.startswith("file://"):
        url = url[len("file://"):]

    if os.path.isabs(url):
        return url

    return os.path.normpath(os.path.join(source_dir, url))
