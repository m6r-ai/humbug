"""What can be done with a mission's final report: the files it names, and keeping it as a Word document or a PDF."""

import os
import re

from PySide6.QtCore import QBuffer, QByteArray, QIODevice, QMarginsF
from PySide6.QtGui import QFont, QPageLayout, QPageSize, QPdfWriter, QTextDocument

from docx import document_ir_to_docx_ast, serialise_docx
from markdown_.markdown_ast_builder import MarkdownASTBuilder
from markdown_.markdown_to_document_ir import markdown_ast_to_document_ir
from mindspace.journal_entry import JournalActor
from mindspace.mindspace import Mindspace


# How many of the files a report names are offered to open.
_MAX_REPORT_FILES = 6

# Something that reads as a path to a file: one or more names joined by slashes, ending in an extension.
_PATH = re.compile(r"(?<![\w/.-])((?:[\w.-]+/)*[\w.-]+\.[A-Za-z0-9]{1,8})(?![\w/-])")


def report_files(report: str, mindspace: Mindspace) -> list[str]:
    """
    Return the files in the mindspace a report names, in the order it names them, without repeats.

    Only names of files that exist are returned, so a name the lead got wrong, or a file it
    has since removed, is not offered.

    Args:
        report: The report, in Markdown
        mindspace: The open mindspace the paths are relative to
    """
    root = mindspace.mindspace_path()
    found: list[str] = []
    for match in _PATH.finditer(report):
        relative = os.path.normpath(match.group(1).lstrip("./"))
        absolute = os.path.join(root, relative)
        if (
            relative in found or relative.startswith("..") or mindspace.is_humbug_path(absolute)
            or not os.path.isfile(absolute)
        ):
            continue

        found.append(relative)
        if len(found) == _MAX_REPORT_FILES:
            break

    return found


# The line under a table's heading row: dashes between bars, with optional colons for alignment.
_TABLE_RULE = re.compile(r"^\s*\|?\s*:?-+:?\s*(\|\s*:?-+:?\s*)+\|?\s*$")


def with_tables_set_apart(text: str) -> str:
    """
    Return Markdown with a blank line before any table that follows straight on from a line of text.

    Leads often write a table directly under the sentence that introduces it.  Without the blank
    line the table is not recognised, and is shown as a row of bars and dashes.
    """
    lines = text.split("\n")
    result: list[str] = []
    for index, line in enumerate(lines):
        starts_table = (
            "|" in line and index + 1 < len(lines) and _TABLE_RULE.match(lines[index + 1]) is not None
            and not _TABLE_RULE.match(line)
        )
        if starts_table and result and result[-1].strip() and "|" not in result[-1]:
            result.append("")

        result.append(line)

    return "\n".join(result)


def report_as_word(report: str) -> bytes:
    """
    Return a report as a Word document, with its headings, lists, tables and emphasis.

    Args:
        report: The report, in Markdown
    """
    builder = MarkdownASTBuilder(True)
    builder.update_ast(report, "", "report.md")
    return serialise_docx(document_ir_to_docx_ast(markdown_ast_to_document_ir(builder.document())))


def report_as_pdf(report: str, font: QFont) -> bytes:
    """
    Return a report as a PDF on A4 pages, laid out as Mission Control shows it, with its headings, lists and tables.

    Args:
        report: The report, in Markdown
        font: The font to set the report's text in
    """
    data = QByteArray()
    buffer = QBuffer(data)
    buffer.open(QIODevice.OpenModeFlag.WriteOnly)
    writer = QPdfWriter(buffer)
    writer.setPageLayout(QPageLayout(
        QPageSize(QPageSize.PageSizeId.A4), QPageLayout.Orientation.Portrait, QMarginsF(18, 18, 18, 18),
        QPageLayout.Unit.Millimeter
    ))
    writer.setResolution(300)
    document = QTextDocument()
    document.setDefaultFont(font)
    document.setMarkdown(with_tables_set_apart(report))
    document.print_(writer)
    # The PDF is complete only once the writer is let go.
    del writer
    buffer.close()
    return bytes(data.data())


def save_report(mindspace: Mindspace, path: str, content: bytes) -> None:
    """
    Write a saved report, recording the write in the change journal when the file is in the mindspace.

    The journal records the write before it happens, like any other change made through
    Humbug, and the record is cancelled if the write then fails.

    Args:
        mindspace: The open mindspace
        path: Absolute path to write
        content: The document

    Raises:
        OSError: If the file cannot be written
    """
    target = mindspace.journal_target(path)
    entry = None
    if target is not None:
        journal, relative = target
        entry = journal.record_write(path, relative, content, JournalActor.HUMAN, "")

    try:
        with open(path, "wb") as handle:
            handle.write(content)

    except OSError:
        if target is not None and entry is not None:
            target[0].void_entries([entry])

        raise
