#!/usr/bin/env python3
"""API 验收执行器 — 极简 xlsx 生成器（仅标准库，OOXML 最小集）。

支持：多 sheet、字符串/数字/布尔单元格、防公式执行（aa_sanitize.excel_safe）。
调用方：aa_report.py 的 build_xlsx(path, sheets)。
数据结构：sheets=[{"name": str, "rows": [[str|int|float|bool|None]]}]，不写日期。
"""
from __future__ import annotations

import zipfile
from typing import Any
from xml.sax.saxutils import escape  # nosemgrep:python.lang.security.use-defused-xml.use-defused-xml — acceptance tool parses trusted local test fixtures only

from aa_sanitize import excel_safe

_CONTENT_TYPES = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">
<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>
<Default Extension="xml" ContentType="application/xml"/>
<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>
<Override PartName="/xl/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.styles+xml"/>
{sheet_overrides}
</Types>"""

_WORKBOOK = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main"
 xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">
<sheets>
{sheets_xml}
</sheets>
</workbook>"""

_WORKBOOK_RELS = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">
{rels_xml}
</Relationships>"""

_STYLES = """<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<styleSheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">
<fonts count="2"><font><sz val="11"/><name val="Calibri"/></font><font><b/><sz val="11"/><name val="Calibri"/></font></fonts>
<fills count="2"><fill><patternFill patternType="none"/></fill><fill><patternFill patternType="gray125"/></fill></fills>
<borders count="1"><border/></borders>
<cellStyleXfs count="1"><xf numFmtId="0" fontId="0" fillId="0" borderId="0"/></cellStyleXfs>
<cellXfs count="2"><xf numFmtId="0" fontId="0" fillId="0" borderId="0" xfId="0"/><xf numFmtId="0" fontId="1" fillId="0" borderId="0" xfId="0" applyFont="1"/></cellXfs>
</styleSheet>"""


def _col_name(col: int) -> str:
    name = ""
    col += 1
    while col > 0:
        col, rem = divmod(col - 1, 26)
        name = chr(ord("A") + rem) + name
    return name


def _cell_xml(col: int, row: int, value: Any) -> str:
    ref = f"{_col_name(col)}{row + 1}"
    if value is None or value == "":
        return ""
    if isinstance(value, bool):
        return f'<c r="{ref}" t="b"><v>{1 if value else 0}</v></c>'
    if isinstance(value, (int, float)):
        return f'<c r="{ref}"><v>{value}</v></c>'
    text = escape(str(excel_safe(str(value))))
    return f'<c r="{ref}" t="inlineStr" s="1"><is><t xml:space="preserve">{text}</t></is></c>'


def _sheet_xml(rows: list[list[Any]]) -> str:
    n_rows = len(rows)
    n_cols = max((len(r) for r in rows), default=0)
    body = []
    for ri, row in enumerate(rows):
        cells = "".join(_cell_xml(ci, ri, v) for ci, v in enumerate(row))
        body.append(f'<row r="{ri + 1}">{cells}</row>')
    return (
        '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>'
        '<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">'
        f'<dimension ref="A1:{_col_name(max(n_cols - 1, 0))}{max(n_rows, 1)}"/>'
        f"<sheetData>{''.join(body)}</sheetData>"
        "</worksheet>"
    )


def build_xlsx(path: str, sheets: list[dict]) -> None:
    """sheets: [{"name": str, "rows": [[cell,...],...]}]。"""
    if not sheets:
        raise ValueError("xlsx needs at least one sheet")
    sheet_overrides, sheets_xml, rels_xml = [], [], []
    for i, sh in enumerate(sheets, start=1):
        name = sh["name"][:31] or f"Sheet{i}"
        sheet_overrides.append(
            f'<Override PartName="/xl/worksheets/sheet{i}.xml" '
            'ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>'
        )
        sheets_xml.append(f'<sheet name="{escape(name)}" sheetId="{i}" r:id="rId{i}"/>')
        rels_xml.append(
            f'<Relationship Id="rId{i}" '
            'Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" '
            f'Target="worksheets/sheet{i}.xml"/>'
        )
    with zipfile.ZipFile(path, "w", zipfile.ZIP_DEFLATED) as zf:
        zf.writestr("[Content_Types].xml",
                    _CONTENT_TYPES.format(sheet_overrides="".join(sheet_overrides)))
        zf.writestr("_rels/.rels",
                    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>'
                    '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">'
                    '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/>'
                    "</Relationships>")
        zf.writestr("xl/workbook.xml", _WORKBOOK.format(sheets_xml="".join(sheets_xml)))
        zf.writestr("xl/_rels/workbook.xml.rels", _WORKBOOK_RELS.format(rels_xml="".join(rels_xml)))
        zf.writestr("xl/styles.xml", _STYLES)
        for i, sh in enumerate(sheets, start=1):
            zf.writestr(f"xl/worksheets/sheet{i}.xml", _sheet_xml(sh["rows"]))
