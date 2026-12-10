"""Generate the journal's editable manuscript, flat table and supplement from report.html."""
import shutil
import subprocess
from copy import deepcopy
from pathlib import Path

from docx import Document
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
from docx.shared import Cm, Inches, Pt, RGBColor
from lxml import etree, html
from openpyxl import Workbook
from openpyxl.styles import Alignment, Border, Font, Side
from openpyxl.utils import get_column_letter

ROOT = Path(__file__).resolve().parents[1]
JOURNAL = ROOT / "submission" / "jesee"
PREPRINT = ROOT / "submission" / "medrxiv"


def text(node):
    return " ".join(node.text_content().split())


def write_table(table):
    book = Workbook()
    sheet = book.active
    sheet.title = "Table 1"
    caption = text(table.xpath('./figure/figcaption')[0])
    title, notes = caption.split(". ", 1)
    sheet.append([title.replace("1:", "1.")])
    sheet.merge_cells("A1:D1")
    sheet["A1"].font = Font(name="Arial", size=13, bold=True)
    sheet.row_dimensions[1].height = 25
    for part in table.xpath('.//figure[table or div/table]'):
        sheet.append([])
        sheet.append([text(part.xpath('./figcaption')[0])])
        heading = sheet.max_row
        sheet.merge_cells(start_row=heading, start_column=1, end_row=heading, end_column=4)
        sheet.cell(heading, 1).font = Font(name="Arial", size=11, bold=True)
        for row in part.xpath('.//tr'):
            values = [text(c) for c in row.xpath('./th|./td')]
            sheet.append([int(v) if v.isdigit() else v for v in values])
            for c in sheet[sheet.max_row]:
                c.font = Font(name="Arial", size=11, bold=bool(row.xpath('./th')))
                c.alignment = Alignment(horizontal="left" if c.column == 1 else "center")
                if row.xpath('./th'):
                    c.border = Border(bottom=Side(style="thin", color="596D70"))
    sheet.append([])
    sheet.append([notes])
    i = sheet.max_row
    sheet.merge_cells(start_row=i, start_column=1, end_row=i, end_column=4)
    sheet.cell(i, 1).font = Font(name="Arial", size=10)
    sheet.cell(i, 1).alignment = Alignment(wrap_text=True, vertical="top")
    sheet.row_dimensions[i].height = 50
    for j, width in enumerate([36, 15, 15, 15], 1):
        sheet.column_dimensions[get_column_letter(j)].width = width
    sheet.sheet_view.showGridLines = False
    sheet.print_options.horizontalCentered = True
    sheet.sheet_properties.pageSetUpPr.fitToPage = True
    sheet.page_setup.fitToWidth = sheet.page_setup.fitToHeight = 1
    book.save(JOURNAL / "Table-1.xlsx")


def format_manuscript(path, title):
    doc = Document(path)
    doc.core_properties.title = title
    doc.core_properties.author = "Franziska Bruch, Johannes Zauner, Manuel Spitschan"
    for style in doc.styles:
        if style.type not in (1, 2):
            continue
        style.font.name = "Arial"
        style.font.color.rgb = RGBColor.from_string("000000")
        fonts = style.element.get_or_add_rPr().get_or_add_rFonts()
        for key in list(fonts.attrib):
            if "theme" in key.lower():
                del fonts.attrib[key]
        for attr in ("eastAsia", "cs"):
            fonts.set(qn("w:" + attr), "Arial")
    normal = doc.styles["Normal"]
    normal.font.size = Pt(11)
    normal.paragraph_format.line_spacing = 2
    normal.paragraph_format.space_after = Pt(5)
    for paragraph in doc.paragraphs:
        if paragraph.text in ("Abstract", "Figure legends"):
            paragraph.paragraph_format.page_break_before = True
        if paragraph.text == title:
            paragraph.style = "Title"
        if paragraph.style.name.startswith("Heading"):
            paragraph.paragraph_format.keep_with_next = True
        if paragraph.text and paragraph.style.name not in ("Title",) and not paragraph.style.name.startswith("Heading"):
            paragraph.paragraph_format.line_spacing = 2
    sec = doc.sections[0]
    sec.page_width, sec.page_height = Cm(21), Cm(29.7)
    sec.left_margin = sec.right_margin = sec.top_margin = sec.bottom_margin = Inches(1)
    line = OxmlElement("w:lnNumType")
    line.set(qn("w:countBy"), "1")
    line.set(qn("w:restart"), "continuous")
    sec._sectPr.insert_element_before(line, "w:pgNumType", "w:cols", "w:docGrid")
    footer = sec.footer.paragraphs[0]
    footer.alignment = WD_ALIGN_PARAGRAPH.CENTER
    footer._p.get_or_add_pPr().append(OxmlElement("w:suppressLineNumbers"))
    field = OxmlElement("w:fldSimple")
    field.set(qn("w:instr"), "PAGE")
    footer._p.append(field)
    doc.save(path)


def convert_html(body, target, options=()):
    source = html.tostring(body, encoding="utf-8", method="html")
    subprocess.run(["quarto", "pandoc", "-f", "html", *options, "-o", str(target)],
                   cwd=ROOT, input=source, check=True)


def main():
    JOURNAL.mkdir(parents=True, exist_ok=True)
    PREPRINT.mkdir(parents=True, exist_ok=True)
    body = html.parse(str(ROOT / "report.html")).xpath("//body")[0]
    title = text(body.xpath('./header/h1')[0])
    authors = body.xpath('./p')[0]
    byline = ", ".join(text(n) for n in authors.xpath("./strong"))
    table = body.get_element_by_id("tbl-feasibility")
    write_table(table)
    table.drop_tree()
    for node in body.xpath('.//details|.//style|.//script|.//p[img]'):
        node.drop_tree()
    captions = [n for n in body.xpath('.//p[strong]') if
                any(text(n).startswith(f"Figure {i}.") for i in (1, 2, 3))]
    assert len(captions) == 3
    for caption in captions:
        caption.getparent().remove(caption)
    for node in body.xpath('.//p[contains(., "(Figure 3)")]'):
        assert "(Figure 3)" in node.text
        node.text = node.text.replace("(Figure 3)", "(Supplementary Figure S1)")
    for ref in body.xpath('.//div[@role="listitem"]'):
        p = etree.Element("p", id=ref.get("id"))
        p.text = text(ref.xpath("./div")[0]) + " "
        entry = ref.xpath("./div")[1]
        span = etree.SubElement(p, "span")
        span.text = entry.text
        span.extend(list(entry))
        ref.getparent().replace(ref, p)
    # Keep numbered citations as text and retain working external hyperlinks.
    for link in body.xpath('.//a[starts-with(@href, "#")]'):
        link.drop_tag()
    funding = text(body.get_element_by_id("funding").xpath('./p')[0])
    body.insert(body.index(body.get_element_by_id("abstract")), html.fragment_fromstring("<p>" + funding + "</p>"))
    etree.SubElement(body, "h2").text = "Figure legends"
    body.extend(captions[:2])
    manuscript = JOURNAL / "Manuscript.docx"
    convert_html(body, manuscript)
    format_manuscript(manuscript, title)

    supplement = etree.Element("body")
    etree.SubElement(supplement, "h2").text = "Supplementary Information"
    etree.SubElement(supplement, "p").text = title
    etree.SubElement(supplement, "p").text = byline
    img = etree.SubElement(etree.SubElement(supplement, "p"), "img")
    img.set("src", "figures/rest-timing.png")
    img.set("width", "100%")
    caption = deepcopy(captions[2])
    caption[0].text = caption[0].text.replace("Figure 3.", "Supplementary Figure S1.")
    supplement.append(caption)
    convert_html(supplement, JOURNAL / "Supplementary-information.pdf",
                 ("--pdf-engine=xelatex", "-V", "mainfont=Arial", "-V", "geometry:margin=1in",
                  "-V", "papersize=a4", "-V", "fontsize=11pt"))
    shutil.copyfile(ROOT / "report.pdf", PREPRINT / "Manuscript.pdf")


if __name__ == "__main__":
    main()
