import io
import unittest
import zipfile
from document_projection import extract,bind_span,sha


def word(body):
    b=io.BytesIO()
    with zipfile.ZipFile(b,"w") as z:
        z.writestr("word/document.xml",'<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"><w:body>'+body+'</w:body></w:document>')
    return b.getvalue()


def workbook():
    from openpyxl import Workbook
    w=Workbook();s=w.active;s.title="Dictionary"
    s["A1"]="变量";s["B1"]="definition";s["A2"]="=1+1"
    s["B2"]=42
    hidden=w.create_sheet("Hidden");hidden.sheet_state="hidden";hidden["A1"]="note"
    b=io.BytesIO();w.save(b);w.close();return b.getvalue()


def pdf():
    from pypdf import PdfWriter
    from pypdf.generic import DictionaryObject,NameObject,DecodedStreamObject
    w=PdfWriter();p=w.add_blank_page(300,200)
    font=DictionaryObject({NameObject("/Type"):NameObject("/Font"),NameObject("/Subtype"):NameObject("/Type1"),NameObject("/BaseFont"):NameObject("/Helvetica")})
    p[NameObject("/Resources")]=DictionaryObject({NameObject("/Font"):DictionaryObject({NameObject("/F1"):w._add_object(font)})})
    stream=DecodedStreamObject();stream.set_data(b"BT /F1 12 Tf 10 100 Td (Synthetic reference) Tj ET")
    p[NameObject("/Contents")]=w._add_object(stream);w.add_blank_page(300,200)
    b=io.BytesIO();w.write(b);return b.getvalue()


class Projection(unittest.TestCase):
    def test_markdown_lines_and_utf8(self):
        d=extract("# Heading\n\n中文\n".encode(),"md")
        self.assertEqual([u["locator"]["line"] for u in d["units"]],[1,3])
        u=d["units"][1];self.assertEqual(bind_span(d,u["start"],u["end"],u["sha256"])["locator"],{"line":3})
    def test_text_stable(self):
        self.assertEqual(extract(b"a\nb","txt"),extract(b"a\nb","txt"))
    def test_docx_order_and_table(self):
        d=extract(word("<w:p><w:r><w:t>Title</w:t></w:r></w:p><w:tbl><w:tr><w:tc><w:p><w:r><w:t>Cell</w:t></w:r></w:p></w:tc></w:tr></w:tbl><w:p><w:r><w:t>End</w:t></w:r></w:p>"),"docx")
        self.assertEqual([u["text"] for u in d["units"]],["Title","Cell","End"])
        self.assertEqual(d["units"][1]["locator"]["path"],"body/table1/row1/cell1/p1")
    def test_docx_revision_blocked(self):
        with self.assertRaises(ValueError):extract(word("<w:p><w:ins><w:r><w:t>Inserted</w:t></w:r></w:ins></w:p>"),"docx")
    def test_xlsx_cells_and_hidden(self):
        d=extract(workbook(),"xlsx")
        self.assertIn("变量",[u["text"] for u in d["units"]])
        self.assertTrue(any(u["locator"]["sheet_state"]=="hidden" for u in d["units"]))
        u=next(u for u in d["units"] if u["locator"]["cell"]=="B2")
        self.assertEqual(u["text"],"42")
    def test_formula_not_eligible(self):
        d=extract(workbook(),"xlsx");u=next(u for u in d["units"] if u["kind"]=="formula")
        self.assertFalse(u["evidence_candidate"])
        with self.assertRaises(ValueError):bind_span(d,u["start"],u["end"],u["sha256"])
    def test_pdf_pages(self):
        d=extract(pdf(),"pdf")
        self.assertIn("Synthetic reference",d["units"][0]["text"])
        self.assertEqual(d["units"][0]["locator"],{"page":1})
        self.assertIn("PAGE_WITHOUT_EXTRACTED_TEXT:2",d["warnings"])
    def test_cross_unit_refused(self):
        d=extract(b"a\nb","txt")
        with self.assertRaises(ValueError):bind_span(d,0,3,sha(d["projection"][:3]))
    def test_hash_drift(self):
        d=extract(b"a","txt")
        with self.assertRaises(ValueError):bind_span(d,0,1,"a"*64)
        d["projection"]=b"b\n"
        with self.assertRaises(ValueError):bind_span(d,0,1,sha(b"b"))
    def test_no_silent_complete(self):
        d=extract(b"\n","txt")
        self.assertEqual(d["units"],[]);self.assertFalse(d["completeness_verified"])
        self.assertFalse(d["execution_authorized"]);self.assertFalse(d["release"])
    def test_bad_type(self):
        with self.assertRaises(ValueError):extract(b"some","csv")
    def test_original_hash(self):
        raw=word("<w:p><w:r><w:t>Fact</w:t></w:r></w:p>")
        d=extract(raw,"docx");u=d["units"][0]
        b=bind_span(d,u["start"],u["end"],u["sha256"])
        self.assertEqual(b["original_sha256"],sha(raw));self.assertEqual(b["projection_sha256"],d["projection_sha256"])


if __name__=="__main__":unittest.main(verbosity=2)
