"""Bounded, read-only document projections for trusted synthetic/authorized files.
Not OCR, a layout renderer, a sandbox, or an assertion of completeness.
"""
import datetime
import hashlib
import io
import re
import zipfile
import xml.etree.ElementTree as ET
from importlib.metadata import version
from planning_rules import require

VERSION="1.0"
MAX=16*1024*1024
FORMATS={"md","txt","docx","xlsx","pdf"}
PACKAGES={"pdf":{"pypdf":"6.1.3"},"xlsx":{"openpyxl":"3.1.5"}}
W="{http://schemas.openxmlformats.org/wordprocessingml/2006/main}"


def sha(x):return hashlib.sha256(x).hexdigest()


def zip_guard(raw):
    with zipfile.ZipFile(io.BytesIO(raw)) as z:
        info=z.infolist()
        require(len(info)<=4096 and len({x.filename for x in info})==len(info),"zip member inventory")
        require(sum(x.file_size for x in info)<=64*1024*1024,"zip expanded size")
        require(all(not x.flag_bits&1 and x.file_size<=MAX for x in info),"encrypted or oversized zip member")
        require(not any("vbaproject" in x.filename.lower() for x in info),"macro package unsupported")


def extract(raw,fmt):
    require(isinstance(raw,bytes) and 0<len(raw)<=MAX and fmt in FORMATS,"document format/size")
    packages={name:version(name) for name in PACKAGES.get(fmt,{})}
    require(packages==PACKAGES.get(fmt,{}),"parser version mismatch")
    units=[];chunks=[];offset=0;warnings=set()
    def add(locator,text,kind="text",eligible=True):
        nonlocal offset
        require(isinstance(text,str),"text unit")
        if not text.strip():return
        b=text.encode("utf-8")
        require(len(units)<20000 and len(b)<=1024*1024 and offset+len(b)+1<=MAX,"projection size")
        units.append(dict(unit_id="U"+str(len(units)+1),locator=locator,kind=kind,
                          evidence_candidate=eligible,start=offset,end=offset+len(b),sha256=sha(b),text=text))
        chunks.append(b+b"\n");offset+=len(b)+1
    if fmt in ("md","txt"):
        for n,line in enumerate(raw.decode("utf-8").splitlines(),1):
            kind="heading" if fmt=="md" and re.match(r"^#{1,6}\s",line) else "text"
            add(dict(line=n),line,kind)
        warnings.add("LINE_TEXT_ONLY_NO_MARKDOWN_TABLE_OR_IMAGE_SEMANTICS")
    elif fmt=="pdf":
        from pypdf import PdfReader
        p=PdfReader(io.BytesIO(raw),strict=True)
        require(not p.is_encrypted,"encrypted PDF")
        require(len(p.pages)<=500,"PDF page limit")
        for n,page in enumerate(p.pages,1):
            t=page.extract_text() or ""
            if not t.strip():warnings.add("PAGE_WITHOUT_EXTRACTED_TEXT:"+str(n))
            add(dict(page=n),t)
        warnings.add("PDF_TEXT_LAYER_ONLY_LAYOUT_TABLES_IMAGES_AND_FORMS_NOT_VERIFIED")
    elif fmt=="docx":
        zip_guard(raw)
        with zipfile.ZipFile(io.BytesIO(raw)) as z:
            data=z.read("word/document.xml")
            require(b"<!DOCTYPE" not in data.upper() and b"<!ENTITY" not in data.upper(),"XML declaration unsupported")
            root=ET.fromstring(data)
        require(not any(root.iter(W+x) and next(root.iter(W+x),None) is not None
                        for x in ("ins","del","moveFrom","moveTo","altChunk","txbxContent","sdt")),
                "review complex Word content before extraction")
        body=root.find(W+"body");require(body is not None,"Word body missing")
        def paragraph(p,loc):
            parts=[]
            for node in p.iter():
                if node.tag==W+"t":parts.append(node.text or "")
                elif node.tag==W+"tab":parts.append("\t")
                elif node.tag in (W+"br",W+"cr"):parts.append("\n")
            style=p.find(W+"pPr/"+W+"pStyle")
            if style is not None:loc=dict(loc,style=style.get(W+"val",""))
            add(loc,"".join(parts),"paragraph")
        def walk(parent,prefix):
            pn=tn=0
            for child in parent:
                if child.tag==W+"p":
                    pn+=1;paragraph(child,dict(path=prefix+"/p"+str(pn)))
                elif child.tag==W+"tbl":
                    tn+=1
                    for ri,row in enumerate(child.findall(W+"tr"),1):
                        for ci,cell in enumerate(row.findall(W+"tc"),1):
                            walk(cell,prefix+"/table"+str(tn)+"/row"+str(ri)+"/cell"+str(ci))
        walk(body,"body")
        warnings.add("WORD_BODY_ONLY_PHYSICAL_CELLS_HEADERS_FOOTNOTES_IMAGES_FIELDS_LAYOUT_NOT_VERIFIED")
    else:
        zip_guard(raw)
        from openpyxl import load_workbook
        wb=load_workbook(io.BytesIO(raw),read_only=True,data_only=False,keep_links=False)
        try:
            require(len(wb.worksheets)<=100,"sheet limit")
            cells=0
            for ws in wb.worksheets:
                require((ws.max_row or 0)<=10000 and (ws.max_column or 0)<=256,"sheet dimension limit")
                ws.reset_dimensions()
                for ri,row in enumerate(ws.iter_rows(),1):
                    cells+=len(row)
                    require(ri<=10000 and len(row)<=256 and cells<=200000,"cell inventory limit")
                    for ci,c in enumerate(row,1):
                        if c.value is None:continue
                        kind="formula" if c.data_type=="f" else "error" if c.data_type=="e" else "cell"
                        eligible=kind=="cell"
                        if not eligible:warnings.add("FORMULA_OR_ERROR_NOT_FACT_EVIDENCE")
                        val=c.value
                        if isinstance(val,(datetime.date,datetime.time,datetime.datetime)):val=val.isoformat()
                        elif type(val) is bool:val="TRUE" if val else "FALSE"
                        elif not isinstance(val,str):val=str(val)
                        add(dict(sheet=ws.title,sheet_state=ws.sheet_state,cell=c.coordinate),val,kind,eligible)
        finally:wb.close()
        warnings.add("WORKBOOK_STORED_VALUES_ONLY_NO_FORMULA_EVALUATION_FORMATTED_DISPLAY_OR_MERGED_LAYOUT")
    projection=b"".join(chunks)
    if not units:warnings.add("NO_EXTRACTED_TEXT")
    return dict(version=VERSION,format=fmt,parser_versions=packages,original_sha256=sha(raw),
                projection_sha256=sha(projection),projection=projection,units=units,warnings=sorted(warnings),
                completeness_verified=False,scientific_review=False,execution_authorized=False,release=False)


def bind_span(index,start,end,excerpt_sha256):
    """Only one eligible structural unit; do not accept separator or formula."""
    b=index["projection"]
    require(type(start) is int and type(end) is int and 0<=start<end<=len(b),"span")
    require(sha(b)==index["projection_sha256"] and sha(b[start:end])==excerpt_sha256,"projection/span drift")
    matches=[u for u in index["units"] if u["start"]<=start<end<=u["end"]]
    require(len(matches)==1 and matches[0]["evidence_candidate"] is True,"span crosses unit or is not eligible")
    try:b[start:end].decode("utf-8")
    except UnicodeError:raise ValueError("invalid UTF-8 boundary") from None
    u=matches[0]
    return dict(unit_id=u["unit_id"],locator=u["locator"],unit_sha256=u["sha256"],original_sha256=index["original_sha256"],
                projection_sha256=index["projection_sha256"],start=start,end=end,excerpt_sha256=excerpt_sha256,
                parser_versions=index["parser_versions"],format=index["format"],extractor_version=index["version"])
