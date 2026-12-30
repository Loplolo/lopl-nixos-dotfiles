#!/usr/bin/env python3
import calendar
import datetime
import hashlib
import io
import os
import re
import subprocess
import sys
import tempfile
import unicodedata
import urllib.parse
import uuid
import xml.etree.ElementTree as ET

from openpyxl import Workbook, load_workbook
from openpyxl.styles import Alignment, Border, Font, PatternFill, Side
from openpyxl.utils import get_column_letter
from openpyxl.utils.datetime import from_excel
from openpyxl.worksheet.datavalidation import DataValidation

FINANCE_ROOT = "/Finanze"
OUTDIR = os.environ.get("OPENCLAW_OUTPUT_DIR", "/var/lib/openclaw/output")
NC_BASE_URL = os.environ.get("NC_BASE_URL", "")
NC_USER = os.environ.get("NC_USER", "")
NC_APP_PASSWORD = os.environ.get("NC_APP_PASSWORD", "")

TX_SHEET = "Movimenti"
REC_SHEET = "Ricorrenze"
CAT_SHEET = "Categorie"
INFO_SHEET = "Istruzioni"
SUMMARY_SHEET = "Riepilogo"

TX_HEADERS = [
    "ID", "Data", "Tipo", "Categoria", "Descrizione", "Importo",
    "Conto", "Metodo", "Stato", "Ricorrenza", "Note", "Inserito",
]
REC_HEADERS = [
    "ID", "Attiva", "Tipo", "Categoria", "Descrizione", "Importo",
    "Frequenza", "Data inizio", "Data fine", "Conto", "Metodo",
    "Note", "Inserito",
]

INCOME_CATEGORIES = [
    "Stipendio", "Bonus", "Rimborso", "Interessi", "Investimenti",
    "Regalo", "Vendita", "Altro",
]
EXPENSE_CATEGORIES = [
    "Casa", "Affitto", "Mutuo", "Bollette", "Spesa", "Trasporti", "Auto",
    "Salute", "Farmacia", "Svago", "Ristoranti", "Abbonamenti",
    "Assicurazioni", "Tasse", "Istruzione", "Animali", "Viaggi", "Shopping",
    "Regalo", "Risparmio", "Altro",
]
FREQUENCIES = [
    "Mensile", "Bimestrale", "Trimestrale", "Semestrale", "Annuale",
    "Settimanale", "Giornaliera",
]
STATUSES = ["Pagato", "Previsto"]
METHODS = ["Bonifico", "Carta", "Contanti", "Addebito diretto", "Conto", "PayPal", "Altro"]
ACCOUNTS = ["Conto corrente", "Carta", "Contanti", "Risparmio", "Altro"]
TYPES = ["Entrata", "Uscita"]

FREQ_ALIASES = {
    "mensile": "Mensile",
    "bimestrale": "Bimestrale",
    "trimestrale": "Trimestrale",
    "semestrale": "Semestrale",
    "annuale": "Annuale",
    "settimanale": "Settimanale",
    "giornaliera": "Giornaliera",
}
FREQ_MONTHS = {
    "Mensile": 1,
    "Bimestrale": 2,
    "Trimestrale": 3,
    "Semestrale": 6,
    "Annuale": 12,
}
STATUS_ALIASES = {
    "pagato": "Pagato",
    "paid": "Pagato",
    "effettuato": "Pagato",
    "previsto": "Previsto",
    "programmato": "Previsto",
    "planned": "Previsto",
}
TYPE_ALIASES = {
    "entrata": "Entrata",
    "entrate": "Entrata",
    "income": "Entrata",
    "paycheck": "Entrata",
    "stipendio": "Entrata",
    "+": "Entrata",
    "uscita": "Uscita",
    "uscite": "Uscita",
    "spesa": "Uscita",
    "spese": "Uscita",
    "expense": "Uscita",
    "-": "Uscita",
}

THIN = Side(style="thin", color="D9E1F2")
BORDER = Border(left=THIN, right=THIN, top=THIN, bottom=THIN)
HEADER_FILL = PatternFill("solid", fgColor="1F4E78")
HEADER_FONT = Font(bold=True, color="FFFFFF")
SUM_FILL = PatternFill("solid", fgColor="DDEBF7")
MONEY_FORMAT = '#,##0.00 "€"'
DATE_FORMAT = "yyyy-mm-dd"


class FinanceError(Exception):
    pass


def clean_text(value):
    if value is None:
        return ""
    if isinstance(value, float) and value.is_integer():
        value = int(value)
    return re.sub(r"\s+", " ", str(value)).strip()


def normalize_text(value):
    text = clean_text(value).lower()
    text = unicodedata.normalize("NFKD", text)
    text = "".join(ch for ch in text if not unicodedata.combining(ch))
    return re.sub(r"\s+", " ", text).strip()


def norm_header(value):
    return normalize_text(value)


def line_field(value):
    return clean_text(value).replace("\t", " ")


def now_iso():
    return datetime.datetime.now(datetime.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def parse_year(value):
    text = clean_text(value)
    if not re.fullmatch(r"\d{4}", text):
        raise FinanceError("anno non valido: usa YYYY")
    year = int(text)
    if not 2000 <= year <= 2100:
        raise FinanceError("anno fuori intervallo (2000-2100): " + text)
    return year


def parse_date(value):
    if isinstance(value, datetime.datetime):
        return value.date()
    if isinstance(value, datetime.date):
        return value
    if isinstance(value, (int, float)) and value > 0:
        try:
            converted = from_excel(value)
            if isinstance(converted, datetime.datetime):
                return converted.date()
            if isinstance(converted, datetime.date):
                return converted
        except Exception:
            pass
    text = clean_text(value)
    if not text:
        raise FinanceError("data mancante")
    for fmt in ("%Y-%m-%d", "%Y/%m/%d", "%d/%m/%Y", "%d-%m-%Y", "%d.%m.%Y"):
        try:
            return datetime.datetime.strptime(text, fmt).date()
        except ValueError:
            continue
    raise FinanceError("data non valida: " + text)


def parse_amount(value):
    if isinstance(value, bool):
        raise FinanceError("importo non valido")
    if isinstance(value, (int, float)):
        amount = abs(float(value))
        if amount == 0:
            raise FinanceError("importo deve essere maggiore di zero")
        return round(amount, 2)
    text = clean_text(value).replace("€", "").replace(" ", "")
    if not text:
        raise FinanceError("importo mancante")
    if "," in text and "." in text:
        if text.rfind(",") > text.rfind("."):
            text = text.replace(".", "").replace(",", ".")
        else:
            text = text.replace(",", "")
    elif "," in text:
        text = text.replace(",", ".")
    try:
        amount = abs(float(text))
    except ValueError:
        raise FinanceError("importo non valido: " + clean_text(value))
    if amount == 0:
        raise FinanceError("importo deve essere maggiore di zero")
    return round(amount, 2)


def parse_type(value, default=None):
    key = normalize_text(value)
    if not key and default:
        return default
    if key not in TYPE_ALIASES:
        raise FinanceError("tipo non valido: usa Entrata o Uscita (ricevuto: " + clean_text(value) + ")")
    return TYPE_ALIASES[key]


def parse_status(value, default="Pagato"):
    key = normalize_text(value)
    if not key:
        return default
    if key in STATUS_ALIASES:
        return STATUS_ALIASES[key]
    return clean_text(value)


def parse_frequency(value):
    key = normalize_text(value)
    if key not in FREQ_ALIASES:
        raise FinanceError(
            "frequenza non valida (ammesse: " + ", ".join(FREQUENCIES) + "): " + clean_text(value)
        )
    return FREQ_ALIASES[key]


def parse_bool(value, default=True):
    if isinstance(value, bool):
        return value
    key = normalize_text(value)
    if not key:
        return default
    if key in ("si", "yes", "y", "true", "1", "x", "attiva", "attivo"):
        return True
    if key in ("no", "n", "false", "0", "inattiva", "inattivo"):
        return False
    return default


def title_status(value):
    return parse_status(value, "Pagato")


def month_bounds(year, month):
    start = datetime.date(year, month, 1)
    if month == 12:
        end = datetime.date(year + 1, 1, 1)
    else:
        end = datetime.date(year, month + 1, 1)
    return start, end


def parse_period(month_text=None, year_text=None):
    if month_text is not None:
        m = clean_text(month_text)
        if re.fullmatch(r"\d{4}-\d{2}", m):
            year = int(m[:4])
            month = int(m[5:7])
        elif re.fullmatch(r"\d{1,2}", m):
            if not year_text:
                raise FinanceError("--month MM richiede --year YYYY")
            year = parse_year(year_text)
            month = int(m)
        else:
            raise FinanceError("--month non valido: usa YYYY-MM")
        if not 1 <= month <= 12:
            raise FinanceError("mese non valido: " + str(month))
        return year, month
    year = parse_year(year_text) if year_text is not None else datetime.date.today().year
    return year, None


def add_months(day, months):
    total = day.year * 12 + (day.month - 1) + months
    year = total // 12
    month = total % 12 + 1
    last = calendar.monthrange(year, month)[1]
    return datetime.date(year, month, min(day.day, last))


def occurrence_nth(rec, n):
    freq = rec["frequency"]
    if freq in FREQ_MONTHS:
        return add_months(rec["start"], FREQ_MONTHS[freq] * n)
    if freq == "Settimanale":
        return rec["start"] + datetime.timedelta(days=7 * n)
    return rec["start"] + datetime.timedelta(days=n)


def occurrences_between(rec, start, end):
    if not rec.get("active", True):
        return []
    rec_end = rec.get("end")
    if rec_end is not None and rec_end < start:
        return []
    limit = end
    if rec_end is not None and rec_end < limit:
        limit = rec_end
    if rec["start"] > limit:
        return []
    results = []
    n = 0
    while n < 20000:
        occ = occurrence_nth(rec, n)
        if occ > limit:
            break
        if occ >= start and occ >= rec["start"]:
            results.append(occ)
        n += 1
    return results


def map_path(year):
    return f"{FINANCE_ROOT}/{year}.xlsx"


def nc_norm(path):
    parts = []
    for part in str(path).split("/"):
        if part in ("", "."):
            continue
        if part == "..":
            if parts:
                parts.pop()
            continue
        parts.append(part)
    return "/" + "/".join(parts)


def auth_config():
    user = NC_USER.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "")
    password = NC_APP_PASSWORD.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "")
    return f'user = "{user}:{password}"\n'.encode()


def dav_url(path):
    base = NC_BASE_URL.rstrip("/")
    root = f"{base}/remote.php/dav/files/{urllib.parse.quote(NC_USER, safe='')}"
    p = nc_norm(path)
    if p == "/":
        return root + "/"
    return root + urllib.parse.quote(p, safe="/")


def nc_call(method, path, body=None, headers=None, timeout=60):
    if not (NC_BASE_URL and NC_USER and NC_APP_PASSWORD):
        raise FinanceError("configurazione Nextcloud mancante")
    with tempfile.TemporaryDirectory(prefix="homelab-finance-") as tmp:
        hdr_path = os.path.join(tmp, "headers")
        out_path = os.path.join(tmp, "body")
        body_path = os.path.join(tmp, "request")
        args = [
            "curl", "-sS", "--max-time", str(timeout), "-K", "-",
            "-X", method, "-D", hdr_path, "-o", out_path, "-w", "%{http_code}",
        ]
        for header in headers or []:
            args.extend(["-H", header])
        if body is not None:
            data = body.encode("utf-8") if isinstance(body, str) else body
            with open(body_path, "wb") as handle:
                handle.write(data)
            args.extend(["--data-binary", "@" + body_path])
        args.append(dav_url(path))
        result = subprocess.run(args, input=auth_config(), stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        if result.returncode != 0:
            message = result.stderr.decode("utf-8", "replace").strip()
            raise FinanceError("Nextcloud non raggiungibile" + (": " + message if message else ""))
        try:
            code = int(result.stdout.decode("utf-8", "replace").strip() or "0")
        except ValueError:
            code = 0
        payload = b""
        if os.path.exists(out_path):
            with open(out_path, "rb") as handle:
                payload = handle.read()
        response_headers = {}
        if os.path.exists(hdr_path):
            with open(hdr_path, "rb") as handle:
                raw_headers = handle.read().decode("iso-8859-1", "replace")
            for line in raw_headers.splitlines():
                if ":" in line:
                    key, value = line.split(":", 1)
                    response_headers[key.strip().lower()] = value.strip()
        return code, payload, response_headers


def ensure_dirs(path):
    parts = [part for part in nc_norm(path).split("/") if part]
    current = ""
    for part in parts:
        current += "/" + part
        code, _, _ = nc_call("MKCOL", current)
        if code not in (200, 201, 204, 405):
            raise FinanceError(f"creazione cartella fallita (HTTP {code}): {current}")


def nc_get(path):
    code, payload, headers = nc_call("GET", path)
    if code == 404:
        return None, None
    if code not in (200, 203):
        raise FinanceError(f"lettura Nextcloud fallita (HTTP {code}): {path}")
    return payload, headers.get("etag")


def nc_put(path, payload, if_match=None):
    ensure_dirs(nc_norm(path).rsplit("/", 1)[0] or "/")
    headers = []
    if if_match:
        headers.append("If-Match: " + if_match)
    code, _, _ = nc_call("PUT", path, body=payload, headers=headers)
    if code == 412:
        raise FinanceError("file modificato nel frattempo (ETag cambiato): riprova")
    if code not in (200, 201, 204):
        raise FinanceError(f"scrittura Nextcloud fallita (HTTP {code}): {path}")


def nc_delete(path):
    code, _, _ = nc_call("DELETE", path)
    if code not in (200, 202, 204, 207):
        raise FinanceError(f"eliminazione Nextcloud fallita (HTTP {code}): {path}")


def list_year_files():
    body = (
        '<?xml version="1.0"?>'
        '<d:propfind xmlns:d="DAV:"><d:prop><d:resourcetype/></d:prop></d:propfind>'
    )
    code, payload, _ = nc_call(
        "PROPFIND", FINANCE_ROOT, body=body,
        headers=["Depth: 1", "Content-Type: application/xml"],
    )
    if code == 404:
        return []
    if code not in (200, 207):
        raise FinanceError(f"lettura cartella Nextcloud fallita (HTTP {code}): {FINANCE_ROOT}")
    try:
        root = ET.fromstring(payload)
    except ET.ParseError:
        raise FinanceError("risposta PROPFIND Nextcloud non valida")
    ns = {"d": "DAV:"}
    years = []
    for response in root.findall("d:response", ns):
        href = response.findtext("d:href", default="", namespaces=ns)
        path = urllib.parse.unquote(href).rstrip("/")
        name = path.rsplit("/", 1)[-1]
        is_dir = response.find(".//d:resourcetype/d:collection", ns) is not None
        if is_dir:
            continue
        match = re.fullmatch(r"(\d{4})\.xlsx", name)
        if match and "/Finanze/" in path:
            year = int(match.group(1))
            if year not in years:
                years.append(year)
    return sorted(years)


def unique_preserve(values):
    seen = set()
    result = []
    for value in values:
        if value not in seen:
            seen.add(value)
            result.append(value)
    return result


def style_header(ws, headers, widths):
    for index, header in enumerate(headers, start=1):
        cell = ws.cell(row=1, column=index, value=header)
        cell.font = HEADER_FONT
        cell.fill = HEADER_FILL
        cell.alignment = Alignment(horizontal="center", vertical="center")
        cell.border = BORDER
        if index <= len(widths):
            ws.column_dimensions[get_column_letter(index)].width = widths[index - 1]
    ws.freeze_panes = "A2"
    ws.row_dimensions[1].height = 22


def add_list_validation(ws, cell_range, formula):
    dv = DataValidation(type="list", formula1=formula, allow_blank=True, showErrorMessage=False)
    ws.add_data_validation(dv)
    dv.add(cell_range)


def add_sheet_validations(wb):
    if TX_SHEET in wb.sheetnames:
        ws = wb[TX_SHEET]
        add_list_validation(ws, "C2:C5000", "Categorie!$H$2:$H$3")
        add_list_validation(ws, "D2:D5000", "Categorie!$G$2:$G$60")
        add_list_validation(ws, "H2:H5000", "Categorie!$E$2:$E$12")
        add_list_validation(ws, "I2:I5000", "Categorie!$D$2:$D$3")
    if REC_SHEET in wb.sheetnames:
        ws = wb[REC_SHEET]
        add_list_validation(ws, "B2:B2000", '"Sì,No"')
        add_list_validation(ws, "C2:C2000", "Categorie!$H$2:$H$3")
        add_list_validation(ws, "D2:D2000", "Categorie!$G$2:$G$60")
        add_list_validation(ws, "G2:G2000", "Categorie!$C$2:$C$8")
        add_list_validation(ws, "K2:K2000", "Categorie!$E$2:$E$12")


def build_categories_sheet(ws):
    all_categories = unique_preserve(INCOME_CATEGORIES + EXPENSE_CATEGORIES)
    columns = [
        ("Categorie entrate", INCOME_CATEGORIES, 22),
        ("Categorie uscite", EXPENSE_CATEGORIES, 22),
        ("Frequenze", FREQUENCIES, 18),
        ("Stati", STATUSES, 14),
        ("Metodi", METHODS, 22),
        ("Conti", ACCOUNTS, 18),
        ("Tutte le categorie", all_categories, 22),
        ("Tipi", TYPES, 12),
    ]
    for index, (header, values, width) in enumerate(columns, start=1):
        cell = ws.cell(row=1, column=index, value=header)
        cell.font = HEADER_FONT
        cell.fill = HEADER_FILL
        cell.alignment = Alignment(horizontal="center")
        cell.border = BORDER
        ws.column_dimensions[get_column_letter(index)].width = width
        for row_idx, value in enumerate(values, start=2):
            ws.cell(row=row_idx, column=index, value=value).border = BORDER
    ws.freeze_panes = "A2"


def build_info_sheet(ws, year):
    rows = [
        ("Finanze " + str(year), ""),
        ("", ""),
        ("Come inserire dati manualmente", ""),
        ("Foglio Movimenti", "Aggiungi righe sotto la riga 1. Colonne obbligatorie: Data, Tipo, Descrizione, Importo."),
        ("Tipo", "Entrata oppure Uscita. Importo sempre positivo."),
        ("Stato", "Pagato (default se vuoto) oppure Previsto per pagamenti futuri."),
        ("ID", "Puoi lasciarlo vuoto: l'agente lo assegna al prossimo salvataggio."),
        ("Foglio Ricorrenze", "Aggiungi abbonamenti, stipendi, bollette ricorrenti. Data inizio = prima occorrenza."),
        ("Attiva", "Sì oppure No. Frequenze: " + ", ".join(FREQUENCIES) + "."),
        ("Data fine", "Opzionale, inclusa."),
        ("", ""),
        ("Comandi agente", "homelab-finance list | summary | transactions | add | edit | remove | recurring | apply | upcoming | export"),
        ("Esempi", "homelab-finance expense 12.50 \"Pranzo\" --category Ristoranti"),
        ("", "homelab-finance income 2500 \"Stipendio\" --category Stipendio --date 2026-12-28"),
        ("", "homelab-finance recurring list"),
        ("", "homelab-finance apply --month 2026-12"),
        ("", "homelab-finance upcoming --days 30"),
        ("", ""),
        ("Note", "Non rinominare i fogli o le colonne. Puoi aggiungere colonne extra, righe e categorie personalizzate."),
    ]
    ws.column_dimensions["A"].width = 26
    ws.column_dimensions["B"].width = 100
    for row_idx, (left, right) in enumerate(rows, start=1):
        a = ws.cell(row=row_idx, column=1, value=left)
        b = ws.cell(row=row_idx, column=2, value=right)
        if row_idx in (1, 3, 12):
            a.font = Font(bold=True, color="1F4E78" if row_idx == 1 else "000000")
        b.alignment = Alignment(wrap_text=True, vertical="top")
        a.alignment = Alignment(vertical="top")
    ws.sheet_view.showGridLines = False


def build_summary_sheet(ws, year):
    ws.sheet_view.showGridLines = False
    ws.merge_cells("A1:F1")
    title = ws["A1"]
    title.value = f"Riepilogo {year}"
    title.font = Font(bold=True, size=14, color="FFFFFF")
    title.fill = HEADER_FILL
    title.alignment = Alignment(horizontal="center")
    headers = [
        "Mese", "Entrate pagate", "Uscite pagate", "Saldo pagato",
        "Entrate previste", "Uscite previste",
    ]
    for idx, header in enumerate(headers, start=1):
        cell = ws.cell(row=3, column=idx, value=header)
        cell.font = HEADER_FONT
        cell.fill = HEADER_FILL
        cell.alignment = Alignment(horizontal="center")
        cell.border = BORDER
        ws.column_dimensions[get_column_letter(idx)].width = 18
    months = [
        "Gennaio", "Febbraio", "Marzo", "Aprile", "Maggio", "Giugno",
        "Luglio", "Agosto", "Settembre", "Ottobre", "Novembre", "Dicembre",
    ]
    for month in range(1, 13):
        row = 3 + month
        ws.cell(row=row, column=1, value=months[month - 1]).border = BORDER
        start = f"DATE({year},{month},1)"
        if month == 12:
            end = f"DATE({year + 1},1,1)"
        else:
            end = f"DATE({year},{month + 1},1)"
        base = f'Movimenti!$B:$B,">="&{start},Movimenti!$B:$B,"<"&{end}'
        type_inc = f'{base},Movimenti!$C:$C,"Entrata"'
        type_out = f'{base},Movimenti!$C:$C,"Uscita"'
        paid_inc = f"SUMIFS(Movimenti!$F:$F,{type_inc})-SUMIFS(Movimenti!$F:$F,{type_inc},Movimenti!$I:$I,\"Previsto\")"
        paid_out = f"SUMIFS(Movimenti!$F:$F,{type_out})-SUMIFS(Movimenti!$F:$F,{type_out},Movimenti!$I:$I,\"Previsto\")"
        prev_inc = f'SUMIFS(Movimenti!$F:$F,{type_inc},Movimenti!$I:$I,"Previsto")'
        prev_out = f'SUMIFS(Movimenti!$F:$F,{type_out},Movimenti!$I:$I,"Previsto")'
        ws.cell(row=row, column=2, value="=" + paid_inc)
        ws.cell(row=row, column=3, value="=" + paid_out)
        ws.cell(row=row, column=4, value=f"=B{row}-C{row}")
        ws.cell(row=row, column=5, value="=" + prev_inc)
        ws.cell(row=row, column=6, value="=" + prev_out)
        for col in range(1, 7):
            cell = ws.cell(row=row, column=col)
            cell.border = BORDER
            if col > 1:
                cell.number_format = MONEY_FORMAT
    total_row = 16
    ws.cell(row=total_row, column=1, value="Totale")
    for col in range(1, 7):
        cell = ws.cell(row=total_row, column=col)
        cell.font = Font(bold=True)
        cell.fill = SUM_FILL
        cell.border = BORDER
        if col > 1:
            letter = get_column_letter(col)
            cell.value = f"=SUM({letter}4:{letter}15)"
            cell.number_format = MONEY_FORMAT
    ws.cell(row=18, column=1, value="Nota: sono conteggiati come pagati tutti i movimenti con Stato diverso da Previsto.")
    ws.cell(row=18, column=1).font = Font(italic=True, color="666666")
    ws.freeze_panes = "A4"


def add_headers_and_format(ws, headers, widths, sheet_kind):
    if sheet_kind == "tx":
        style_header(ws, headers, widths)
        ws.auto_filter.ref = "A1:L1"
    elif sheet_kind == "rec":
        style_header(ws, headers, widths)
        ws.auto_filter.ref = "A1:M1"


def ensure_headers(ws, headers, widths, sheet_kind):
    existing = {}
    max_col = 0
    for col in range(1, ws.max_column + 1):
        value = ws.cell(row=1, column=col).value
        if value is None:
            continue
        key = norm_header(value)
        if key and key not in existing:
            existing[key] = col
        max_col = col
    if not existing:
        add_headers_and_format(ws, headers, widths, sheet_kind)
        return {norm_header(h): i for i, h in enumerate(headers, start=1)}
    for header in headers:
        key = norm_header(header)
        if key in existing:
            continue
        max_col += 1
        cell = ws.cell(row=1, column=max_col, value=header)
        cell.font = HEADER_FONT
        cell.fill = HEADER_FILL
        cell.alignment = Alignment(horizontal="center")
        cell.border = BORDER
        existing[key] = max_col
    if max_col <= len(widths) and sheet_kind in ("tx", "rec"):
        for idx, width in enumerate(widths, start=1):
            letter = get_column_letter(idx)
            if ws.column_dimensions[letter].width in (None, 0, 13):
                ws.column_dimensions[letter].width = width
    return existing


def build_finance_workbook(year):
    wb = Workbook()
    wb.remove(wb.active)
    tx = wb.create_sheet(TX_SHEET)
    rec = wb.create_sheet(REC_SHEET)
    cat = wb.create_sheet(CAT_SHEET)
    summary = wb.create_sheet(SUMMARY_SHEET)
    info = wb.create_sheet(INFO_SHEET)
    ensure_headers(
        tx, TX_HEADERS,
        [14, 12, 10, 18, 38, 13, 18, 18, 11, 14, 36, 21], "tx",
    )
    ensure_headers(
        rec, REC_HEADERS,
        [14, 9, 10, 18, 38, 13, 14, 13, 13, 18, 18, 36, 21], "rec",
    )
    build_categories_sheet(cat)
    build_summary_sheet(summary, year)
    build_info_sheet(info, year)
    add_sheet_validations(wb)
    wb.properties.title = f"Finanze {year}"
    wb.properties.creator = "homelab-finance"
    return wb


def ensure_workbook_sheets(wb, year):
    widths_tx = [14, 12, 10, 18, 38, 13, 18, 18, 11, 14, 36, 21]
    widths_rec = [14, 9, 10, 18, 38, 13, 14, 13, 13, 18, 18, 36, 21]
    if TX_SHEET not in wb.sheetnames:
        ws = wb.create_sheet(TX_SHEET)
        ensure_headers(ws, TX_HEADERS, widths_tx, "tx")
    else:
        ensure_headers(wb[TX_SHEET], TX_HEADERS, widths_tx, "tx")
    if REC_SHEET not in wb.sheetnames:
        ws = wb.create_sheet(REC_SHEET)
        ensure_headers(ws, REC_HEADERS, widths_rec, "rec")
    else:
        ensure_headers(wb[REC_SHEET], REC_HEADERS, widths_rec, "rec")
    if CAT_SHEET not in wb.sheetnames:
        build_categories_sheet(wb.create_sheet(CAT_SHEET))
    if SUMMARY_SHEET not in wb.sheetnames:
        build_summary_sheet(wb.create_sheet(SUMMARY_SHEET), year)
    if INFO_SHEET not in wb.sheetnames:
        build_info_sheet(wb.create_sheet(INFO_SHEET), year)


class Book:
    def __init__(self, year, wb, etag, created=False):
        self.year = year
        self.wb = wb
        self.etag = etag
        self.created = created


def header_columns(ws):
    result = {}
    for col in range(1, ws.max_column + 1):
        value = ws.cell(row=1, column=col).value
        if value is not None:
            key = norm_header(value)
            if key and key not in result:
                result[key] = col
    return result


def col_of(cols, header):
    key = norm_header(header)
    if key not in cols:
        raise FinanceError("colonna mancante nel foglio: " + header)
    return cols[key]


def synth_id(prefix, row_idx, parts):
    seed = str(row_idx) + "|" + "|".join(clean_text(part) for part in parts)
    return prefix + "-" + hashlib.sha1(seed.encode("utf-8")).hexdigest()[:8]


def new_id(prefix, used):
    while True:
        candidate = prefix + "-" + uuid.uuid4().hex[:8]
        if candidate not in used:
            used.add(candidate)
            return candidate


def pick(raw, cols, header):
    return raw.get(col_of(cols, header))


def parse_transactions_sheet(ws, warnings=None):
    if warnings is None:
        warnings = []
    cols = header_columns(ws)
    for header in ("ID", "Data", "Tipo", "Categoria", "Descrizione", "Importo", "Conto", "Metodo", "Stato", "Ricorrenza", "Note", "Inserito"):
        col_of(cols, header)
    transactions = []
    used = set()
    for row_idx in range(2, ws.max_row + 1):
        raw = {}
        for header in TX_HEADERS:
            raw[header] = ws.cell(row=row_idx, column=col_of(cols, header)).value
        meaningful = any(
            clean_text(raw[h])
            for h in ("ID", "Data", "Tipo", "Categoria", "Descrizione", "Importo", "Conto", "Metodo", "Stato", "Ricorrenza", "Note")
        )
        if not meaningful:
            continue
        try:
            tx_date = parse_date(raw["Data"])
            tx_type = parse_type(raw["Tipo"])
            amount = parse_amount(raw["Importo"])
        except FinanceError as exc:
            warnings.append(f"Movimenti riga {row_idx}: {exc}")
            continue
        stored_id = clean_text(raw["ID"])
        if stored_id:
            tx_id = stored_id
        else:
            tx_id = synth_id("m", row_idx, [tx_date.isoformat(), tx_type, raw["Descrizione"], raw["Importo"], raw["Ricorrenza"]])
        if tx_id in used:
            suffix = 2
            base = tx_id
            while f"{base}-{suffix}" in used:
                suffix += 1
            tx_id = f"{base}-{suffix}"
        used.add(tx_id)
        inserted = raw["Inserito"]
        if isinstance(inserted, (datetime.datetime, datetime.date)):
            inserted = inserted.isoformat()
        transactions.append({
            "id": tx_id,
            "stored_id": stored_id,
            "row": row_idx,
            "date": tx_date,
            "type": tx_type,
            "category": clean_text(raw["Categoria"]),
            "description": clean_text(raw["Descrizione"]),
            "amount": amount,
            "account": clean_text(raw["Conto"]),
            "method": clean_text(raw["Metodo"]),
            "status": parse_status(raw["Stato"], "Pagato"),
            "recurrence": clean_text(raw["Ricorrenza"]),
            "note": clean_text(raw["Note"]),
            "inserted": clean_text(inserted),
        })
    return transactions


def parse_recurrences_sheet(ws, warnings=None):
    if warnings is None:
        warnings = []
    cols = header_columns(ws)
    for header in REC_HEADERS:
        col_of(cols, header)
    recurrences = []
    used = set()
    for row_idx in range(2, ws.max_row + 1):
        raw = {}
        for header in REC_HEADERS:
            raw[header] = ws.cell(row=row_idx, column=col_of(cols, header)).value
        meaningful = any(
            clean_text(raw[h])
            for h in ("ID", "Tipo", "Categoria", "Descrizione", "Importo", "Frequenza", "Data inizio", "Data fine", "Conto", "Metodo", "Note")
        )
        if not meaningful:
            continue
        try:
            rec_type = parse_type(raw["Tipo"])
            amount = parse_amount(raw["Importo"])
            frequency = parse_frequency(raw["Frequenza"])
            start = parse_date(raw["Data inizio"])
            end_raw = raw["Data fine"]
            end = parse_date(end_raw) if clean_text(end_raw) else None
        except FinanceError as exc:
            warnings.append(f"Ricorrenze riga {row_idx}: {exc}")
            continue
        if end is not None and end < start:
            warnings.append(f"Ricorrenze riga {row_idx}: Data fine precedente a Data inizio")
            continue
        stored_id = clean_text(raw["ID"])
        if stored_id:
            rec_id = stored_id
        else:
            rec_id = synth_id("r", row_idx, [rec_type, raw["Descrizione"], raw["Importo"], frequency, start.isoformat()])
        if rec_id in used:
            suffix = 2
            base = rec_id
            while f"{base}-{suffix}" in used:
                suffix += 1
            rec_id = f"{base}-{suffix}"
        used.add(rec_id)
        inserted = raw["Inserito"]
        if isinstance(inserted, (datetime.datetime, datetime.date)):
            inserted = inserted.isoformat()
        recurrences.append({
            "id": rec_id,
            "stored_id": stored_id,
            "row": row_idx,
            "active": parse_bool(raw["Attiva"], True),
            "type": rec_type,
            "category": clean_text(raw["Categoria"]),
            "description": clean_text(raw["Descrizione"]),
            "amount": amount,
            "frequency": frequency,
            "start": start,
            "end": end,
            "account": clean_text(raw["Conto"]),
            "method": clean_text(raw["Metodo"]),
            "note": clean_text(raw["Note"]),
            "inserted": clean_text(inserted),
        })
    return recurrences


def write_tx_values(ws, row_idx, cols, tx):
    values = {
        "ID": tx["id"],
        "Data": tx["date"],
        "Tipo": tx["type"],
        "Categoria": tx["category"],
        "Descrizione": tx["description"],
        "Importo": float(tx["amount"]),
        "Conto": tx["account"],
        "Metodo": tx["method"],
        "Stato": tx["status"],
        "Ricorrenza": tx["recurrence"],
        "Note": tx["note"],
        "Inserito": tx["inserted"] or now_iso(),
    }
    for header, value in values.items():
        cell = ws.cell(row=row_idx, column=col_of(cols, header), value=value)
        cell.border = BORDER
        if header == "Data":
            cell.number_format = DATE_FORMAT
        elif header == "Importo":
            cell.number_format = MONEY_FORMAT


def write_rec_values(ws, row_idx, cols, rec):
    values = {
        "ID": rec["id"],
        "Attiva": "Sì" if rec.get("active", True) else "No",
        "Tipo": rec["type"],
        "Categoria": rec["category"],
        "Descrizione": rec["description"],
        "Importo": float(rec["amount"]),
        "Frequenza": rec["frequency"],
        "Data inizio": rec["start"],
        "Data fine": rec.get("end"),
        "Conto": rec["account"],
        "Metodo": rec["method"],
        "Note": rec["note"],
        "Inserito": rec["inserted"] or now_iso(),
    }
    for header, value in values.items():
        cell = ws.cell(row=row_idx, column=col_of(cols, header), value=value)
        cell.border = BORDER
        if header in ("Data inizio", "Data fine"):
            cell.number_format = DATE_FORMAT
        elif header == "Importo":
            cell.number_format = MONEY_FORMAT


def append_transaction(ws, tx):
    cols = header_columns(ws)
    row_idx = max(ws.max_row, 1) + 1
    write_tx_values(ws, row_idx, cols, tx)
    return row_idx


def append_recurrence(ws, rec):
    cols = header_columns(ws)
    row_idx = max(ws.max_row, 1) + 1
    write_rec_values(ws, row_idx, cols, rec)
    return row_idx


def fill_missing_ids(wb):
    warnings = []
    tx_ws = wb[TX_SHEET]
    tx_cols = header_columns(tx_ws)
    for tx in parse_transactions_sheet(tx_ws, warnings):
        if not tx["stored_id"]:
            tx_ws.cell(row=tx["row"], column=col_of(tx_cols, "ID"), value=tx["id"])
    rec_ws = wb[REC_SHEET]
    rec_cols = header_columns(rec_ws)
    for rec in parse_recurrences_sheet(rec_ws, warnings):
        if not rec["stored_id"]:
            rec_ws.cell(row=rec["row"], column=col_of(rec_cols, "ID"), value=rec["id"])


def update_filters(wb):
    for sheet_name, last_col in ((TX_SHEET, "L"), (REC_SHEET, "M")):
        if sheet_name in wb.sheetnames:
            ws = wb[sheet_name]
            if ws.auto_filter and ws.auto_filter.ref:
                ws.auto_filter.ref = f"A1:{last_col}{max(ws.max_row, 1)}"


def save_book(book):
    fill_missing_ids(book.wb)
    update_filters(book.wb)
    buffer = io.BytesIO()
    book.wb.save(buffer)
    nc_put(map_path(book.year), buffer.getvalue(), if_match=book.etag)
    book.etag = None


def rollover_recurrences(wb, year):
    files = [item for item in list_year_files() if item < year]
    if not files:
        return
    previous_year = max(files)
    payload, _ = nc_get(map_path(previous_year))
    if payload is None:
        return
    try:
        previous_wb = load_workbook(io.BytesIO(payload))
        if REC_SHEET not in previous_wb.sheetnames:
            return
        previous_ws = previous_wb[REC_SHEET]
        ensure_headers(
            previous_ws, REC_HEADERS,
            [14, 9, 10, 18, 38, 13, 14, 13, 13, 18, 18, 36, 21], "rec",
        )
        previous_recs = parse_recurrences_sheet(previous_ws)
    except Exception:
        return
    rec_ws = wb[REC_SHEET]
    for rec in previous_recs:
        copy = dict(rec)
        copy.pop("row", None)
        copy.pop("stored_id", None)
        if not copy.get("inserted"):
            copy["inserted"] = now_iso()
        append_recurrence(rec_ws, copy)


def load_book(year, create=False):
    payload, etag = nc_get(map_path(year))
    if payload is None:
        if not create:
            return None
        wb = build_finance_workbook(year)
        rollover_recurrences(wb, year)
        return Book(year, wb, None, created=True)
    try:
        wb = load_workbook(io.BytesIO(payload))
    except Exception as exc:
        raise FinanceError(f"file Excel non valido per l'anno {year}: {exc}")
    ensure_workbook_sheets(wb, year)
    return Book(year, wb, etag, created=False)


def parse_cli(args, value_opts=(), flag_opts=()):
    value_opts = set(value_opts)
    flag_opts = set(flag_opts)
    positional = []
    opts = {}
    index = 0
    while index < len(args):
        arg = args[index]
        if arg == "--":
            positional.extend(args[index + 1:])
            break
        if arg.startswith("--") and len(arg) > 2:
            body = arg[2:]
            if "=" in body:
                key, value = body.split("=", 1)
                key = key.replace("-", "_")
                if key in flag_opts:
                    raise FinanceError("opzione senza valore: --" + key)
                if key not in value_opts:
                    raise FinanceError("opzione sconosciuta: --" + key)
                opts[key] = value
            else:
                key = body.replace("-", "_")
                if key in flag_opts:
                    opts[key] = True
                elif key in value_opts:
                    if index + 1 >= len(args):
                        raise FinanceError("valore mancante per --" + key)
                    index += 1
                    opts[key] = args[index]
                else:
                    raise FinanceError("opzione sconosciuta: --" + key)
        else:
            positional.append(arg)
        index += 1
    return positional, opts


def fmt_money(value):
    return f"{round(float(value), 2):.2f}"


def is_planned(tx):
    return normalize_text(tx.get("status")) == "previsto"


def tx_line(year, tx):
    fields = [
        year,
        tx["id"],
        tx["date"].isoformat(),
        tx["type"],
        fmt_money(tx["amount"]),
        tx["category"],
        tx["description"],
        tx["status"],
        tx["account"],
        tx["method"],
        tx["recurrence"],
        tx["note"],
    ]
    return "\t".join(line_field(item) for item in fields)


def rec_line(rec):
    fields = [
        rec["id"],
        "sì" if rec.get("active", True) else "no",
        rec["type"],
        fmt_money(rec["amount"]),
        rec["frequency"],
        rec["start"].isoformat(),
        rec["end"].isoformat() if rec.get("end") else "",
        rec["category"],
        rec["description"],
        rec["account"],
        rec["method"],
        rec["note"],
    ]
    return "\t".join(line_field(item) for item in fields)


def show_warnings(warnings):
    for warning in warnings:
        print("attenzione: " + warning, file=sys.stderr)


def load_transactions(year, warnings=None):
    book = load_book(year)
    if book is None:
        return None
    ws = book.wb[TX_SHEET]
    ensure_headers(ws, TX_HEADERS, [14, 12, 10, 18, 38, 13, 18, 18, 11, 14, 36, 21], "tx")
    return parse_transactions_sheet(ws, warnings)


def load_recurrences(year, warnings=None):
    book = load_book(year)
    if book is None:
        return None, None
    ws = book.wb[REC_SHEET]
    ensure_headers(ws, REC_HEADERS, [14, 9, 10, 18, 38, 13, 14, 13, 13, 18, 18, 36, 21], "rec")
    return book, parse_recurrences_sheet(ws, warnings)


def cmd_list(args):
    positional, _ = parse_cli(args)
    if positional:
        raise FinanceError("uso: homelab-finance list")
    years = list_year_files()
    if not years:
        print("nessun file finanziario")
        return
    warnings = []
    lines = []
    for year in years:
        book = load_book(year)
        if book is None:
            continue
        tx_ws = book.wb[TX_SHEET]
        rec_ws = book.wb[REC_SHEET]
        ensure_headers(tx_ws, TX_HEADERS, [14, 12, 10, 18, 38, 13, 18, 18, 11, 14, 36, 21], "tx")
        ensure_headers(rec_ws, REC_HEADERS, [14, 9, 10, 18, 38, 13, 14, 13, 13, 18, 18, 36, 21], "rec")
        transactions = parse_transactions_sheet(tx_ws, warnings)
        recurrences = parse_recurrences_sheet(rec_ws, warnings)
        income = sum(tx["amount"] for tx in transactions if tx["type"] == "Entrata" and not is_planned(tx))
        expense = sum(tx["amount"] for tx in transactions if tx["type"] == "Uscita" and not is_planned(tx))
        active = sum(1 for rec in recurrences if rec.get("active", True))
        lines.append(
            f"{year}\t{len(transactions)}\t{active}\t{fmt_money(income)}\t{fmt_money(expense)}\t{fmt_money(income - expense)}"
        )
    show_warnings(warnings)
    print("anno\tmovimenti\trate_attive\tentrate\tuscite\tsaldo")
    for line in lines:
        print(line)


def cmd_init(args):
    positional, opts = parse_cli(args, value_opts=("year",))
    if len(positional) > 1:
        raise FinanceError("uso: homelab-finance init [anno]")
    if positional:
        year = parse_year(positional[0])
    elif opts.get("year"):
        year = parse_year(opts["year"])
    else:
        year = datetime.date.today().year
    payload, _ = nc_get(map_path(year))
    if payload is not None:
        print(f"esiste già: {map_path(year)}")
        return
    book = load_book(year, create=True)
    save_book(book)
    print(f"creato: {map_path(year)}")


def cmd_summary(args):
    positional, opts = parse_cli(args, value_opts=("year", "month"), flag_opts=("all",))
    if positional:
        raise FinanceError("uso: homelab-finance summary [--year YYYY] [--month YYYY-MM] [--all]")
    all_years = bool(opts.get("all")) or clean_text(opts.get("year")).lower() == "all"
    month = None
    if all_years and opts.get("month"):
        raise FinanceError("--month non compatibile con --all")
    if opts.get("month"):
        year, month = parse_period(opts["month"], opts.get("year"))
        if opts.get("year") and not all_years and parse_year(opts["year"]) != year:
            raise FinanceError("anno e mese non coerenti")
        years = [year]
    elif all_years:
        years = list_year_files()
        if not years:
            print("nessun file finanziario")
            return
    else:
        year = parse_year(opts.get("year")) if opts.get("year") else datetime.date.today().year
        years = [year]
    warnings = []
    transactions = []
    for item_year in years:
        if month is not None and item_year != year:
            continue
        items = load_transactions(item_year, warnings)
        if items is None:
            if len(years) == 1 and not all_years:
                raise FinanceError("nessun file finanziario: " + map_path(item_year))
            continue
        for tx in items:
            if month is not None and tx["date"].month != month:
                continue
            transactions.append((item_year, tx))
    show_warnings(warnings)
    if not transactions and len(years) == 1 and not all_years:
        pass
    income_paid = sum(tx["amount"] for _, tx in transactions if tx["type"] == "Entrata" and not is_planned(tx))
    expense_paid = sum(tx["amount"] for _, tx in transactions if tx["type"] == "Uscita" and not is_planned(tx))
    income_plan = sum(tx["amount"] for _, tx in transactions if tx["type"] == "Entrata" and is_planned(tx))
    expense_plan = sum(tx["amount"] for _, tx in transactions if tx["type"] == "Uscita" and is_planned(tx))
    if all_years:
        period_text = "tutti gli anni"
    elif month is not None:
        period_text = f"{year}-{month:02d}"
    else:
        period_text = str(years[0])
    print("periodo: " + period_text)
    print(f"movimenti: {len(transactions)}")
    print(f"entrate pagate: {fmt_money(income_paid)}")
    print(f"uscite pagate: {fmt_money(expense_paid)}")
    print(f"saldo pagato: {fmt_money(income_paid - expense_paid)}")
    print(f"entrate previste: {fmt_money(income_plan)}")
    print(f"uscite previste: {fmt_money(expense_plan)}")
    print(f"saldo previsto: {fmt_money(income_plan - expense_plan)}")
    groups = {}
    for _, tx in transactions:
        key = (tx["type"], tx["category"] or "Senza categoria")
        entry = groups.setdefault(key, [0.0, 0.0])
        if is_planned(tx):
            entry[1] += tx["amount"]
        else:
            entry[0] += tx["amount"]
    if groups:
        print("categorie:")
        print("tipo\tcategoria\tpagato\tprevisto\ttotale")
        for key in sorted(groups, key=lambda item: (item[0] != "Entrata", normalize_text(item[1]))):
            paid, planned = groups[key]
            print(
                "\t".join(line_field(v) for v in [
                    key[0], key[1], fmt_money(paid), fmt_money(planned), fmt_money(paid + planned),
                ])
            )


def cmd_transactions(args):
    positional, opts = parse_cli(
        args,
        value_opts=("year", "month", "type", "category", "status", "search", "limit"),
        flag_opts=("all",),
    )
    search_parts = list(positional)
    if opts.get("search"):
        search_parts.append(opts["search"])
    search_text = normalize_text(" ".join(search_parts))
    all_years = bool(opts.get("all")) or clean_text(opts.get("year")).lower() == "all"
    month = None
    if opts.get("month"):
        if all_years:
            raise FinanceError("--month non compatibile con --all")
        year, month = parse_period(opts["month"], opts.get("year"))
        if opts.get("year") and parse_year(opts["year"]) != year:
            raise FinanceError("anno e mese non coerenti")
        years = [year]
    elif all_years:
        years = list_year_files()
    else:
        year = parse_year(opts.get("year")) if opts.get("year") else datetime.date.today().year
        years = [year]
    type_filter = parse_type(opts["type"]) if opts.get("type") else None
    status_filter = parse_status(opts["status"]) if opts.get("status") else None
    category_filter = normalize_text(opts.get("category")) if opts.get("category") else None
    try:
        limit = int(opts.get("limit", "100"))
    except ValueError:
        raise FinanceError("--limit non valido")
    if limit <= 0:
        raise FinanceError("--limit deve essere positivo")
    warnings = []
    rows = []
    for item_year in years:
        items = load_transactions(item_year, warnings)
        if items is None:
            if len(years) == 1 and not all_years:
                raise FinanceError("nessun file finanziario: " + map_path(item_year))
            continue
        for tx in items:
            if month is not None and tx["date"].month != month:
                continue
            if type_filter and tx["type"] != type_filter:
                continue
            if status_filter and normalize_text(tx["status"]) != normalize_text(status_filter):
                continue
            if category_filter and category_filter not in normalize_text(tx["category"]):
                continue
            if search_text:
                haystack = normalize_text(" ".join([
                    tx["id"], tx["date"].isoformat(), tx["type"], tx["category"],
                    tx["description"], fmt_money(tx["amount"]), tx["account"],
                    tx["method"], tx["status"], tx["recurrence"], tx["note"],
                ]))
                if not all(token in haystack for token in search_text.split()):
                    continue
            rows.append((item_year, tx))
    show_warnings(warnings)
    rows.sort(key=lambda pair: (pair[1]["date"], pair[1]["id"]))
    rows = rows[:limit]
    if not rows:
        print("nessun movimento trovato")
        return
    print("anno\tid\tdata\ttipo\timporto\tcategoria\tdescrizione\tstato\tconto\tmetodo\tricorrenza\tnote")
    for item_year, tx in rows:
        print(tx_line(item_year, tx))


def cmd_export(args):
    positional, opts = parse_cli(args, value_opts=("year",))
    if len(positional) > 1:
        raise FinanceError("uso: homelab-finance export [anno]")
    if positional:
        year = parse_year(positional[0])
    elif opts.get("year"):
        year = parse_year(opts["year"])
    else:
        year = datetime.date.today().year
    payload, _ = nc_get(map_path(year))
    if payload is None:
        raise FinanceError("nessun file finanziario: " + map_path(year))
    os.makedirs(OUTDIR, exist_ok=True)
    destination = os.path.join(OUTDIR, f"finanze-{year}.xlsx")
    with open(destination, "wb") as handle:
        handle.write(payload)
    print(destination)


def opt_value(opts, *keys):
    for key in keys:
        if key in opts:
            return opts[key]
    return None


def opt_present(opts, *keys):
    return any(key in opts for key in keys)


def locate_transaction(tx_id, year_text=None):
    warnings = []
    if year_text:
        years = [parse_year(year_text)]
    else:
        years = sorted(list_year_files(), reverse=True)
        if not years:
            raise FinanceError("nessun file finanziario")
    for year in years:
        book = load_book(year)
        if book is None:
            continue
        ws = book.wb[TX_SHEET]
        ensure_headers(ws, TX_HEADERS, [14, 12, 10, 18, 38, 13, 18, 18, 11, 14, 36, 21], "tx")
        transactions = parse_transactions_sheet(ws, warnings)
        for tx in transactions:
            if tx["id"] == tx_id:
                return book, transactions, tx, warnings
    raise FinanceError("movimento non trovato: " + tx_id)


def locate_recurrence(rec_id, year_text=None):
    warnings = []
    if year_text:
        years = [parse_year(year_text)]
    else:
        years = sorted(list_year_files(), reverse=True)
        if not years:
            raise FinanceError("nessun file finanziario")
    for year in years:
        book = load_book(year)
        if book is None:
            continue
        ws = book.wb[REC_SHEET]
        ensure_headers(ws, REC_HEADERS, [14, 9, 10, 18, 38, 13, 14, 13, 13, 18, 18, 36, 21], "rec")
        recurrences = parse_recurrences_sheet(ws, warnings)
        for rec in recurrences:
            if rec["id"] == rec_id:
                return book, recurrences, rec, warnings
    raise FinanceError("ricorrenza non trovata: " + rec_id)


def make_transaction(book, tx_date, tx_type, amount, description, opts, used_ids):
    return {
        "id": new_id("m", used_ids),
        "stored_id": "",
        "row": 0,
        "date": tx_date,
        "type": tx_type,
        "category": clean_text(opt_value(opts, "category", "categoria")),
        "description": description,
        "amount": amount,
        "account": clean_text(opt_value(opts, "account", "conto")),
        "method": clean_text(opt_value(opts, "method", "metodo")),
        "status": parse_status(opt_value(opts, "status"), "Pagato"),
        "recurrence": clean_text(opt_value(opts, "recurrence", "ricorrenza")),
        "note": clean_text(opt_value(opts, "note")),
        "inserted": now_iso(),
    }


def add_transaction_common(tx_type, amount_text, description, opts):
    tx_date = parse_date(opt_value(opts, "date", "data")) if opt_present(opts, "date", "data") else datetime.date.today()
    amount = parse_amount(amount_text)
    if not description:
        raise FinanceError("descrizione mancante")
    if opt_value(opts, "year") and parse_year(opt_value(opts, "year")) != tx_date.year:
        raise FinanceError("--year non coerente con --date")
    year = tx_date.year
    book = load_book(year, create=True)
    ws = book.wb[TX_SHEET]
    ensure_headers(ws, TX_HEADERS, [14, 12, 10, 18, 38, 13, 18, 18, 11, 14, 36, 21], "tx")
    warnings = []
    transactions = parse_transactions_sheet(ws, warnings)
    used_ids = {tx["id"] for tx in transactions}
    tx = make_transaction(book, tx_date, tx_type, amount, description, opts, used_ids)
    append_transaction(ws, tx)
    save_book(book)
    show_warnings(warnings)
    print("aggiunto: " + tx_line(year, tx))


def cmd_expense(args):
    positional, opts = parse_cli(
        args,
        value_opts=("date", "data", "category", "categoria", "account", "conto", "method", "metodo", "status", "note", "year"),
    )
    if len(positional) < 2:
        raise FinanceError("uso: homelab-finance expense <importo> <descrizione> [opzioni]")
    add_transaction_common("Uscita", positional[0], " ".join(positional[1:]).strip(), opts)


def cmd_income(args):
    positional, opts = parse_cli(
        args,
        value_opts=("date", "data", "category", "categoria", "account", "conto", "method", "metodo", "status", "note", "year"),
    )
    if len(positional) < 2:
        raise FinanceError("uso: homelab-finance income <importo> <descrizione> [opzioni]")
    add_transaction_common("Entrata", positional[0], " ".join(positional[1:]).strip(), opts)


def cmd_add(args):
    positional, opts = parse_cli(
        args,
        value_opts=("date", "data", "category", "categoria", "account", "conto", "method", "metodo", "status", "note", "year"),
    )
    if len(positional) < 3:
        raise FinanceError("uso: homelab-finance add <entrata|uscita> <importo> <descrizione> [opzioni]")
    tx_type = parse_type(positional[0])
    add_transaction_common(tx_type, positional[1], " ".join(positional[2:]).strip(), opts)


def cmd_edit(args):
    positional, opts = parse_cli(
        args,
        value_opts=(
            "year", "date", "data", "type", "tipo", "amount", "importo",
            "description", "descrizione", "category", "categoria",
            "account", "conto", "method", "metodo", "status",
            "note", "recurrence", "ricorrenza",
        ),
    )
    if len(positional) != 1:
        raise FinanceError("uso: homelab-finance edit <id> [opzioni]")
    change_keys = (
        "date", "data", "type", "tipo", "amount", "importo", "description",
        "descrizione", "category", "categoria", "account", "conto", "method",
        "metodo", "status", "note", "recurrence", "ricorrenza",
    )
    if not opt_present(opts, *change_keys):
        raise FinanceError("nessuna modifica specificata")
    book, _, tx, warnings = locate_transaction(positional[0], opt_value(opts, "year"))
    updated = dict(tx)
    if opt_present(opts, "date", "data"):
        updated["date"] = parse_date(opt_value(opts, "date", "data"))
        if updated["date"].year != book.year:
            raise FinanceError("spostamento tra anni non supportato: usa remove + add")
    if opt_present(opts, "type", "tipo"):
        updated["type"] = parse_type(opt_value(opts, "type", "tipo"))
    if opt_present(opts, "amount", "importo"):
        updated["amount"] = parse_amount(opt_value(opts, "amount", "importo"))
    if opt_present(opts, "description", "descrizione"):
        description = clean_text(opt_value(opts, "description", "descrizione"))
        if not description:
            raise FinanceError("descrizione vuota")
        updated["description"] = description
    if opt_present(opts, "category", "categoria"):
        updated["category"] = clean_text(opt_value(opts, "category", "categoria"))
    if opt_present(opts, "account", "conto"):
        updated["account"] = clean_text(opt_value(opts, "account", "conto"))
    if opt_present(opts, "method", "metodo"):
        updated["method"] = clean_text(opt_value(opts, "method", "metodo"))
    if opt_present(opts, "status"):
        updated["status"] = parse_status(opt_value(opts, "status"))
    if opt_present(opts, "note"):
        updated["note"] = clean_text(opt_value(opts, "note"))
    if opt_present(opts, "recurrence", "ricorrenza"):
        updated["recurrence"] = clean_text(opt_value(opts, "recurrence", "ricorrenza"))
    ws = book.wb[TX_SHEET]
    ensure_headers(ws, TX_HEADERS, [14, 12, 10, 18, 38, 13, 18, 18, 11, 14, 36, 21], "tx")
    cols = header_columns(ws)
    write_tx_values(ws, updated["row"], cols, updated)
    save_book(book)
    show_warnings(warnings)
    print("aggiornato: " + tx_line(book.year, updated))


def cmd_remove(args):
    positional, opts = parse_cli(args, value_opts=("year",), flag_opts=("confirm",))
    if len(positional) != 1:
        raise FinanceError("uso: homelab-finance remove <id> [--year YYYY] --confirm")
    if not opts.get("confirm"):
        raise FinanceError("conferma richiesta: homelab-finance remove <id> --confirm")
    book, _, tx, warnings = locate_transaction(positional[0], opts.get("year"))
    ws = book.wb[TX_SHEET]
    ws.delete_rows(tx["row"], 1)
    save_book(book)
    show_warnings(warnings)
    print("rimosso: " + tx_line(book.year, tx))


def cmd_recurring_list(args):
    positional, opts = parse_cli(args, value_opts=("year",), flag_opts=("all",))
    if positional:
        raise FinanceError("uso: homelab-finance recurring list [--year YYYY|all]")
    all_years = bool(opts.get("all")) or clean_text(opts.get("year")).lower() == "all"
    if all_years:
        years = list_year_files()
    elif opts.get("year"):
        years = [parse_year(opts["year"])]
    else:
        years = [datetime.date.today().year]
    warnings = []
    rows = []
    for item_year in years:
        _, items = load_recurrences(item_year, warnings)
        if items is None:
            if not all_years and len(years) == 1:
                raise FinanceError("nessun file finanziario: " + map_path(item_year))
            continue
        for rec in items:
            rows.append((item_year, rec))
    show_warnings(warnings)
    if not rows:
        print("nessuna ricorrenza")
        return
    print("anno\tid\tattiva\ttipo\timporto\tfrequenza\tdata_inizio\tdata_fine\tcategoria\tdescrizione\tconto\tmetodo\tnote")
    for item_year, rec in rows:
        print(f"{item_year}\t" + rec_line(rec))


def cmd_recurring_add(args):
    positional, opts = parse_cli(
        args,
        value_opts=(
            "frequency", "frequenza", "start", "data_inizio", "inizio",
            "end", "fine", "data_fine", "category", "categoria",
            "account", "conto", "method", "metodo", "note", "year",
        ),
        flag_opts=("inactive",),
    )
    if len(positional) < 3:
        raise FinanceError("uso: homelab-finance recurring add <tipo> <importo> <descrizione> --frequency FREQ --start YYYY-MM-DD [opzioni]")
    rec_type = parse_type(positional[0])
    amount = parse_amount(positional[1])
    description = " ".join(positional[2:]).strip()
    if not description:
        raise FinanceError("descrizione mancante")
    frequency_raw = opt_value(opts, "frequency", "frequenza")
    if not frequency_raw:
        raise FinanceError("--frequency obbligatorio")
    frequency = parse_frequency(frequency_raw)
    start_raw = opt_value(opts, "start", "data_inizio", "inizio")
    if not start_raw:
        raise FinanceError("--start obbligatorio")
    start = parse_date(start_raw)
    end_raw = opt_value(opts, "end", "fine", "data_fine")
    end = parse_date(end_raw) if clean_text(end_raw) else None
    if end is not None and end < start:
        raise FinanceError("data fine precedente a data inizio")
    year = parse_year(opts["year"]) if opts.get("year") else start.year
    if start.year > year:
        raise FinanceError("data inizio successiva all'anno di destinazione")
    book = load_book(year, create=True)
    ws = book.wb[REC_SHEET]
    ensure_headers(ws, REC_HEADERS, [14, 9, 10, 18, 38, 13, 14, 13, 13, 18, 18, 36, 21], "rec")
    warnings = []
    existing = parse_recurrences_sheet(ws, warnings)
    used = {rec["id"] for rec in existing}
    rec = {
        "id": new_id("r", used),
        "stored_id": "",
        "row": 0,
        "active": not bool(opts.get("inactive")),
        "type": rec_type,
        "category": clean_text(opt_value(opts, "category", "categoria")),
        "description": description,
        "amount": amount,
        "frequency": frequency,
        "start": start,
        "end": end,
        "account": clean_text(opt_value(opts, "account", "conto")),
        "method": clean_text(opt_value(opts, "method", "metodo")),
        "note": clean_text(opt_value(opts, "note")),
        "inserted": now_iso(),
    }
    append_recurrence(ws, rec)
    save_book(book)
    show_warnings(warnings)
    print(f"aggiunta: {year}\t" + rec_line(rec))


def cmd_recurring_edit(args):
    positional, opts = parse_cli(
        args,
        value_opts=(
            "year", "type", "tipo", "amount", "importo", "description", "descrizione",
            "frequency", "frequenza", "start", "data_inizio", "inizio",
            "end", "fine", "data_fine", "category", "categoria",
            "account", "conto", "method", "metodo", "note",
        ),
        flag_opts=("active", "inactive"),
    )
    if len(positional) != 1:
        raise FinanceError("uso: homelab-finance recurring edit <id> [opzioni]")
    change_keys = (
        "type", "tipo", "amount", "importo", "description", "descrizione",
        "frequency", "frequenza", "start", "data_inizio", "inizio",
        "end", "fine", "data_fine", "category", "categoria",
        "account", "conto", "method", "metodo", "note",
    )
    if not opt_present(opts, *change_keys) and not opts.get("active") and not opts.get("inactive"):
        raise FinanceError("nessuna modifica specificata")
    book, _, rec, warnings = locate_recurrence(positional[0], opts.get("year"))
    updated = dict(rec)
    if opt_present(opts, "type", "tipo"):
        updated["type"] = parse_type(opt_value(opts, "type", "tipo"))
    if opt_present(opts, "amount", "importo"):
        updated["amount"] = parse_amount(opt_value(opts, "amount", "importo"))
    if opt_present(opts, "description", "descrizione"):
        description = clean_text(opt_value(opts, "description", "descrizione"))
        if not description:
            raise FinanceError("descrizione vuota")
        updated["description"] = description
    if opt_present(opts, "frequency", "frequenza"):
        updated["frequency"] = parse_frequency(opt_value(opts, "frequency", "frequenza"))
    if opt_present(opts, "start", "data_inizio", "inizio"):
        updated["start"] = parse_date(opt_value(opts, "start", "data_inizio", "inizio"))
    if opt_present(opts, "end", "fine", "data_fine"):
        end_raw = opt_value(opts, "end", "fine", "data_fine")
        updated["end"] = parse_date(end_raw) if clean_text(end_raw) else None
    if updated.get("end") is not None and updated["end"] < updated["start"]:
        raise FinanceError("data fine precedente a data inizio")
    if opt_present(opts, "category", "categoria"):
        updated["category"] = clean_text(opt_value(opts, "category", "categoria"))
    if opt_present(opts, "account", "conto"):
        updated["account"] = clean_text(opt_value(opts, "account", "conto"))
    if opt_present(opts, "method", "metodo"):
        updated["method"] = clean_text(opt_value(opts, "method", "metodo"))
    if opt_present(opts, "note"):
        updated["note"] = clean_text(opt_value(opts, "note"))
    if opts.get("active"):
        updated["active"] = True
    if opts.get("inactive"):
        updated["active"] = False
    ws = book.wb[REC_SHEET]
    ensure_headers(ws, REC_HEADERS, [14, 9, 10, 18, 38, 13, 14, 13, 13, 18, 18, 36, 21], "rec")
    write_rec_values(ws, updated["row"], header_columns(ws), updated)
    save_book(book)
    show_warnings(warnings)
    print(f"aggiornata: {book.year}\t" + rec_line(updated))


def cmd_recurring_remove(args):
    positional, opts = parse_cli(args, value_opts=("year",), flag_opts=("confirm",))
    if len(positional) != 1:
        raise FinanceError("uso: homelab-finance recurring remove <id> [--year YYYY] --confirm")
    if not opts.get("confirm"):
        raise FinanceError("conferma richiesta: homelab-finance recurring remove <id> --confirm")
    book, _, rec, warnings = locate_recurrence(positional[0], opts.get("year"))
    ws = book.wb[REC_SHEET]
    ws.delete_rows(rec["row"], 1)
    save_book(book)
    show_warnings(warnings)
    print(f"rimossa: {book.year}\t" + rec_line(rec))


def cmd_recurring(args):
    if not args or args[0] in ("list", "ls"):
        cmd_recurring_list(args[1:] if args else [])
        return
    action = args[0]
    rest = args[1:]
    if action == "add":
        cmd_recurring_add(rest)
    elif action == "edit":
        cmd_recurring_edit(rest)
    elif action == "remove":
        cmd_recurring_remove(rest)
    else:
        raise FinanceError("uso: homelab-finance recurring {list|add|edit|remove} ...")


def match_occurrence(rec, occ, transactions):
    for tx in transactions:
        if tx.get("recurrence") == rec["id"] and tx["date"] == occ:
            return tx
    for tx in transactions:
        if (
            tx["date"] == occ
            and tx["type"] == rec["type"]
            and abs(tx["amount"] - rec["amount"]) < 0.005
            and normalize_text(tx["description"]) == normalize_text(rec["description"])
        ):
            return tx
    return None


def cmd_apply(args):
    positional, opts = parse_cli(args, value_opts=("month", "year", "status"))
    if positional:
        raise FinanceError("uso: homelab-finance apply [--month YYYY-MM] [--year YYYY] [--status pagato|previsto]")
    month_raw = opts.get("month")
    year_raw = opts.get("year")
    if month_raw:
        if re.fullmatch(r"\d{4}-\d{2}", clean_text(month_raw)):
            year, month = parse_period(month_raw, None)
            if year_raw and parse_year(year_raw) != year:
                raise FinanceError("anno e mese non coerenti")
        else:
            if not year_raw:
                raise FinanceError("--month MM richiede --year YYYY")
            year, month = parse_period(month_raw, year_raw)
    elif year_raw:
        year = parse_year(year_raw)
        month = None
    else:
        today = datetime.date.today()
        year, month = today.year, today.month
    status = parse_status(opts.get("status"), "Previsto") if opts.get("status") else "Previsto"
    if month is not None:
        start, end_excl = month_bounds(year, month)
        end = end_excl - datetime.timedelta(days=1)
    else:
        start = datetime.date(year, 1, 1)
        end = datetime.date(year, 12, 31)
    book = load_book(year, create=True)
    tx_ws = book.wb[TX_SHEET]
    rec_ws = book.wb[REC_SHEET]
    ensure_headers(tx_ws, TX_HEADERS, [14, 12, 10, 18, 38, 13, 18, 18, 11, 14, 36, 21], "tx")
    ensure_headers(rec_ws, REC_HEADERS, [14, 9, 10, 18, 38, 13, 14, 13, 13, 18, 18, 36, 21], "rec")
    warnings = []
    transactions = parse_transactions_sheet(tx_ws, warnings)
    recurrences = parse_recurrences_sheet(rec_ws, warnings)
    used_ids = {tx["id"] for tx in transactions}
    generated = []
    skipped = 0
    for rec in recurrences:
        if not rec.get("active", True):
            continue
        for occ in occurrences_between(rec, start, end):
            existing = match_occurrence(rec, occ, transactions)
            if existing is not None:
                skipped += 1
                continue
            tx = {
                "id": new_id("m", used_ids),
                "stored_id": "",
                "row": 0,
                "date": occ,
                "type": rec["type"],
                "category": rec["category"],
                "description": rec["description"],
                "amount": rec["amount"],
                "account": rec["account"],
                "method": rec["method"],
                "status": status,
                "recurrence": rec["id"],
                "note": rec["note"],
                "inserted": now_iso(),
            }
            append_transaction(tx_ws, tx)
            transactions.append(tx)
            generated.append(tx)
    if generated or book.created:
        save_book(book)
    show_warnings(warnings)
    for tx in generated:
        print("+ " + tx_line(year, tx))
    print(f"generati: {len(generated)}, già presenti: {skipped}")


def cmd_upcoming(args):
    positional, opts = parse_cli(args, value_opts=("days", "from"))
    if positional:
        raise FinanceError("uso: homelab-finance upcoming [--days N] [--from YYYY-MM-DD]")
    try:
        days = int(opts.get("days", "30"))
    except ValueError:
        raise FinanceError("--days non valido")
    if not 0 <= days <= 3650:
        raise FinanceError("--days deve essere tra 0 e 3650")
    start = parse_date(opts["from"]) if opts.get("from") else datetime.date.today()
    end = start + datetime.timedelta(days=days)
    existing_years = list_year_files()
    warnings = []
    rows = []
    cache = {}
    for target_year in range(start.year, end.year + 1):
        target_book = None
        target_txs = []
        rules = []
        if target_year in existing_years:
            target_book = load_book(target_year)
            if target_book is not None:
                tx_ws = target_book.wb[TX_SHEET]
                rec_ws = target_book.wb[REC_SHEET]
                ensure_headers(tx_ws, TX_HEADERS, [14, 12, 10, 18, 38, 13, 18, 18, 11, 14, 36, 21], "tx")
                ensure_headers(rec_ws, REC_HEADERS, [14, 9, 10, 18, 38, 13, 14, 13, 13, 18, 18, 36, 21], "rec")
                target_txs = parse_transactions_sheet(tx_ws, warnings)
                rules = parse_recurrences_sheet(rec_ws, warnings)
        else:
            source_candidates = [item for item in existing_years if item <= target_year]
            rules = []
            if source_candidates:
                source_year = max(source_candidates)
                if source_year not in cache:
                    source_book = load_book(source_year)
                    if source_book is not None:
                        rec_ws = source_book.wb[REC_SHEET]
                        ensure_headers(rec_ws, REC_HEADERS, [14, 9, 10, 18, 38, 13, 14, 13, 13, 18, 18, 36, 21], "rec")
                        cache[source_year] = parse_recurrences_sheet(rec_ws, warnings)
                    else:
                        cache[source_year] = []
                rules = cache[source_year]
        for rec in rules:
            if not rec.get("active", True):
                continue
            for occ in occurrences_between(rec, start, end):
                if occ.year != target_year:
                    continue
                existing = match_occurrence(rec, occ, target_txs)
                if existing is not None:
                    state = "previsto" if is_planned(existing) else "pagato"
                else:
                    state = "da registrare"
                rows.append((occ, rec, state))
    show_warnings(warnings)
    rows.sort(key=lambda item: (item[0], item[1]["id"]))
    if not rows:
        print("nessuna scadenza")
        return
    print("data\tricorrenza\ttipo\timporto\tfrequenza\tdescrizione\tstato")
    for occ, rec, state in rows:
        fields = [
            occ.isoformat(), rec["id"], rec["type"], fmt_money(rec["amount"]),
            rec["frequency"], rec["description"], state,
        ]
        print("\t".join(line_field(value) for value in fields))


USAGE = """uso: homelab-finance <comando> [argomenti]
comandi:
  list
  init [anno]
  summary [--year YYYY|all] [--month YYYY-MM]
  transactions [--year YYYY|all] [--month YYYY-MM] [--type entrata|uscita] [--category CAT] [--status pagato|previsto] [--search testo] [--limit N]
  expense <importo> <descrizione> [--date YYYY-MM-DD] [--category CAT] [--account CONTO] [--method METODO] [--status pagato|previsto] [--note TESTO]
  income <importo> <descrizione> [stesse opzioni]
  add <entrata|uscita> <importo> <descrizione> [stesse opzioni]
  edit <id> [--date ...] [--type ...] [--amount ...] [--description ...] [--category ...] [--account ...] [--method ...] [--status ...] [--note ...] [--year YYYY]
  remove <id> [--year YYYY] --confirm
  recurring list [--year YYYY|all]
  recurring add <tipo> <importo> <descrizione> --frequency FREQ --start YYYY-MM-DD [--end YYYY-MM-DD] [--category CAT] [--account CONTO] [--method METODO] [--note TESTO] [--inactive] [--year YYYY]
  recurring edit <id> [stesse opzioni di add] [--active|--inactive] [--year YYYY]
  recurring remove <id> [--year YYYY] --confirm
  apply [--month YYYY-MM] [--year YYYY] [--status pagato|previsto]
  upcoming [--days N] [--from YYYY-MM-DD]
  export [anno]"""


def main(argv):
    if not argv:
        print(USAGE, file=sys.stderr)
        return 1
    command = argv[0]
    args = argv[1:]
    if command in ("help", "-h", "--help"):
        print(USAGE, file=sys.stderr)
        return 0
    handlers = {
        "list": cmd_list,
        "init": cmd_init,
        "summary": cmd_summary,
        "transactions": cmd_transactions,
        "tx": cmd_transactions,
        "search": cmd_transactions,
        "expense": cmd_expense,
        "spesa": cmd_expense,
        "income": cmd_income,
        "entrata": cmd_income,
        "add": cmd_add,
        "edit": cmd_edit,
        "remove": cmd_remove,
        "delete": cmd_remove,
        "recurring": cmd_recurring,
        "ricorrenze": cmd_recurring,
        "apply": cmd_apply,
        "upcoming": cmd_upcoming,
        "scadenze": cmd_upcoming,
        "export": cmd_export,
    }
    if command not in handlers:
        print("errore: comando sconosciuto: " + command, file=sys.stderr)
        print(USAGE, file=sys.stderr)
        return 1
    if command == "search":
        scope_given = any(
            arg in ("--year", "--month", "--all") or arg.startswith("--year=") or arg.startswith("--month=")
            for arg in args
        )
        if not scope_given:
            args = ["--all"] + args
    try:
        handlers[command](args)
    except FinanceError as exc:
        print("errore: " + str(exc), file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
