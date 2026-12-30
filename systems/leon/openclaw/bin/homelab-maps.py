import datetime
import hashlib
import json
import math
import os
import re
import subprocess
import sys
import tempfile
import time
import unicodedata
import urllib.parse
import xml.etree.ElementTree as ET

NC_BASE_URL = os.environ.get("NC_BASE_URL", "")
NC_USER = os.environ.get("NC_USER", "")
NC_APP_PASSWORD = os.environ.get("NC_APP_PASSWORD", "")
OUTDIR = os.environ.get("OPENCLAW_OUTPUT_DIR", "/var/lib/openclaw/output")
MAPS_ROOT = "/Maps"
GPX_NS = "http://www.topografix.com/GPX/1/1"
HM_NS = "https://lopl.dev/openclaw/maps/1"
ET.register_namespace("", GPX_NS)
ET.register_namespace("hm", HM_NS)
UA = "homelab-maps/1.0 (OpenClaw homelab bot)"
BROWSER_UA = "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0 Safari/537.36"
NOMINATIM_BASE = "https://nominatim.openstreetmap.org"
OVERPASS_SERVERS = [
    "https://overpass-api.de/api/interpreter",
    "https://overpass.kumi.systems/api/interpreter",
]
_last_nominatim = 0.0


class MapsError(Exception):
    pass


STOPWORDS = {
    "vicino",
    "a",
    "ad",
    "al",
    "allo",
    "alla",
    "ai",
    "agli",
    "alle",
    "di",
    "del",
    "dello",
    "della",
    "dei",
    "degli",
    "delle",
    "in",
    "nel",
    "nello",
    "nella",
    "nei",
    "negli",
    "nelle",
    "presso",
    "zona",
    "dintorni",
    "intorno",
    "da",
    "dal",
    "dallo",
    "dalla",
    "dai",
    "dagli",
    "dalle",
}

TAG_LABELS = {
    "tobacco": "Tabaccheria",
    "parcel_locker": "Locker",
    "pharmacy": "Farmacia",
    "supermarket": "Supermercato",
    "convenience": "Alimentari",
    "grocery": "Alimentari",
    "greengrocer": "Fruttivendolo",
    "bakery": "Panetteria",
    "butcher": "Macelleria",
    "seafood": "Pescheria",
    "news_agent": "Edicola",
    "stationery": "Cartoleria",
    "books": "Libreria",
    "bar": "Bar",
    "cafe": "Caffè",
    "restaurant": "Ristorante",
    "fast_food": "Fast food",
    "pub": "Pub",
    "ice_cream": "Gelateria",
    "post_office": "Ufficio postale",
    "bank": "Banca",
    "atm": "Bancomat",
    "fuel": "Benzinaio",
    "charging_station": "Colonnina di ricarica",
    "parking": "Parcheggio",
    "hospital": "Ospedale",
    "doctors": "Medico",
    "dentist": "Dentista",
    "veterinary": "Veterinario",
    "railway_station": "Stazione",
    "bus_stop": "Fermata bus",
    "taxi": "Taxi",
    "fitness_centre": "Palestra",
    "sports_centre": "Centro sportivo",
    "swimming_pool": "Piscina",
    "park": "Parco",
    "museum": "Museo",
    "hotel": "Hotel",
    "hostel": "Ostello",
    "laundry": "Lavanderia",
    "dry_cleaning": "Lavanderia",
    "hairdresser": "Parrucchiere",
    "beauty": "Centro estetico",
    "hardware": "Ferramenta",
    "doityourself": "Ferramenta",
    "florist": "Fioraio",
    "optician": "Ottico",
    "jewelry": "Gioielleria",
    "clothes": "Abbigliamento",
    "shoes": "Calzature",
    "electronics": "Elettronica",
    "mobile_phone": "Telefonia",
    "bicycle": "Biciclette",
    "car": "Auto",
    "car_parts": "Ricambi auto",
    "pet": "Negozio animali",
    "vending_machine": "Distributore automatico",
}

CATEGORY_DEFS = [
    (
        ["tabaccheria", "tabaccherie", "tabacchi", "tabaccaio"],
        "Tabaccheria",
        ['["shop"="tobacco"]'],
        ["tabacc"],
    ),
    (
        [
            "locker",
            "lockers",
            "parcel locker",
            "punto locker",
            "punti locker",
            "armadietto",
            "armadietti",
            "punto di ritiro",
            "punti di ritiro",
            "punto ritiro",
            "punti ritiro",
        ],
        "Locker",
        ['["amenity"="parcel_locker"]'],
        [],
    ),
    (["farmacia", "farmacie"], "Farmacia", ['["amenity"="pharmacy"]'], ["farmac"]),
    (["supermercato", "supermercati"], "Supermercato", ['["shop"="supermarket"]'], []),
    (["bar"], "Bar", ['["amenity"="bar"]'], []),
    (["caffe"], "Caffè", ['["amenity"="cafe"]'], []),
    (["ristorante", "ristoranti"], "Ristorante", ['["amenity"="restaurant"]'], []),
    (["pizzeria", "pizzerie"], "Pizzeria", ['["cuisine"~"pizza",i]'], ["pizzeri"]),
    (["fast food", "fastfood"], "Fast food", ['["amenity"="fast_food"]'], []),
    (["pub"], "Pub", ['["amenity"="pub"]'], []),
    (["gelateria", "gelaterie"], "Gelateria", ['["amenity"="ice_cream"]'], []),
    (
        ["panetteria", "panetterie", "panettiere", "forno"],
        "Panetteria",
        ['["shop"="bakery"]'],
        [],
    ),
    (
        ["macelleria", "macellerie", "macellaio"],
        "Macelleria",
        ['["shop"="butcher"]'],
        [],
    ),
    (["pescheria", "pescherie"], "Pescheria", ['["shop"="seafood"]'], []),
    (
        ["fruttivendolo", "fruttivendoli", "frutta e verdura"],
        "Fruttivendolo",
        ['["shop"="greengrocer"]'],
        [],
    ),
    (
        ["alimentari", "negozio alimentari"],
        "Alimentari",
        ['["shop"~"convenience|grocery|greengrocer"]'],
        [],
    ),
    (["edicola", "edicole"], "Edicola", ['["shop"="news_agent"]'], []),
    (["cartoleria", "cartolerie"], "Cartoleria", ['["shop"="stationery"]'], []),
    (["libreria", "librerie"], "Libreria", ['["shop"="books"]'], []),
    (
        ["posta", "poste", "ufficio postale", "uffici postali"],
        "Ufficio postale",
        ['["amenity"="post_office"]'],
        [],
    ),
    (["banca", "banche"], "Banca", ['["amenity"="bank"]'], []),
    (["bancomat", "atm"], "Bancomat", ['["amenity"="atm"]'], []),
    (
        ["benzinaio", "benzinai", "distributore carburante", "distributori carburante"],
        "Benzinaio",
        ['["amenity"="fuel"]'],
        [],
    ),
    (
        ["ricarica elettrica", "colonnina", "colonnine", "colonnina elettrica"],
        "Colonnina di ricarica",
        ['["amenity"="charging_station"]'],
        [],
    ),
    (["parcheggio", "parcheggi"], "Parcheggio", ['["amenity"="parking"]'], []),
    (["ospedale", "ospedali"], "Ospedale", ['["amenity"="hospital"]'], []),
    (["medico", "medici"], "Medico", ['["amenity"="doctors"]'], []),
    (["dentista", "dentisti"], "Dentista", ['["amenity"="dentist"]'], []),
    (["veterinario", "veterinari"], "Veterinario", ['["amenity"="veterinary"]'], []),
    (["stazione", "stazioni"], "Stazione", ['["railway"="station"]'], []),
    (
        ["fermata autobus", "fermate autobus", "fermata bus"],
        "Fermata bus",
        ['["highway"="bus_stop"]'],
        [],
    ),
    (["taxi"], "Taxi", ['["amenity"="taxi"]'], []),
    (["palestra", "palestre"], "Palestra", ['["leisure"="fitness_centre"]'], []),
    (["piscina", "piscine"], "Piscina", ['["leisure"="swimming_pool"]'], []),
    (["parco", "parchi", "giardino pubblico"], "Parco", ['["leisure"="park"]'], []),
    (["museo", "musei"], "Museo", ['["tourism"="museum"]'], []),
    (["hotel", "albergo", "alberghi"], "Hotel", ['["tourism"="hotel"]'], []),
    (["ostello", "ostelli"], "Ostello", ['["tourism"="hostel"]'], []),
    (
        ["lavanderia", "lavanderie"],
        "Lavanderia",
        ['["shop"~"laundry|dry_cleaning"]'],
        [],
    ),
    (["parrucchiere", "parrucchieri"], "Parrucchiere", ['["shop"="hairdresser"]'], []),
    (["barbiere", "barbieri"], "Barbiere", ['["shop"="hairdresser"]'], []),
    (["estetista", "centro estetico"], "Centro estetico", ['["shop"="beauty"]'], []),
    (["ferramenta"], "Ferramenta", ['["shop"~"hardware|doityourself"]'], []),
    (["fioraio", "fiorai", "fiorista"], "Fioraio", ['["shop"="florist"]'], []),
    (["ottico", "ottici"], "Ottico", ['["shop"="optician"]'], []),
    (["gioielleria", "gioiellerie"], "Gioielleria", ['["shop"="jewelry"]'], []),
    (
        ["abbigliamento", "negozio abbigliamento"],
        "Abbigliamento",
        ['["shop"="clothes"]'],
        [],
    ),
    (["scarpe", "calzature"], "Calzature", ['["shop"="shoes"]'], []),
    (
        ["elettronica", "negozio elettronica"],
        "Elettronica",
        ['["shop"="electronics"]'],
        [],
    ),
    (
        ["telefonia", "negozio telefonia", "cellulare"],
        "Telefonia",
        ['["shop"="mobile_phone"]'],
        [],
    ),
    (
        ["bicicletta", "biciclette", "bici", "negozio bici"],
        "Biciclette",
        ['["shop"="bicycle"]'],
        [],
    ),
    (["auto", "auto usate", "concessionaria"], "Auto", ['["shop"="car"]'], []),
    (["ricambi", "ricambi auto"], "Ricambi auto", ['["shop"="car_parts"]'], []),
    (
        ["animali", "negozio animali", "pet shop"],
        "Negozio animali",
        ['["shop"="pet"]'],
        [],
    ),
    (
        ["distributore automatico", "distributori automatici"],
        "Distributore automatico",
        ['["amenity"="vending_machine"]'],
        [],
    ),
]


def normalize_text(value):
    value = unicodedata.normalize("NFKD", value or "")
    value = "".join(ch for ch in value if not unicodedata.combining(ch))
    value = value.lower().replace("\u2019", " ").replace("'", " ")
    value = re.sub(r"[^a-z0-9]+", " ", value)
    return " ".join(value.split())


def clean_text(value):
    if value is None:
        return ""
    text = str(value).replace("\t", " ").replace("\r", " ").replace("\n", " ")
    return " ".join(text.split())


CATEGORY_ALIAS = {}
for _aliases, _label, _selectors, _regexes in CATEGORY_DEFS:
    for _alias in _aliases:
        CATEGORY_ALIAS[normalize_text(_alias)] = {
            "label": _label,
            "selectors": _selectors,
            "regexes": _regexes,
            "aliases": _aliases,
            "primary": _aliases[0],
        }


def slugify(value):
    text = normalize_text(value).replace(" ", "-")
    text = re.sub(r"-+", "-", text).strip("-")
    return text[:64].strip("-")


def now_iso():
    return datetime.datetime.now(datetime.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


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
    password = (
        NC_APP_PASSWORD.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "")
    )
    return f'user = "{user}:{password}"\n'.encode()


def dav_url(path):
    base = NC_BASE_URL.rstrip("/")
    root = f"{base}/remote.php/dav/files/{urllib.parse.quote(NC_USER, safe='')}"
    p = nc_norm(path)
    if p == "/":
        return root + "/"
    return root + urllib.parse.quote(p, safe="/")


def nc_request(method, path, body=None, headers=None):
    if not (NC_BASE_URL and NC_USER and NC_APP_PASSWORD):
        raise MapsError("configurazione Nextcloud mancante")
    args = [
        "curl",
        "-sS",
        "--max-time",
        "30",
        "-K",
        "-",
        "-X",
        method,
        "-w",
        "\n%{http_code}",
    ]
    for header in headers or []:
        args.extend(["-H", header])
    tmp = None
    if body is not None:
        data = body.encode("utf-8") if isinstance(body, str) else body
        handle = tempfile.NamedTemporaryFile(delete=False)
        handle.write(data)
        handle.close()
        tmp = handle.name
        args.extend(["--data-binary", "@" + tmp])
    args.append(dav_url(path))
    try:
        result = subprocess.run(
            args, input=auth_config(), stdout=subprocess.PIPE, stderr=subprocess.PIPE
        )
    finally:
        if tmp:
            os.unlink(tmp)
    if result.returncode != 0:
        message = result.stderr.decode("utf-8", "replace").strip()
        raise MapsError(
            "Nextcloud non raggiungibile" + (": " + message if message else "")
        )
    output = result.stdout.decode("utf-8", "replace")
    if "\n" in output:
        payload, code_text = output.rsplit("\n", 1)
    else:
        payload, code_text = "", output
    try:
        code = int(code_text.strip())
    except ValueError:
        code = 0
    return code, payload


def nc_get(path):
    code, body = nc_request("GET", path)
    if code == 404:
        return None
    if code not in (200, 203):
        raise MapsError(f"lettura Nextcloud fallita (HTTP {code}): {path}")
    return body


def ensure_dirs(path):
    parts = [part for part in nc_norm(path).split("/") if part]
    current = ""
    for part in parts:
        current += "/" + part
        code, _ = nc_request("MKCOL", current)
        if code not in (200, 201, 204, 405):
            raise MapsError(f"creazione cartella fallita (HTTP {code}): {current}")


def nc_put(path, text):
    ensure_dirs(nc_norm(path).rsplit("/", 1)[0] or "/")
    code, _ = nc_request("PUT", path, body=text)
    if code not in (200, 201, 204):
        raise MapsError(f"scrittura Nextcloud fallita (HTTP {code}): {path}")


def nc_delete(path):
    code, _ = nc_request("DELETE", path)
    if code not in (200, 202, 204, 207):
        raise MapsError(f"eliminazione Nextcloud fallita (HTTP {code}): {path}")


def nc_propfind(path, depth=1):
    body = (
        '<?xml version="1.0"?>'
        '<d:propfind xmlns:d="DAV:"><d:prop><d:resourcetype/></d:prop></d:propfind>'
    )
    code, payload = nc_request(
        "PROPFIND",
        path,
        body=body,
        headers=["Depth: " + str(depth), "Content-Type: application/xml"],
    )
    if code == 404:
        return None
    if code not in (200, 207):
        raise MapsError(f"lettura cartella Nextcloud fallita (HTTP {code}): {path}")
    try:
        return ET.fromstring(payload)
    except ET.ParseError:
        raise MapsError("risposta PROPFIND Nextcloud non valida")


MAPS_API_BASE = "/index.php/apps/maps/api/1.0"


def nc_maps_api(method, endpoint, payload=None):
    if not (NC_BASE_URL and NC_USER and NC_APP_PASSWORD):
        raise MapsError("configurazione Nextcloud mancante")
    url = NC_BASE_URL.rstrip("/") + MAPS_API_BASE + endpoint
    args = [
        "curl",
        "-sS",
        "--max-time",
        "30",
        "-K",
        "-",
        "-X",
        method,
        "-H",
        "OCS-APIREQUEST: true",
        "-H",
        "Accept: application/json",
        "-w",
        "\n%{http_code}",
    ]
    tmp = None
    if payload is not None:
        data = json.dumps(payload, ensure_ascii=False).encode("utf-8")
        handle = tempfile.NamedTemporaryFile(delete=False)
        handle.write(data)
        handle.close()
        tmp = handle.name
        args.extend(
            ["-H", "Content-Type: application/json", "--data-binary", "@" + tmp]
        )
    args.append(url)
    try:
        result = subprocess.run(
            args, input=auth_config(), stdout=subprocess.PIPE, stderr=subprocess.PIPE
        )
    finally:
        if tmp:
            os.unlink(tmp)
    if result.returncode != 0:
        message = result.stderr.decode("utf-8", "replace").strip()
        raise MapsError(
            "Nextcloud Maps API non raggiungibile" + (": " + message if message else "")
        )
    output = result.stdout.decode("utf-8", "replace")
    body, code_text = output.rsplit("\n", 1) if "\n" in output else ("", output)
    try:
        code = int(code_text.strip())
    except ValueError:
        code = 0
    if code == 404:
        raise MapsError(f"endpoint Nextcloud Maps non trovato (HTTP 404): {endpoint}")
    if code not in (200, 201, 204):
        raise MapsError(f"API Nextcloud Maps fallita (HTTP {code}): {body[:200]}")
    if not body.strip():
        return None
    try:
        return json.loads(body)
    except ValueError:
        raise MapsError("risposta JSON Nextcloud Maps non valida")


def maps_list_favorites():
    data = nc_maps_api("GET", "/favorites")
    return data if isinstance(data, list) else []


def maps_create_favorite(name, lat, lon, category="", comment=""):
    payload = {
        "name": clean_text(name) or "Punto",
        "lat": round(float(lat), 7),
        "lng": round(float(lon), 7),
        "category": clean_text(category),
        "comment": clean_text(comment),
    }
    return nc_maps_api("POST", "/favorites", payload=payload)


def map_folder_name(name=None, slug=None):
    raw = clean_text(name) or str(slug or "").strip()
    raw = raw.replace("/", " ").replace("\\", " ")
    safe = re.sub(r'[:*?"<>|]+', "", raw)
    safe = " ".join(safe.split()).strip(" .")
    return safe or slugify(raw) or "mappa"


def map_dir(slug, name=None):
    return f"{MAPS_ROOT}/{map_folder_name(name=name, slug=slug)}"


def map_path(slug, name=None):
    return f"{map_dir(slug, name=name)}/{slug}.gpx"


def gpx_tag(name, namespace=GPX_NS):
    return f"{{{namespace}}}{name}"


def render_gpx(data):
    root = ET.Element(gpx_tag("gpx"), {"version": "1.1", "creator": "homelab-maps"})
    metadata = ET.SubElement(root, gpx_tag("metadata"))
    ET.SubElement(metadata, gpx_tag("name")).text = clean_text(
        data.get("name") or data.get("slug")
    )
    description = clean_text(data.get("description"))
    if description:
        ET.SubElement(metadata, gpx_tag("desc")).text = description
    if data.get("updated"):
        ET.SubElement(metadata, gpx_tag("time")).text = str(data["updated"])
    meta_extensions = ET.SubElement(metadata, gpx_tag("extensions"))
    map_ext = ET.SubElement(meta_extensions, gpx_tag("map", HM_NS))
    ET.SubElement(map_ext, gpx_tag("slug", HM_NS)).text = str(data.get("slug") or "")
    if data.get("created"):
        ET.SubElement(map_ext, gpx_tag("created", HM_NS)).text = str(data["created"])
    if data.get("updated"):
        ET.SubElement(map_ext, gpx_tag("updated", HM_NS)).text = str(data["updated"])
    for feature in data.get("features", []):
        geometry = feature.get("geometry") or {}
        coords = geometry.get("coordinates") or []
        if len(coords) < 2:
            continue
        lon = float(coords[0])
        lat = float(coords[1])
        props = feature.get("properties") or {}
        wpt = ET.SubElement(
            root, gpx_tag("wpt"), {"lat": f"{lat:.7f}", "lon": f"{lon:.7f}"}
        )
        ET.SubElement(wpt, gpx_tag("name")).text = clean_text(
            props.get("name") or props.get("id") or "Punto"
        )
        desc_parts = []
        for key in ("category", "address", "description"):
            value = clean_text(props.get(key))
            if value:
                desc_parts.append(value)
        if desc_parts:
            ET.SubElement(wpt, gpx_tag("desc")).text = " - ".join(desc_parts)
        if props.get("category"):
            ET.SubElement(wpt, gpx_tag("type")).text = clean_text(props["category"])
        extensions = ET.SubElement(wpt, gpx_tag("extensions"))
        point_ext = ET.SubElement(extensions, gpx_tag("point", HM_NS))
        fields = [
            ("id", "id"),
            ("category", "category"),
            ("address", "address"),
            ("description", "note"),
            ("source", "source"),
            ("source_url", "source_url"),
            ("osm", "osm"),
            ("added", "added"),
        ]
        for prop_key, tag_name in fields:
            value = clean_text(props.get(prop_key))
            if value:
                ET.SubElement(point_ext, gpx_tag(tag_name, HM_NS)).text = value
        tags = props.get("tags")
        if isinstance(tags, dict) and tags:
            ET.SubElement(point_ext, gpx_tag("tags", HM_NS)).text = json.dumps(
                tags, ensure_ascii=False, sort_keys=True
            )
    ET.indent(root, space="  ")
    return (
        '<?xml version="1.0" encoding="UTF-8"?>\n'
        + ET.tostring(root, encoding="unicode")
        + "\n"
    )


def parse_gpx(text, slug, path=None):
    try:
        root = ET.fromstring(text)
    except ET.ParseError:
        raise MapsError(f"mappa GPX non valida: {slug}")
    ns = {"g": GPX_NS, "hm": HM_NS}
    metadata = root.find("g:metadata", ns)
    name = ""
    description = ""
    created = ""
    updated = ""
    if metadata is not None:
        name = clean_text(metadata.findtext("g:name", default="", namespaces=ns))
        description = clean_text(metadata.findtext("g:desc", default="", namespaces=ns))
        updated = clean_text(metadata.findtext("g:time", default="", namespaces=ns))
        map_ext = metadata.find("g:extensions/hm:map", ns)
        if map_ext is not None:
            created = clean_text(
                map_ext.findtext("hm:created", default="", namespaces=ns)
            )
            hm_updated = clean_text(
                map_ext.findtext("hm:updated", default="", namespaces=ns)
            )
            if hm_updated:
                updated = hm_updated
    if not name:
        name = slug
    features = []
    used_ids = set()
    for wpt in root.findall("g:wpt", ns):
        try:
            lat = float(wpt.get("lat"))
            lon = float(wpt.get("lon"))
        except (TypeError, ValueError):
            continue
        name_value = clean_text(wpt.findtext("g:name", default="", namespaces=ns))
        desc_value = clean_text(wpt.findtext("g:desc", default="", namespaces=ns))
        type_value = clean_text(wpt.findtext("g:type", default="", namespaces=ns))
        point_ext = wpt.find("g:extensions/hm:point", ns)
        props = {}
        if point_ext is not None:
            for prop_key, tag_name in [
                ("id", "id"),
                ("category", "category"),
                ("address", "address"),
                ("description", "note"),
                ("source", "source"),
                ("source_url", "source_url"),
                ("osm", "osm"),
                ("added", "added"),
            ]:
                value = clean_text(
                    point_ext.findtext("hm:" + tag_name, default="", namespaces=ns)
                )
                if value:
                    props[prop_key] = value
            tags_text = clean_text(
                point_ext.findtext("hm:tags", default="", namespaces=ns)
            )
            if tags_text:
                try:
                    parsed_tags = json.loads(tags_text)
                except ValueError:
                    parsed_tags = {}
                if isinstance(parsed_tags, dict):
                    props["tags"] = parsed_tags
        if point_ext is None:
            if type_value:
                props["category"] = type_value
            if desc_value:
                props["description"] = desc_value
        if not name_value:
            name_value = props.get("category") or "Punto"
        fid = clean_text(props.get("id"))
        if not fid:
            seed = (
                props.get("osm") or f"{lat:.7f},{lon:.7f}|{normalize_text(name_value)}"
            )
            fid = "p-" + hashlib.sha1(seed.encode("utf-8")).hexdigest()[:8]
        base = fid
        suffix = 2
        while fid in used_ids:
            fid = f"{base}-{suffix}"
            suffix += 1
        used_ids.add(fid)
        props["id"] = fid
        props["name"] = name_value
        props.setdefault("category", "")
        props.setdefault("address", "")
        props.setdefault("source", "gpx")
        if not props.get("added"):
            props["added"] = updated or now_iso()
        feature = {
            "type": "Feature",
            "id": fid,
            "properties": props,
            "geometry": {
                "type": "Point",
                "coordinates": [round(lon, 7), round(lat, 7)],
            },
        }
        features.append(feature)
    return {
        "type": "FeatureCollection",
        "name": name,
        "slug": slug,
        "path": path or map_path(slug, name=name),
        "description": description,
        "created": created or updated,
        "updated": updated or created,
        "features": features,
    }


def list_map_entries():
    root = nc_propfind(MAPS_ROOT, "infinity")
    if root is None:
        return []
    ns = {"d": "DAV:"}
    base_prefix = nc_norm(MAPS_ROOT).rstrip("/") + "/"
    entries = []
    seen = set()
    for response in root.findall("d:response", ns):
        href = response.findtext("d:href", default="", namespaces=ns)
        path = nc_norm(urllib.parse.unquote(href))
        idx = path.find("/remote.php/dav/files/")
        if idx != -1:
            after_user = path[idx + len("/remote.php/dav/files/") :]
            parts = after_user.split("/", 1)
            path = "/" + parts[1] if len(parts) == 2 else "/"
        if not path.startswith(base_prefix):
            continue
        is_dir = response.find(".//d:resourcetype/d:collection", ns) is not None
        rel = path[len(base_prefix) :].strip("/")
        if is_dir or not rel.endswith(".gpx"):
            continue
        parts = rel.split("/")
        if len(parts) == 2:
            folder, filename = parts
        elif len(parts) == 1:
            folder, filename = "", parts[0]
        else:
            continue
        slug = filename[:-4]
        if not slug or path in seen:
            continue
        seen.add(path)
        entries.append({"slug": slug, "folder": folder, "path": path})
    return sorted(entries, key=lambda item: (item["slug"], item["folder"]))


def load_map_by_slug(slug):
    if not slug:
        return None
    for entry in list_map_entries():
        if entry["slug"] == slug:
            text = nc_get(entry["path"])
            if text is not None:
                return parse_gpx(text, slug, path=entry["path"])
    return None


def list_maps():
    maps = []
    for entry in list_map_entries():
        text = nc_get(entry["path"])
        if text is None:
            continue
        try:
            maps.append(parse_gpx(text, entry["slug"], path=entry["path"]))
        except MapsError:
            continue
    return maps


def load_map(ref):
    raw = str(ref or "").strip()
    norm = nc_norm(raw)
    if norm.startswith(MAPS_ROOT.rstrip("/") + "/") and norm.endswith(".gpx"):
        text = nc_get(norm)
        if text is not None:
            slug = norm.rsplit("/", 1)[-1][:-4]
            return parse_gpx(text, slug, path=norm)
    slug = slugify(raw)
    if slug:
        data = load_map_by_slug(slug)
        if data is not None:
            return data
    wanted = normalize_text(raw)
    for data in list_maps():
        folder = (
            (data.get("path") or "").rsplit("/", 2)[-2]
            if (data.get("path") or "").count("/") >= 2
            else ""
        )
        if (
            data.get("slug") == raw
            or normalize_text(data.get("name", "")) == wanted
            or normalize_text(folder) == wanted
        ):
            return data
    raise MapsError(f"mappa non trovata: {ref} (usa list per l'elenco)")


def save_map(data):
    slug = data.get("slug") or slugify(data.get("name", ""))
    if not slug:
        raise MapsError("slug mappa non valido")
    data["slug"] = slug
    data["updated"] = now_iso()
    data.setdefault("created", data["updated"])
    data.setdefault("features", [])
    for feature in data["features"]:
        props = feature.setdefault("properties", {})
        if props.get("id"):
            feature["id"] = props["id"]
    target_path = map_path(slug, name=data.get("name"))
    old_path = data.get("path")
    nc_put(target_path, render_gpx(data))
    data["path"] = target_path
    if old_path and nc_norm(old_path) != nc_norm(target_path):
        try:
            nc_delete(old_path)
        except MapsError:
            pass


def curl_json(url, params=None, post_data=None, timeout=30):
    args = ["curl", "-fsS", "--max-time", str(timeout), "-A", UA]
    if params:
        args.append("-G")
        for key, value in params.items():
            args.extend(["--data-urlencode", f"{key}={value}"])
    if post_data:
        for key, value in post_data.items():
            args.extend(["--data-urlencode", f"{key}={value}"])
    args.append(url)
    result = subprocess.run(args, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    if result.returncode != 0:
        message = result.stderr.decode("utf-8", "replace").strip()
        raise MapsError("richiesta HTTP fallita" + (": " + message if message else ""))
    try:
        return json.loads(result.stdout.decode("utf-8", "replace"))
    except ValueError:
        raise MapsError("risposta HTTP non valida")


def nominatim_json(path, params):
    global _last_nominatim
    wait = 1.1 - (time.monotonic() - _last_nominatim)
    if wait > 0:
        time.sleep(wait)
    _last_nominatim = time.monotonic()
    try:
        return curl_json(NOMINATIM_BASE + path, params=params, timeout=30)
    except MapsError:
        return None


def parse_coords(text):
    value = str(text).strip()
    value = re.sub(r"^(geo:|loc:)\s*", "", value, flags=re.I)
    patterns = [
        r"^(-?\d{1,2}(?:\.\d+)?)\s*[,;]\s*(-?\d{1,3}(?:\.\d+)?)$",
        r"^(-?\d{1,2}(?:\.\d+)?)\s+(-?\d{1,3}(?:\.\d+)?)$",
    ]
    for pattern in patterns:
        match = re.match(pattern, value)
        if match:
            lat = float(match.group(1))
            lon = float(match.group(2))
            if -90.0 <= lat <= 90.0 and -180.0 <= lon <= 180.0:
                return lat, lon
    return None


def extract_url(text):
    value = str(text).strip()
    match = re.search(r"https?://[^\s<>\"]+", value)
    if match:
        return match.group(0).rstrip(".,;)]}")
    match = re.search(
        r"(?:(?:maps\.)?(?:www\.)?google\.[a-z.]+/maps|maps\.app\.go\.gl/|goo\.gl/maps/|g\.co/\S+)[^\s<>\"]*",
        value,
    )
    if match:
        return "https://" + match.group(0).rstrip(".,;)]}")
    return None


def curl_effective_url(url):
    args = [
        "curl",
        "-sS",
        "-L",
        "--max-time",
        "25",
        "--max-redirs",
        "10",
        "-A",
        BROWSER_UA,
        "-o",
        "/dev/null",
        "-w",
        "%{url_effective}",
        url,
    ]
    result = subprocess.run(args, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    if result.returncode != 0:
        raise MapsError("risoluzione link fallita")
    effective = result.stdout.decode("utf-8", "replace").strip()
    if not effective:
        raise MapsError("link non risolto")
    return effective


def resolve_google_url(url):
    effective = curl_effective_url(url)
    for _ in range(2):
        parsed = urllib.parse.urlparse(effective)
        host = (parsed.hostname or "").lower()
        if "consent.google." in host:
            query = urllib.parse.parse_qs(parsed.query)
            cont = query.get("continue", [None])[0]
            if cont and cont.startswith("http"):
                effective = curl_effective_url(cont)
                continue
        break
    return effective


def parse_google_url(raw):
    original = raw.strip()
    url = original
    if not re.match(r"^https?://", url, flags=re.I):
        url = "https://" + url
    host = (urllib.parse.urlparse(url).hostname or "").lower()
    if host in ("maps.app.goo.gl", "goo.gl", "g.co") or host.endswith(".goo.gl"):
        url = resolve_google_url(url)
    decoded = urllib.parse.unquote(url)
    parsed = urllib.parse.urlparse(url)
    query = urllib.parse.parse_qs(parsed.query)
    path_decoded = urllib.parse.unquote(parsed.path)
    path_match = re.search(r"/maps/(?:place|search)/([^/@]+)", path_decoded)
    path_name = path_match.group(1).replace("+", " ").strip() if path_match else ""
    bang_coords = None
    bang = re.search(r"!3d(-?\d+(?:\.\d+)?)!4d(-?\d+(?:\.\d+)?)", decoded)
    if bang:
        bang_coords = (float(bang.group(1)), float(bang.group(2)))
    at_coords = None
    at_match = re.search(r"@(-?\d+(?:\.\d+)?),(-?\d+(?:\.\d+)?)", decoded)
    if at_match:
        at_coords = (float(at_match.group(1)), float(at_match.group(2)))
    query_coords = None
    query_text = ""
    for key in ("q", "query", "ll", "center", "destination", "daddr", "sll", "saddr"):
        for value in query.get(key, []):
            coords = parse_coords(value)
            if coords and query_coords is None:
                query_coords = coords
            elif key in ("q", "query") and not query_text and value.strip():
                query_text = value.strip()
    is_search_path = "/maps/search/" in path_decoded
    if is_search_path and not bang_coords and (path_name or query_text):
        near = at_coords or query_coords
        return {
            "kind": "search",
            "query": path_name or query_text,
            "near": near,
            "source_url": original,
        }
    coords = bang_coords or at_coords or query_coords
    if coords:
        if not (-90.0 <= coords[0] <= 90.0 and -180.0 <= coords[1] <= 180.0):
            raise MapsError("coordinate non valide nel link")
        name = path_name or query_text
        if normalize_text(name) in ("maps", "google maps", "search"):
            name = ""
        return {
            "kind": "point",
            "lat": coords[0],
            "lon": coords[1],
            "name": name,
            "source_url": original,
        }
    if path_name or query_text:
        near = at_coords or query_coords
        return {
            "kind": "search",
            "query": path_name or query_text,
            "near": near,
            "source_url": original,
        }
    raise MapsError("link senza coordinate o ricerca utilizzabili")


def parse_overpass_links(url):
    parsed = urllib.parse.urlparse(url)
    query = urllib.parse.parse_qs(parsed.query)
    lat = None
    lon = None
    for key_lat, key_lon in (("mlat", "mlon"), ("lat", "lon")):
        if query.get(key_lat) and query.get(key_lon):
            try:
                lat = float(query[key_lat][0])
                lon = float(query[key_lon][0])
            except ValueError:
                lat = lon = None
            if lat is not None and lon is not None:
                break
    if lat is None or lon is None:
        fragment = urllib.parse.unquote(parsed.fragment)
        match = re.search(
            r"map=\d+(?:\.\d+)?/(-?\d+(?:\.\d+)?)/(-?\d+(?:\.\d+)?)", fragment
        )
        if match:
            lat = float(match.group(1))
            lon = float(match.group(2))
    if lat is not None and lon is not None:
        return {"kind": "point", "lat": lat, "lon": lon, "name": "", "source_url": url}
    raise MapsError("link OpenStreetMap senza coordinate utilizzabili")


def parse_url_input(url):
    host = (urllib.parse.urlparse(url).hostname or "").lower()
    if "google." in host or host.endswith("goo.gl") or host == "g.co":
        return parse_google_url(url)
    if "openstreetmap.org" in host:
        return parse_overpass_links(url)
    raise MapsError("link non supportato: usa Google Maps o coordinate")


def distance_m(lat1, lon1, lat2, lon2):
    radius = 6371000.0
    phi1 = math.radians(lat1)
    phi2 = math.radians(lat2)
    dphi = math.radians(lat2 - lat1)
    dlambda = math.radians(lon2 - lon1)
    a = (
        math.sin(dphi / 2.0) ** 2
        + math.cos(phi1) * math.cos(phi2) * math.sin(dlambda / 2.0) ** 2
    )
    return 2.0 * radius * math.asin(min(1.0, math.sqrt(a)))


def geocode_place(text):
    result = nominatim_json(
        "/search",
        {
            "q": text,
            "format": "jsonv2",
            "limit": "1",
            "accept-language": "it",
            "addressdetails": "1",
        },
    )
    if not isinstance(result, list) or not result:
        return None
    item = result[0]
    try:
        return float(item["lat"]), float(item["lon"]), item.get("display_name", text)
    except (KeyError, TypeError, ValueError):
        return None


def reverse_geocode(lat, lon):
    result = nominatim_json(
        "/reverse",
        {
            "lat": f"{lat:.7f}",
            "lon": f"{lon:.7f}",
            "format": "jsonv2",
            "zoom": "18",
            "addressdetails": "1",
            "accept-language": "it",
        },
    )
    if not isinstance(result, dict) or "error" in result:
        return None
    return result


def resolve_near(value):
    coords = parse_coords(value)
    if coords:
        return coords[0], coords[1], ""
    url = extract_url(value)
    if url:
        parsed = parse_url_input(url)
        if parsed["kind"] == "point":
            return parsed["lat"], parsed["lon"], parsed.get("name", "")
        if parsed.get("near"):
            return parsed["near"][0], parsed["near"][1], parsed.get("query", "")
        geo = geocode_place(parsed.get("query", "")) if parsed.get("query") else None
        if geo:
            return geo
        raise MapsError("luogo non trovato: " + value)
    geo = geocode_place(value)
    if not geo:
        raise MapsError("luogo non trovato: " + value)
    return geo


def make_point_from_coords(lat, lon, name=None, source="coords", source_url=None):
    reverse = reverse_geocode(lat, lon)
    display = clean_text((reverse or {}).get("display_name", ""))
    rev_name = clean_text((reverse or {}).get("name", ""))
    label = clean_text(name)
    if not label:
        if rev_name:
            label = rev_name
        elif display:
            label = display.split(",")[0].strip()
        else:
            label = f"Punto {lat:.6f}, {lon:.6f}"
    category = ""
    osm_key = ""
    if reverse:
        raw_type = clean_text(reverse.get("type", ""))
        if raw_type:
            category = (
                TAG_LABELS.get(raw_type) or raw_type.replace("_", " ").capitalize()
            )
        osm_type = str(reverse.get("osm_type") or "").lower()
        osm_id = reverse.get("osm_id")
        if osm_type in ("node", "way", "relation") and osm_id is not None:
            osm_key = f"{osm_type}/{osm_id}"
    return {
        "lat": lat,
        "lon": lon,
        "name": label,
        "address": display,
        "category": category,
        "source": source,
        "source_url": source_url,
        "osm": osm_key or None,
        "tags": {},
    }


def escape_overpass_string(value):
    return str(value).replace("\\", "\\\\").replace('"', '\\"')


def overpass_request(query):
    last_error = None
    for server in OVERPASS_SERVERS:
        try:
            response = curl_json(server, post_data={"data": query}, timeout=45)
        except MapsError as exc:
            last_error = exc
            continue
        if not isinstance(response, dict):
            last_error = MapsError("risposta Overpass non valida")
            continue
        elements = response.get("elements")
        if isinstance(elements, list):
            remark = str(response.get("remark") or "")
            if (
                not elements
                and remark
                and ("error" in remark.lower() or "timeout" in remark.lower())
            ):
                last_error = MapsError("Overpass: " + remark)
                continue
            return elements
        last_error = MapsError("risposta Overpass non valida")
    raise last_error or MapsError("Overpass non disponibile")


def build_overpass_query(selectors, regexes, lat, lon, radius, out_limit):
    parts = []
    for selector in selectors:
        parts.append(f"nwr{selector}(around:{int(radius)},{lat:.7f},{lon:.7f});")
    for regex in regexes:
        parts.append(
            f'nwr["name"~"{escape_overpass_string(regex)}",i](around:{int(radius)},{lat:.7f},{lon:.7f});'
        )
    return f"[out:json][timeout:25];({''.join(parts)});out center tags {out_limit};"


def format_osm_address(tags):
    street = " ".join(
        filter(
            None,
            [
                clean_text(tags.get("addr:street")),
                clean_text(tags.get("addr:housenumber")),
            ],
        )
    ).strip()
    city = " ".join(
        filter(
            None,
            [
                clean_text(tags.get("addr:postcode")),
                clean_text(tags.get("addr:city")),
            ],
        )
    ).strip()
    parts = [part for part in (street, city) if part]
    if not parts and tags.get("addr:full"):
        return clean_text(tags.get("addr:full"))
    return ", ".join(parts)


def poi_from_osm_element(element, fallback_category=""):
    tags = element.get("tags") or {}
    tags = {str(key): str(value) for key, value in tags.items()}
    elem_type = element.get("type")
    elem_id = element.get("id")
    if elem_type == "node":
        lat = element.get("lat")
        lon = element.get("lon")
    else:
        center = element.get("center") or {}
        lat = center.get("lat")
        lon = center.get("lon")
    if lat is None or lon is None:
        return None
    raw_category = ""
    for key in (
        "shop",
        "amenity",
        "tourism",
        "leisure",
        "railway",
        "office",
        "healthcare",
        "craft",
        "historic",
        "public_transport",
        "emergency",
    ):
        if tags.get(key):
            raw_category = tags[key]
            break
    if raw_category:
        category = (
            TAG_LABELS.get(raw_category) or raw_category.replace("_", " ").capitalize()
        )
    else:
        category = fallback_category
    name = clean_text(tags.get("name") or tags.get("brand") or tags.get("operator"))
    address = format_osm_address(tags)
    if not name:
        label = fallback_category or category or "Punto"
        short_street = " ".join(
            filter(
                None,
                [
                    clean_text(tags.get("addr:street")),
                    clean_text(tags.get("addr:housenumber")),
                ],
            )
        ).strip()
        name = f"{label} ({short_street})" if short_street else label
    selected_tags = {}
    for key, value in tags.items():
        if key.startswith("addr:") or key in (
            "operator",
            "brand",
            "opening_hours",
            "website",
            "phone",
            "ref",
            "wheelchair",
            "cuisine",
            "vending",
        ):
            selected_tags[key] = value
    osm_key = f"{elem_type}/{elem_id}" if elem_type and elem_id is not None else None
    return {
        "lat": float(lat),
        "lon": float(lon),
        "name": name,
        "address": address,
        "category": category,
        "source": "overpass",
        "source_url": None,
        "osm": osm_key,
        "tags": selected_tags,
    }


def overpass_points(selectors, regexes, center, radius, limit, fallback_category=""):
    out_limit = min(300, max(100, limit * 4))
    query = build_overpass_query(
        selectors, regexes, center[0], center[1], radius, out_limit
    )
    elements = overpass_request(query)
    items = []
    seen = set()
    for element in elements:
        if not isinstance(element, dict):
            continue
        key = (element.get("type"), element.get("id"))
        if key in seen:
            continue
        seen.add(key)
        point = poi_from_osm_element(element, fallback_category)
        if not point:
            continue
        dist = distance_m(center[0], center[1], point["lat"], point["lon"])
        if dist > radius * 1.35 + 5:
            continue
        items.append((dist, point))
    items.sort(key=lambda item: item[0])
    return [point for _, point in items[:limit]]


def nominatim_search(query, limit, center=None, radius=None):
    cap = min(limit, 40)
    params = {
        "q": query,
        "format": "jsonv2",
        "limit": str(cap),
        "addressdetails": "1",
        "extratags": "1",
        "accept-language": "it",
    }
    if center and radius:
        lat, lon = center[0], center[1]
        dlat = radius / 111320.0
        dlon = radius / (111320.0 * max(0.1, math.cos(math.radians(lat))))
        params["viewbox"] = (
            f"{lon - dlon:.6f},{lat + dlat:.6f},{lon + dlon:.6f},{lat - dlat:.6f}"
        )
        params["bounded"] = "1"
    result = nominatim_json("/search", params)
    if not isinstance(result, list):
        return []
    items = []
    seen = set()
    for item in result:
        if not isinstance(item, dict):
            continue
        try:
            lat = float(item["lat"])
            lon = float(item["lon"])
        except (KeyError, TypeError, ValueError):
            continue
        dist = distance_m(center[0], center[1], lat, lon) if center else 0.0
        if center and radius and dist > radius * 1.35 + 5:
            continue
        display = clean_text(item.get("display_name", ""))
        name = clean_text(item.get("name", ""))
        if not name:
            name = display.split(",")[0].strip() if display else "Punto"
        extra = item.get("extratags") if isinstance(item.get("extratags"), dict) else {}
        raw_type = clean_text(item.get("type", ""))
        raw_category = raw_type or clean_text(item.get("category", ""))
        category = TAG_LABELS.get(raw_category) or (
            raw_category.replace("_", " ").capitalize() if raw_category else ""
        )
        osm_key = None
        osm_type = str(item.get("osm_type") or "").lower()
        osm_id = item.get("osm_id")
        if osm_type in ("node", "way", "relation") and osm_id is not None:
            osm_key = f"{osm_type}/{osm_id}"
        selected_tags = {}
        for key, value in extra.items():
            if str(key) in (
                "operator",
                "brand",
                "opening_hours",
                "website",
                "phone",
                "ref",
                "wheelchair",
                "cuisine",
                "addr:street",
                "addr:housenumber",
                "addr:city",
                "addr:postcode",
            ):
                selected_tags[str(key)] = str(value)
        dedupe_key = osm_key or f"{lat:.5f},{lon:.5f},{normalize_text(name)}"
        if dedupe_key in seen:
            continue
        seen.add(dedupe_key)
        items.append(
            (
                dist,
                {
                    "lat": lat,
                    "lon": lon,
                    "name": name,
                    "address": display,
                    "category": category,
                    "source": "nominatim",
                    "source_url": None,
                    "osm": osm_key,
                    "tags": selected_tags,
                },
            )
        )
    if center:
        items.sort(key=lambda item: item[0])
    return [point for _, point in items[:limit]]


def category_entries():
    entries = []
    for alias, data in CATEGORY_ALIAS.items():
        if not alias:
            continue
        entries.append((alias.split(), data))
    entries.sort(key=lambda item: len(item[0]), reverse=True)
    return entries


def exact_category(query):
    return CATEGORY_ALIAS.get(normalize_text(query))


def tokenize_query(query):
    raw = re.findall(r"[0-9A-Za-zÀ-ÖØ-öø-ÿ]+", query, flags=re.UNICODE)
    norm = [normalize_text(token) for token in raw]
    return raw, norm


def find_category_in_tokens(norm_tokens):
    for alias_tokens, data in category_entries():
        size = len(alias_tokens)
        for index in range(0, len(norm_tokens) - size + 1):
            if norm_tokens[index : index + size] == alias_tokens:
                return index, index + size, data
    return None


def split_category_location(query):
    raw, norm = tokenize_query(query)
    match = find_category_in_tokens(norm)
    if not match:
        return None
    start, end, data = match
    leftover = [raw[index] for index in range(len(raw)) if not (start <= index < end)]
    while leftover and normalize_text(leftover[0]) in STOPWORDS:
        leftover.pop(0)
    location = " ".join(leftover).strip()
    return data, location or None


def search_around(query, cat, center, radius, limit):
    if cat is not None:
        points = []
        try:
            points = overpass_points(
                cat["selectors"], cat["regexes"], center, radius, limit, cat["label"]
            )
        except MapsError:
            points = []
        if points:
            return points
        points = nominatim_search(cat["primary"], limit, center, radius)
        if points:
            return points
    else:
        points = []
        try:
            points = overpass_points([], [re.escape(query)], center, radius, limit, "")
        except MapsError:
            points = []
        if points:
            return points
        found = find_category_in_tokens(tokenize_query(query)[1])
        if found:
            cat2 = found[2]
            try:
                points = overpass_points(
                    cat2["selectors"],
                    cat2["regexes"],
                    center,
                    radius,
                    limit,
                    cat2["label"],
                )
            except MapsError:
                points = []
            if points:
                return points
        points = nominatim_search(query, limit, center, radius)
        if points:
            return points
    raise MapsError("nessun risultato per: " + query)


def search_text(query, center, radius, limit):
    query = clean_text(query)
    if not query:
        raise MapsError("ricerca vuota")
    if center is None:
        exact = exact_category(query)
        if exact is not None:
            raise MapsError(
                "specifica il luogo con --near <luogo> o coordinate (es. --near 'Milano')"
            )
        split = split_category_location(query)
        if split:
            cat, location = split
            if location:
                geo = geocode_place(location)
                if geo:
                    return search_around(query, cat, (geo[0], geo[1]), radius, limit)
            else:
                raise MapsError(
                    "specifica il luogo con --near <luogo> o coordinate (es. --near 'Milano')"
                )
        points = nominatim_search(query, limit)
        if points:
            return points
        raise MapsError("nessun risultato per: " + query)
    return search_around(query, exact_category(query), center, radius, limit)


def find_points(text, near_value, radius, limit):
    text = clean_text(text)
    if not text:
        raise MapsError("input mancante")
    url = extract_url(text)
    if url:
        parsed = parse_url_input(url)
        if parsed["kind"] == "point":
            point = make_point_from_coords(
                parsed["lat"],
                parsed["lon"],
                name=parsed.get("name"),
                source="google",
                source_url=parsed.get("source_url") or url,
            )
            return [point]
        center = parsed.get("near")
        if near_value:
            near = resolve_near(near_value)
            center = (near[0], near[1])
        return search_text(parsed.get("query") or text, center, radius, limit)
    coords = parse_coords(text)
    if coords:
        return [make_point_from_coords(coords[0], coords[1], source="coords")]
    center = None
    if near_value:
        near = resolve_near(near_value)
        center = (near[0], near[1])
    return search_text(text, center, radius, limit)


def parse_cli(args, value_opts=(), flag_opts=()):
    value_opts = set(value_opts)
    flag_opts = set(flag_opts)
    positional = []
    opts = {}
    index = 0
    while index < len(args):
        token = args[index]
        if token == "--":
            positional.extend(args[index + 1 :])
            break
        if token.startswith("--"):
            if "=" in token:
                key, value = token[2:].split("=", 1)
                if key in value_opts:
                    opts[key] = value
                    index += 1
                    continue
                if key in flag_opts:
                    opts[key] = value.lower() not in ("0", "false", "no")
                    index += 1
                    continue
                raise MapsError("opzione non valida: " + token)
            key = token[2:]
            if key in flag_opts:
                opts[key] = True
                index += 1
                continue
            if key in value_opts:
                if index + 1 >= len(args):
                    raise MapsError("valore mancante per --" + key)
                opts[key] = args[index + 1]
                index += 2
                continue
            raise MapsError("opzione non valida: " + token)
        positional.append(token)
        index += 1
    return positional, opts


def int_option(opts, key, default, minimum, maximum):
    raw = opts.get(key)
    if raw is None:
        return default
    if not re.match(r"^\d+$", str(raw)):
        raise MapsError(f"valore non valido per --{key}: {raw}")
    value = int(raw)
    if not minimum <= value <= maximum:
        raise MapsError(f"--{key} deve essere tra {minimum} e {maximum}")
    return value


def feature_coords(feature):
    geometry = feature.get("geometry") or {}
    coords = geometry.get("coordinates") or []
    if len(coords) < 2:
        raise MapsError("punto senza coordinate valide")
    return float(coords[1]), float(coords[0])


def feature_id(feature):
    props = feature.get("properties") or {}
    return clean_text(props.get("id") or feature.get("id") or "")


def feature_line(feature):
    props = feature.get("properties") or {}
    lat, lon = feature_coords(feature)
    fields = [
        feature_id(feature),
        f"{lat:.6f}",
        f"{lon:.6f}",
        clean_text(props.get("name")),
        clean_text(props.get("category")),
        clean_text(props.get("address")),
        clean_text(props.get("description")),
    ]
    return "\t".join(fields)


def find_duplicate(features, point, name):
    osm = point.get("osm")
    if osm:
        for feature in features:
            if (feature.get("properties") or {}).get("osm") == osm:
                return feature
    lat = float(point["lat"])
    lon = float(point["lon"])
    wanted_name = normalize_text(name)
    for feature in features:
        try:
            flat, flon = feature_coords(feature)
        except (MapsError, ValueError, TypeError):
            continue
        dist = distance_m(lat, lon, flat, flon)
        props = feature.get("properties") or {}
        existing_name = normalize_text(props.get("name", ""))
        if (
            dist <= 15
            and wanted_name
            and existing_name
            and (
                wanted_name == existing_name
                or wanted_name in existing_name
                or existing_name in wanted_name
            )
        ):
            return feature
        if dist <= 3 and (
            not wanted_name or not existing_name or wanted_name == existing_name
        ):
            return feature
    return None


def merge_point_into_feature(feature, point, note=None):
    props = feature.setdefault("properties", {})
    changed = False
    for key in ("name", "category", "address", "source", "source_url", "osm"):
        value = clean_text(point.get(key))
        if value and not props.get(key):
            props[key] = value
            changed = True
    if point.get("tags") and not props.get("tags"):
        props["tags"] = point["tags"]
        changed = True
    if note is not None:
        note_value = clean_text(note)
        if note_value and props.get("description") != note_value:
            props["description"] = note_value
            changed = True
    return changed


def make_feature(
    point, existing_ids, name_override=None, category_override=None, note=None
):
    lat = round(float(point["lat"]), 7)
    lon = round(float(point["lon"]), 7)
    name = (
        clean_text(name_override)
        if name_override is not None
        else clean_text(point.get("name"))
    )
    if not name:
        name = "Punto"
    category = (
        clean_text(category_override)
        if category_override is not None
        else clean_text(point.get("category"))
    )
    address = clean_text(point.get("address"))
    source = clean_text(point.get("source")) or "manual"
    osm = clean_text(point.get("osm"))
    seed = osm if osm else f"{lat:.7f},{lon:.7f}|{normalize_text(name)}"
    fid = "p-" + hashlib.sha1(seed.encode("utf-8")).hexdigest()[:8]
    base = fid
    suffix = 2
    while fid in existing_ids:
        fid = f"{base}-{suffix}"
        suffix += 1
    props = {
        "id": fid,
        "name": name,
        "category": category,
        "address": address,
        "source": source,
        "added": now_iso(),
    }
    if clean_text(point.get("source_url")):
        props["source_url"] = clean_text(point.get("source_url"))
    if osm:
        props["osm"] = osm
    if note is not None and clean_text(note):
        props["description"] = clean_text(note)
    if point.get("tags"):
        props["tags"] = point["tags"]
    return {
        "type": "Feature",
        "id": fid,
        "properties": props,
        "geometry": {"type": "Point", "coordinates": [lon, lat]},
    }


def cmd_list(args):
    positional, _ = parse_cli(args)
    if positional:
        raise MapsError("uso: homelab-maps list")
    maps = sorted(list_maps(), key=lambda data: data.get("slug", ""))
    if not maps:
        print("nessuna mappa")
        return
    for data in maps:
        name = clean_text(data.get("name") or data.get("slug"))
        print(f"{data.get('slug')}\t{len(data.get('features', []))}\t{name}")


def cmd_show(args):
    positional, _ = parse_cli(args)
    if len(positional) != 1:
        raise MapsError("uso: homelab-maps show <mappa>")
    data = load_map(positional[0])
    print("mappa: " + str(data.get("slug")))
    print("nome: " + clean_text(data.get("name") or data.get("slug")))
    desc = clean_text(data.get("description"))
    if desc:
        print("descrizione: " + desc)
    features = data.get("features", [])
    print(f"punti: {len(features)}")
    updated = clean_text(data.get("updated"))
    if updated:
        print("aggiornata: " + updated)
    if not features:
        print("nessun punto")
        return
    print("id\tlat\tlon\tnome\tcategoria\tindirizzo\tnote")
    for feature in features:
        print(feature_line(feature))


def cmd_get(args):
    positional, _ = parse_cli(args)
    if len(positional) != 1:
        raise MapsError("uso: homelab-maps get <mappa>")
    data = load_map(positional[0])
    slug = data.get("slug")
    path = data.get("path") or map_path(slug, name=data.get("name"))
    text = nc_get(path)
    if text is None:
        raise MapsError("file mappa non trovato: " + str(slug) + ".gpx")
    print(text.rstrip("\n"))


def cmd_find(args):
    positional, opts = parse_cli(args, value_opts=("map",))
    if not positional:
        raise MapsError("uso: homelab-maps find <termine> [--map <mappa>]")
    term = clean_text(" ".join(positional))
    tokens = normalize_text(term).split()
    if not tokens:
        raise MapsError("termine di ricerca non valido")
    if opts.get("map"):
        maps = [load_map(opts["map"])]
    else:
        maps = list_maps()
    matches = []
    for data in maps:
        map_haystack = normalize_text(
            " ".join(
                [
                    str(data.get("name") or ""),
                    str(data.get("slug") or ""),
                    str(data.get("description") or ""),
                ]
            )
        )
        for feature in data.get("features", []):
            try:
                feature_coords(feature)
            except (MapsError, ValueError, TypeError):
                continue
            props = feature.get("properties") or {}
            pieces = [
                map_haystack,
                normalize_text(feature_id(feature)),
                normalize_text(props.get("name", "")),
                normalize_text(props.get("category", "")),
                normalize_text(props.get("address", "")),
                normalize_text(props.get("description", "")),
            ]
            tags = props.get("tags")
            if isinstance(tags, dict):
                for key, value in tags.items():
                    pieces.append(normalize_text(f"{key} {value}"))
            haystack = " ".join(pieces)
            if all(token in haystack for token in tokens):
                matches.append((str(data.get("slug")), feature))
    if not matches:
        print("nessun punto trovato")
        return
    matches.sort(
        key=lambda item: (
            item[0],
            normalize_text((item[1].get("properties") or {}).get("name", "")),
        )
    )
    for slug, feature in matches:
        print(slug + "\t" + feature_line(feature))


def cmd_create(args):
    positional, opts = parse_cli(args, value_opts=("name", "desc"))
    if not positional:
        raise MapsError(
            "uso: homelab-maps create <nome|slug> [--name <nome>] [--desc <testo>]"
        )
    raw_name = " ".join(positional).strip()
    slug = slugify(raw_name)
    if not slug:
        raise MapsError("nome mappa non valido")
    if load_map_by_slug(slug) is not None:
        raise MapsError("mappa già esistente: " + slug)
    now = now_iso()
    display_name = clean_text(opts.get("name")) or clean_text(raw_name)
    normalized_name = normalize_text(display_name)
    generic_names = {
        "mappa",
        "mappe",
        "map",
        "maps",
        "test",
        "prova",
        "nuova",
        "nuova mappa",
        "senza titolo",
        "untitled",
        "none",
    }
    if len(normalized_name) < 3 or normalized_name in generic_names:
        raise MapsError(
            "nome mappa non significativo: usa un nome descrittivo (es. 'Tabaccherie Milano Centro')"
        )
    data = {
        "type": "FeatureCollection",
        "name": display_name,
        "slug": slug,
        "description": clean_text(opts.get("desc")),
        "created": now,
        "updated": now,
        "features": [],
    }
    save_map(data)
    print(f"creata: {slug}\t{display_name}")


def cmd_search(args):
    positional, opts = parse_cli(args, value_opts=("near", "radius", "limit"))
    if not positional:
        raise MapsError(
            "uso: homelab-maps search <input> [--near <luogo>] [--radius M] [--limit N]"
        )
    radius = int_option(opts, "radius", 1000, 50, 50000)
    limit = int_option(opts, "limit", 25, 1, 100)
    points = find_points(" ".join(positional), opts.get("near"), radius, limit)
    for index, point in enumerate(points, 1):
        fields = [
            str(index),
            f"{float(point['lat']):.6f}",
            f"{float(point['lon']):.6f}",
            clean_text(point.get("name")),
            clean_text(point.get("category")),
            clean_text(point.get("address")),
        ]
        print("\t".join(fields))


def cmd_add(args):
    positional, opts = parse_cli(
        args,
        value_opts=("near", "radius", "limit", "name", "category", "note"),
    )
    if len(positional) < 2:
        raise MapsError(
            "uso: homelab-maps add <mappa> <input> [--near <luogo>] [--radius M] [--limit N] [--name <nome>] [--category <cat>] [--note <testo>]"
        )
    radius = int_option(opts, "radius", 1000, 50, 50000)
    limit = int_option(opts, "limit", 25, 1, 100)
    data = load_map(positional[0])
    points = find_points(" ".join(positional[1:]), opts.get("near"), radius, limit)
    if not points:
        raise MapsError("nessun punto da aggiungere")
    name_override = opts.get("name")
    if name_override is not None and len(points) > 1:
        raise MapsError(
            "--name richiede un singolo punto: usa --limit 1 o coordinate/link"
        )
    category_override = opts.get("category")
    note = opts.get("note")
    existing_ids = {feature_id(feature) for feature in data.get("features", [])}
    added = []
    updated = []
    present = []
    for point in points:
        point_name = (
            clean_text(name_override)
            if name_override is not None
            else clean_text(point.get("name"))
        )
        if not point_name:
            point_name = "Punto"
        duplicate = find_duplicate(data.get("features", []), point, point_name)
        if duplicate is not None:
            if merge_point_into_feature(duplicate, point, note=note):
                updated.append(duplicate)
            else:
                present.append(duplicate)
            continue
        feature = make_feature(
            point,
            existing_ids,
            name_override=name_override,
            category_override=category_override,
            note=note,
        )
        data.setdefault("features", []).append(feature)
        existing_ids.add(feature_id(feature))
        added.append(feature)
    if added or updated:
        save_map(data)
    print(
        f"aggiunti: {len(added)}, aggiornati: {len(updated)}, già presenti: {len(present)}"
    )
    for feature in added:
        print("+ " + feature_line(feature))
    for feature in updated:
        print("~ " + feature_line(feature))
    for feature in present:
        print("= " + feature_line(feature))


def cmd_remove(args):
    positional, opts = parse_cli(args, flag_opts=("confirm", "all"))
    if not positional:
        raise MapsError("uso: homelab-maps remove <mappa> <id...> [--all] --confirm")
    if not opts.get("confirm"):
        raise MapsError(
            "conferma richiesta: homelab-maps remove <mappa> <id...> [--all] --confirm"
        )
    data = load_map(positional[0])
    wanted = set(positional[1:])
    remove_all = bool(opts.get("all"))
    if not remove_all and not wanted:
        raise MapsError("specifica gli id da rimuovere o usa --all")
    removed = []
    kept = []
    for feature in data.get("features", []):
        fid = feature_id(feature)
        if remove_all or fid in wanted:
            removed.append(feature)
        else:
            kept.append(feature)
    if not removed:
        raise MapsError("nessun punto trovato con gli id indicati")
    data["features"] = kept
    save_map(data)
    print(f"rimossi: {len(removed)}")
    for feature in removed:
        print("- " + feature_line(feature))


def cmd_delete(args):
    positional, opts = parse_cli(args, flag_opts=("confirm",))
    if len(positional) != 1:
        raise MapsError("uso: homelab-maps delete <mappa> --confirm")
    if not opts.get("confirm"):
        raise MapsError("conferma richiesta: homelab-maps delete <mappa> --confirm")
    data = load_map(positional[0])
    slug = data.get("slug")
    path = data.get("path") or map_path(slug, name=data.get("name"))
    nc_delete(path)
    folder = path.rsplit("/", 1)[0]
    if nc_norm(folder) != nc_norm(MAPS_ROOT):
        listing = nc_propfind(folder, 1)
        if listing is not None and len(listing.findall("{DAV:}response")) <= 1:
            try:
                nc_delete(folder)
            except MapsError:
                pass
    print("mappa eliminata: " + str(slug))


def cmd_export(args):
    positional, _ = parse_cli(args)
    if not (1 <= len(positional) <= 2):
        raise MapsError("uso: homelab-maps export <mappa> [gpx]")
    if len(positional) == 2 and positional[1].lower() != "gpx":
        raise MapsError("formato unico: gpx")
    data = load_map(positional[0])
    slug = data.get("slug")
    path = data.get("path") or map_path(slug, name=data.get("name"))
    text = nc_get(path)
    if text is None:
        raise MapsError(f"file non trovato su Nextcloud: {slug}.gpx")
    os.makedirs(OUTDIR, exist_ok=True)
    destination = os.path.join(OUTDIR, f"{slug}.gpx")
    with open(destination, "w", encoding="utf-8") as handle:
        handle.write(text)
    print(destination)


def cmd_sync(args):
    positional, opts = parse_cli(args, value_opts=("category",))
    if len(positional) != 1:
        raise MapsError("uso: homelab-maps sync <mappa> [--category <categoria>]")
    data = load_map(positional[0])
    features = data.get("features", [])
    if not features:
        print("nessun punto da sincronizzare")
        return
    default_cat = clean_text(
        opts.get("category") or data.get("name") or data.get("slug")
    )
    existing = maps_list_favorites()
    seen = set()
    for fav in existing:
        try:
            flat = round(float(fav.get("lat")), 5)
            flng = round(float(fav.get("lng")), 5)
            fname = normalize_text(fav.get("name", ""))
            seen.add((flat, flng, fname))
        except (TypeError, ValueError):
            continue
    created = 0
    skipped = 0
    for feature in features:
        try:
            lat, lon = feature_coords(feature)
        except MapsError:
            continue
        props = feature.get("properties") or {}
        name = clean_text(props.get("name") or props.get("id") or "Punto")
        comment_parts = [
            clean_text(props.get(k))
            for k in ("address", "description")
            if clean_text(props.get(k))
        ]
        comment = " - ".join(comment_parts)
        cat = clean_text(opts.get("category") or default_cat)
        key = (round(lat, 5), round(lon, 5), normalize_text(name))
        if key in seen:
            skipped += 1
            continue
        maps_create_favorite(name=name, lat=lat, lon=lon, category=cat, comment=comment)
        seen.add(key)
        created += 1
        print(f"+ {name}\t{lat:.6f}\t{lon:.6f}\t{cat}")
    print(f"sincronizzati: {created}, già presenti: {skipped}")


USAGE = """uso: homelab-maps <comando> [argomenti]
comandi:
  list
  show <mappa>
  get <mappa>
  find <termine> [--map <mappa>]
  create <nome significativo> [--name <nome>] [--desc <testo>]
  search <input> [--near <luogo|lat,lon>] [--radius M] [--limit N]
  add <mappa> <input> [--near <luogo|lat,lon>] [--radius M] [--limit N] [--name <nome>] [--category <cat>] [--note <testo>]
  remove <mappa> <id...> [--all] --confirm
  sync <mappa> [--category <cat>]
  delete <mappa> --confirm
  export <mappa> [gpx]"""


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
        "show": cmd_show,
        "get": cmd_get,
        "find": cmd_find,
        "create": cmd_create,
        "search": cmd_search,
        "add": cmd_add,
        "remove": cmd_remove,
        "delete": cmd_delete,
        "export": cmd_export,
        "sync": cmd_sync,
    }
    handler = handlers.get(command)
    if handler is None:
        raise MapsError("comando non valido: " + command)
    handler(args)
    return 0


if __name__ == "__main__":
    try:
        sys.exit(main(sys.argv[1:]))
    except MapsError as exc:
        print("errore: " + str(exc), file=sys.stderr)
        sys.exit(1)
