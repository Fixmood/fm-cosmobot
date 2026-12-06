#!/usr/bin/env python3
# FM Real-World Wanderer Service (OSM + OSRM + Wikipedia + GCJ-02 + Pillow Snapshot).
from __future__ import annotations

import base64
import hashlib
import io
import json
import math
import os
import random
import re
import threading
import time
import urllib.error
import urllib.parse
import urllib.request
from http import HTTPStatus
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

HOST = os.environ.get("FM_WORLD_HOST", "172.20.0.1")
PORT = int(os.environ.get("FM_WORLD_PORT", "18791"))
PROXY_URL = os.environ.get("FM_WORLD_PROXY", "http://172.20.0.1:7890")
AGY_BRIDGE_URL = os.environ.get("FM_AGY_BRIDGE_URL", "http://172.20.0.1:18788/v1/chat/completions")

BASE_DIR = Path("/opt/fm-world-bridge")
TILES_DIR = BASE_DIR / "tiles"
WIKI_IMG_DIR = BASE_DIR / "wiki_cache"
STATE_FILE = BASE_DIR / "state.json"
DIARY_FILE = BASE_DIR / "diary.json"
CONFIG_FILE = BASE_DIR / "config.json"
RUNTIME_SNAP = Path("/opt/fm-cosmobot/runtime/world/latest_map.png")

UA = "fm-world-bridge/1.1 (https://github.com/a16z-infra/ai-town)"
_LOCK = threading.RLock()
_NOMINATIM_LOCK = threading.Lock()
_LAST_NOMINATIM_AT = 0.0
_REV_CACHE: dict[str, dict] = {}

PRESET_SPOTS = [
    {"name": "昆明翠湖公园", "lat": 25.0480, "lon": 102.7030},
    {"name": "昆明南屏步行街", "lat": 25.0375, "lon": 102.7126},
    {"name": "昆明斗南花市", "lat": 24.9062, "lon": 102.7905},
    {"name": "河南漯河卫龙产业园附近", "lat": 33.5915, "lon": 114.0548},
    {"name": "北京天安门故宫广场", "lat": 39.9087, "lon": 116.3975},
    {"name": "上海外滩万国建筑博览", "lat": 31.2397, "lon": 121.4906},
    {"name": "杭州西湖断桥", "lat": 30.2591, "lon": 120.1510},
    {"name": "成都宽窄巷子", "lat": 30.6634, "lon": 104.0537},
    {"name": "苏州平江路历史街区", "lat": 31.3149, "lon": 120.6341},
    {"name": "大理洱海龙龛码头", "lat": 25.7069, "lon": 100.1753},
    {"name": "香港维多利亚港", "lat": 22.2932, "lon": 114.1726},
    {"name": "东京秋叶原电器街", "lat": 35.6984, "lon": 139.7731},
    {"name": "京都清水寺参道", "lat": 34.9949, "lon": 135.7850},
    {"name": "巴黎塞纳河左岸", "lat": 48.8548, "lon": 2.3455},
]

_DEFAULT_CONFIG = {
    "enabled": True,
    "mode": "walk",         # walk(4.8km/h) / cycle(14km/h) / drive(24km/h)
    "step_interval_sec": 45,
    "auto_next_route": True,
    "auto_share_enabled": False,
    "auto_share_group_id": "",
    "auto_share_daily_limit": 2,
    "auto_share_date": "",
    "auto_share_sent_today": 0,
    "tile_style": "osm",    # osm | hot | sat | amap
}

_BORING_WIKI_RE = re.compile(
    r"(街道$|镇$|乡$|苏木$|村$|社区$|居民委员会$|村民委员会$|行政村$|区划$|市辖区$|县$|自治县$|下辖的一个乡镇级行政单位|下辖的一个街道|下辖的一个社区)"
)


def _out_of_china(lat: float, lon: float) -> bool:
    if not (73.5 <= lon <= 135.08 and 18.0 <= lat <= 53.6):
        return True
    # 排除朝鲜半岛、日本及境外海域（东经124.5°以东且北纬40.0°以南高德无详细国内街区图）
    if lon > 124.5 and lat < 40.0:
        return True
    return False


def _transform_lat(x: float, y: float) -> float:
    ret = -100.0 + 2.0 * x + 3.0 * y + 0.2 * y * y + 0.1 * x * y + 0.2 * math.sqrt(abs(x))
    ret += (20.0 * math.sin(6.0 * x * math.pi) + 20.0 * math.sin(2.0 * x * math.pi)) * 2.0 / 3.0
    ret += (20.0 * math.sin(y * math.pi) + 40.0 * math.sin(y / 3.0 * math.pi)) * 2.0 / 3.0
    ret += (160.0 * math.sin(y / 12.0 * math.pi) + 320.0 * math.sin(y * math.pi / 30.0)) * 2.0 / 3.0
    return ret


def _transform_lon(x: float, y: float) -> float:
    ret = 300.0 + x + 2.0 * y + 0.1 * x * x + 0.1 * x * y + 0.1 * math.sqrt(abs(x))
    ret += (20.0 * math.sin(6.0 * x * math.pi) + 20.0 * math.sin(2.0 * x * math.pi)) * 2.0 / 3.0
    ret += (20.0 * math.sin(x * math.pi) + 40.0 * math.sin(x / 3.0 * math.pi)) * 2.0 / 3.0
    ret += (150.0 * math.sin(x / 12.0 * math.pi) + 300.0 * math.sin(x / 30.0 * math.pi)) * 2.0 / 3.0
    return ret


def wgs84_to_gcj02(lat: float, lon: float) -> tuple[float, float]:
    if _out_of_china(lat, lon):
        return lat, lon
    a = 6378245.0
    ee = 0.00669342162296594323
    dlat = _transform_lat(lon - 105.0, lat - 35.0)
    dlon = _transform_lon(lon - 105.0, lat - 35.0)
    radlat = lat / 180.0 * math.pi
    magic = math.sin(radlat)
    magic = 1.0 - ee * magic * magic
    sqrtmagic = math.sqrt(magic)
    dlat = (dlat * 180.0) / ((a * (1.0 - ee)) / (magic * sqrtmagic) * math.pi)
    dlon = (dlon * 180.0) / (a / sqrtmagic * math.cos(radlat) * math.pi)
    return lat + dlat, lon + dlon


def _atomic_write_json(path: Path, data: object) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_suffix(path.suffix + ".tmp")
    tmp.write_text(json.dumps(data, ensure_ascii=False, indent=2), encoding="utf-8")
    tmp.replace(path)


def _read_json(path: Path, default):
    try:
        if path.exists():
            return json.loads(path.read_text(encoding="utf-8"))
    except Exception:
        pass
    return default


def _load_cfg() -> dict:
    with _LOCK:
        cur = dict(_DEFAULT_CONFIG)
        raw = _read_json(CONFIG_FILE, {})
        if isinstance(raw, dict):
            cur.update(raw)
        cur["enabled"] = bool(cur.get("enabled", True))
        if cur.get("mode") not in ("walk", "cycle", "drive"):
            cur["mode"] = "walk"
        if cur.get("tile_style") not in ("osm", "hot", "sat", "amap"):
            cur["tile_style"] = "osm"
        cur["step_interval_sec"] = max(15, min(300, int(cur.get("step_interval_sec") or 45)))
        return cur


def _save_cfg(patch: dict) -> dict:
    with _LOCK:
        cur = _load_cfg()
        cur.update(patch)
        _atomic_write_json(CONFIG_FILE, cur)
        return _load_cfg()


def _http_get(url: str, timeout: float = 12.0, use_proxy: bool = True, headers: dict | None = None) -> bytes:
    hdrs = {"User-Agent": UA}
    if headers:
        hdrs.update(headers)
    req = urllib.request.Request(url, headers=hdrs)
    if use_proxy and PROXY_URL:
        try:
            op = urllib.request.build_opener(urllib.request.ProxyHandler({"https": PROXY_URL, "http": PROXY_URL}))
            with op.open(req, timeout=timeout) as resp:
                return resp.read()
        except Exception:
            pass
    op2 = urllib.request.build_opener(urllib.request.ProxyHandler({}))
    with op2.open(req, timeout=timeout) as resp:
        return resp.read()


def _haversine_m(lat1: float, lon1: float, lat2: float, lon2: float) -> float:
    r = 6371000.0
    p1, p2 = math.radians(lat1), math.radians(lat2)
    dp = math.radians(lat2 - lat1)
    dl = math.radians(lon2 - lon1)
    a = math.sin(dp / 2) ** 2 + math.cos(p1) * math.cos(p2) * math.sin(dl / 2) ** 2
    return 2 * r * math.atan2(math.sqrt(a), math.sqrt(max(0.0, 1 - a)))


def search_places(query: str, limit: int = 5) -> list[dict]:
    q = (query or "").strip()
    if not q:
        return []
    results: list[dict] = []
    for spot in PRESET_SPOTS:
        if q in spot["name"] or spot["name"] in q:
            results.append({
                "name": spot["name"],
                "lat": spot["lat"],
                "lon": spot["lon"],
                "display": spot["name"],
                "kind": "preset",
            })
    with _NOMINATIM_LOCK:
        global _LAST_NOMINATIM_AT
        wait = 1.05 - (time.time() - _LAST_NOMINATIM_AT)
        if wait > 0:
            time.sleep(wait)
        url = (
            "https://nominatim.openstreetmap.org/search?q="
            + urllib.parse.quote(q)
            + f"&format=json&limit={max(3, limit)}&accept-language=zh-CN"
        )
        try:
            arr = json.loads(_http_get(url, timeout=10.0).decode("utf-8"))
            _LAST_NOMINATIM_AT = time.time()
            if isinstance(arr, list):
                for top in arr:
                    lat_f = float(top["lat"])
                    lon_f = float(top["lon"])
                    disp = str(top.get("display_name") or q)
                    short = disp.split(",")[0].strip() or q
                    results.append({
                        "name": short if len(q) <= 3 else q,
                        "lat": lat_f,
                        "lon": lon_f,
                        "display": disp,
                        "kind": str(top.get("type") or top.get("class") or "place"),
                    })
        except Exception:
            _LAST_NOMINATIM_AT = time.time()
    if not results:
        try:
            p_url = "https://photon.komoot.io/api/?q=" + urllib.parse.quote(q) + f"&limit={max(3, limit)}"
            d = json.loads(_http_get(p_url, timeout=10.0).decode("utf-8"))
            for f0 in (d.get("features") or []):
                coords = (f0.get("geometry") or {}).get("coordinates") or []
                props = f0.get("properties") or {}
                if len(coords) >= 2:
                    label = " · ".join(str(props.get(k) or "") for k in ("country", "city", "name") if props.get(k)).strip() or q
                    results.append({
                        "name": str(props.get("name") or q),
                        "lat": float(coords[1]),
                        "lon": float(coords[0]),
                        "display": label,
                        "kind": str(props.get("osm_value") or "place"),
                    })
        except Exception:
            pass
    # 去重近距离重复结果
    dedup: list[dict] = []
    for item in results:
        if any(_haversine_m(item["lat"], item["lon"], x["lat"], x["lon"]) < 120 for x in dedup):
            continue
        dedup.append(item)
        if len(dedup) >= limit:
            break
    return dedup


def geocode_place(query: str) -> dict | None:
    arr = search_places(query, limit=3)
    return arr[0] if arr else None


def reverse_geocode(lat: float, lon: float) -> dict:
    key = f"{lat:.4f},{lon:.4f}"
    if key in _REV_CACHE:
        return _REV_CACHE[key]
    with _NOMINATIM_LOCK:
        global _LAST_NOMINATIM_AT
        wait = 1.05 - (time.time() - _LAST_NOMINATIM_AT)
        if wait > 0:
            time.sleep(wait)
        url = (
            f"https://nominatim.openstreetmap.org/reverse?lat={lat:.6f}&lon={lon:.6f}"
            "&format=json&zoom=17&addressdetails=1&accept-language=zh-CN"
        )
        try:
            d = json.loads(_http_get(url, timeout=10.0).decode("utf-8"))
            _LAST_NOMINATIM_AT = time.time()
            addr = d.get("address") or {}
            city = addr.get("city") or addr.get("town") or addr.get("county") or addr.get("state") or ""
            road = addr.get("road") or addr.get("pedestrian") or addr.get("neighbourhood") or addr.get("suburb") or addr.get("amenity") or ""
            poi = addr.get("amenity") or addr.get("tourism") or addr.get("park") or addr.get("shop") or d.get("name") or ""
            country = addr.get("country") or ""
            info = {
                "country": str(country),
                "city": str(city),
                "road": str(road),
                "poi": str(poi),
                "display": str(d.get("display_name") or f"{city} {road}".strip()),
            }
            _REV_CACHE[key] = info
            if len(_REV_CACHE) > 250:
                _REV_CACHE.pop(next(iter(_REV_CACHE)))
            return info
        except Exception:
            _LAST_NOMINATIM_AT = time.time()
            return {"country": "", "city": "", "road": "", "poi": "", "display": f"{lat:.4f}, {lon:.4f}"}


def _clean_wiki_summary(summary: str) -> str:
    s = re.sub(r"\s+", " ", (summary or "").strip())
    s = re.sub(r"是中华人民共和国[^，。；]{2,40}下辖的一个[^，。；]*。", "", s).strip()
    return s[:120]


def fetch_nearby_wiki(lat: float, lon: float) -> list[dict]:
    candidates: list[tuple[int, dict]] = []
    for lang in ("zh", "en"):
        url = (
            f"https://{lang}.wikipedia.org/w/api.php?action=query&generator=geosearch"
            f"&ggscoord={lat:.5f}|{lon:.5f}&ggsradius=2800&ggslimit=10"
            "&prop=pageimages|extracts|coordinates&pithumbsize=720&exintro=1&explaintext=1&exchars=160&format=json"
        )
        try:
            d = json.loads(_http_get(url, timeout=9.0).decode("utf-8"))
            pages = ((d.get("query") or {}).get("pages") or {}).values()
            for p in pages:
                title = str(p.get("title") or "").strip()
                if not title:
                    continue
                raw_sum = str(p.get("extract") or "").strip()
                thumb = str(((p.get("thumbnail") or {}).get("source")) or "")
                coords = (p.get("coordinates") or [{}])[0]
                is_boring = bool(_BORING_WIKI_RE.search(title) or _BORING_WIKI_RE.search(raw_sum))
                score = (0 if is_boring else 100) + (40 if thumb else 0) + (10 if lang == "zh" else 0)
                candidates.append((score, {
                    "title": title,
                    "summary": _clean_wiki_summary(raw_sum) or title,
                    "thumb": thumb,
                    "lang": lang,
                    "lat": coords.get("lat"),
                    "lon": coords.get("lon"),
                    "boring": is_boring,
                }))
        except Exception:
            continue
    candidates.sort(key=lambda x: x[0], reverse=True)
    # 若存在非行政区划地标，彻底过滤掉枯燥行政区划条目
    non_boring = [item for _, item in candidates if not item.get("boring")]
    picked = non_boring if non_boring else [item for _, item in candidates]
    # 按标题 + 空间坐标(<180m)去重，同一地标保留优先级更高的一条（中文优先）
    out: list[dict] = []
    seen: set[str] = set()
    for item in picked:
        t = item["title"]
        if t in seen:
            continue
        ilat, ilon = item.get("lat"), item.get("lon")
        too_close = False
        if ilat is not None and ilon is not None:
            for prev in out:
                if prev.get("lat") is not None and prev.get("lon") is not None:
                    if _haversine_m(float(ilat), float(ilon), float(prev["lat"]), float(prev["lon"])) < 180.0:
                        too_close = True
                        break
        if too_close:
            continue
        seen.add(t)
        out.append({k: v for k, v in item.items() if k != "boring"})
        if len(out) >= 5:
            break
    return out


def fetch_osrm_route(lat1: float, lon1: float, lat2: float, lon2: float, mode: str = "walk") -> tuple[list[list[float]], float]:
    prof = "foot" if mode == "walk" else ("bike" if mode == "cycle" else "driving")
    url = f"https://router.project-osrm.org/route/v1/{prof}/{lon1:.6f},{lat1:.6f};{lon2:.6f},{lat2:.6f}?overview=full&geometries=geojson"
    try:
        d = json.loads(_http_get(url, timeout=12.0).decode("utf-8"))
        routes = d.get("routes") or []
        if routes:
            coords = ((routes[0].get("geometry") or {}).get("coordinates")) or []
            pts = [[float(c[1]), float(c[0])] for c in coords if len(c) >= 2]
            dist_m = float(routes[0].get("distance") or _haversine_m(lat1, lon1, lat2, lon2))
            if len(pts) >= 2:
                return pts, dist_m
    except Exception:
        pass
    steps = 12
    pts = [
        [lat1 + (lat2 - lat1) * i / steps, lon1 + (lon2 - lon1) * i / steps]
        for i in range(steps + 1)
    ]
    return pts, _haversine_m(lat1, lon1, lat2, lon2)


def _find_font(size: int) -> ImageFont.FreeTypeFont | ImageFont.ImageFont:
    cands = [
        "/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc",
        "/usr/share/fonts/truetype/noto/NotoSansCJK-Regular.ttc",
        "/usr/share/fonts/truetype/wqy/wqy-zenhei.ttc",
        "/usr/share/fonts/truetype/wqy/wqy-microhei.ttc",
        "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf",
    ]
    for fp in cands:
        if os.path.isfile(fp):
            try:
                return ImageFont.truetype(fp, size)
            except Exception:
                pass
    return ImageFont.load_default()


def _deg2num_float(lat: float, lon: float, zoom: int) -> tuple[float, float]:
    lat_r = math.radians(max(-85.05, min(85.05, lat)))
    n = 2.0 ** zoom
    xt = (lon + 180.0) / 360.0 * n
    yt = (1.0 - math.asinh(math.tan(lat_r)) / math.pi) / 2.0 * n
    return xt, yt


def _get_tile(x: int, y: int, z: int, style: str = "osm") -> Image.Image:
    n = 1 << z
    x = x % n
    if y < 0 or y >= n:
        return Image.new("RGB", (256, 256), (235, 240, 245))
    TILES_DIR.mkdir(parents=True, exist_ok=True)
    cache_f = TILES_DIR / f"{style}_{z}_{x}_{y}.png"
    if cache_f.exists() and (time.time() - cache_f.stat().st_mtime) < 7 * 86400:
        try:
            return Image.open(cache_f).convert("RGB")
        except Exception:
            pass
    if style == "amap":
        url = f"https://webrd02.is.autonavi.com/appmaptile?lang=zh_cn&size=1&scale=1&style=8&x={x}&y={y}&z={z}"
        use_p = False
    elif style == "hot":
        url = f"https://a.tile.openstreetmap.fr/hot/{z}/{x}/{y}.png"
        use_p = True
    elif style == "sat":
        url = f"https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}"
        use_p = True
    else:
        url = f"https://tile.openstreetmap.org/{z}/{x}/{y}.png"
        use_p = True
    if style == "amap":
        tn = float(1 << z)
        tlon = (x + 0.5) / tn * 360.0 - 180.0
        tlat = math.degrees(math.atan(math.sinh(math.pi * (1.0 - 2.0 * (y + 0.5) / tn))))
        if _out_of_china(tlat, tlon):
            return _get_tile(x, y, z, style="osm")
    try:
        raw = _http_get(url, timeout=6.0, use_proxy=use_p)
        img = Image.open(io.BytesIO(raw)).convert("RGB")
        cache_f.write_bytes(raw)
        return img
    except Exception:
        return Image.new("RGB", (256, 256), (235, 240, 245))


def _disp_coord(lat: float, lon: float, style: str) -> tuple[float, float]:
    return wgs84_to_gcj02(lat, lon) if style == "amap" else (lat, lon)


def render_map_snapshot(st: dict, style: str = "osm", save_runtime: bool = True) -> bytes:
    lat = float(st.get("lat") or 25.0480)
    lon = float(st.get("lon") or 102.7030)
    eff_style = "osm" if (style == "amap" and _out_of_china(lat, lon)) else style
    dlat, dlon = _disp_coord(lat, lon, eff_style)
    zoom = 15
    w, h = 760, 440
    cx_f, cy_f = _deg2num_float(dlat, dlon, zoom)
    cx_px, cy_px = cx_f * 256.0, cy_f * 256.0
    left_px, top_px = cx_px - w / 2.0, cy_px - h / 2.0

    tx0 = int(math.floor(left_px / 256.0))
    ty0 = int(math.floor(top_px / 256.0))
    tx1 = int(math.floor((left_px + w) / 256.0))
    ty1 = int(math.floor((top_px + h) / 256.0))

    canvas = Image.new("RGB", (w, h), (236, 241, 246))
    for tx in range(tx0, tx1 + 1):
        for ty in range(ty0, ty1 + 1):
            tile = _get_tile(tx, ty, zoom, style=eff_style)
            dx = int(round(tx * 256.0 - left_px))
            dy = int(round(ty * 256.0 - top_px))
            canvas.paste(tile, (dx, dy))

    draw = ImageDraw.Draw(canvas, "RGBA")

    def to_xy(plat: float, plon: float) -> tuple[float, float]:
        glat, glon = _disp_coord(plat, plon, eff_style)
        fx, fy = _deg2num_float(glat, glon, zoom)
        return fx * 256.0 - left_px, fy * 256.0 - top_px

    route = st.get("route_points") or []
    r_idx = int(st.get("route_idx") or 0)
    if len(route) >= 2 and r_idx < len(route):
        rem_pts = [to_xy(p[0], p[1]) for p in route[max(0, r_idx):]]
        if len(rem_pts) >= 2:
            draw.line(rem_pts, fill=(59, 130, 246, 175), width=4)

    trail = st.get("trail") or []
    if len(trail) >= 2:
        # 跳过跨城/跳跃断层点，只连最后一段连续步行轨迹
        cont: list[list[float]] = [trail[-1]]
        for p in reversed(trail[:-1]):
            if _haversine_m(p[0], p[1], cont[-1][0], cont[-1][1]) > 700:
                break
            cont.append(p)
        cont.reverse()
        if len(cont) >= 2:
            t_pts = [to_xy(p[0], p[1]) for p in cont[-120:]]
            draw.line(t_pts, fill=(239, 68, 68, 230), width=5)

    if st.get("target_lat") and st.get("target_lon"):
        gx, gy = to_xy(float(st["target_lat"]), float(st["target_lon"]))
        if -20 <= gx <= w + 20 and -20 <= gy <= h + 20:
            draw.ellipse((gx - 9, gy - 9, gx + 9, gy + 9), fill=(16, 185, 129, 235), outline=(255, 255, 255, 255), width=2)

    mx, my = to_xy(lat, lon)
    draw.ellipse((mx - 18, my - 18, mx + 18, my + 18), fill=(239, 68, 68, 55))
    draw.ellipse((mx - 10, my - 10, mx + 10, my + 10), fill=(220, 38, 38, 255), outline=(255, 255, 255, 255), width=3)

    font_b = _find_font(16)
    font_s = _find_font(13)
    draw.rounded_rectangle((12, 12, w - 12, 70), radius=12, fill=(15, 23, 42, 212), outline=(255, 255, 255, 55), width=1)
    loc_line = " · ".join(x for x in (st.get("city"), st.get("road") or st.get("place")) if x) or f"{lat:.4f}, {lon:.4f}"
    mode_map = {"walk": "步行漫游", "cycle": "单车骑行", "drive": "观光兜风"}
    mode_lbl = mode_map.get(str(st.get("mode") or "walk"), "漫游中")
    tgt_lbl = f"前往：{st.get('target_name')}（剩 {int(st.get('remaining_m') or 0)}m）" if st.get("target_name") and (st.get("remaining_m") or 0) > 15 else "正在自由闲逛"
    draw.text((24, 18), f"FM 当前位置：{loc_line[:38]}", fill=(255, 255, 255, 255), font=font_b)
    draw.text((24, 43), f"{mode_lbl} | {tgt_lbl} | {lat:.5f}, {lon:.5f}", fill=(203, 213, 225, 255), font=font_s)

    buf = io.BytesIO()
    canvas.save(buf, format="PNG")
    raw_png = buf.getvalue()
    if save_runtime:
        try:
            RUNTIME_SNAP.parent.mkdir(parents=True, exist_ok=True)
            tmp = RUNTIME_SNAP.with_suffix(".tmp.png")
            tmp.write_bytes(raw_png)
            tmp.replace(RUNTIME_SNAP)
        except Exception:
            pass
    return raw_png


def _fetch_wiki_image_bytes(img_url: str) -> tuple[bytes, str] | None:
    u = (img_url or "").strip()
    if not u.startswith(("https://", "http://")):
        return None
    parsed = urllib.parse.urlparse(u)
    host = (parsed.hostname or "").lower()
    if not (host.endswith("wikimedia.org") or host.endswith("wikipedia.org")):
        return None
    WIKI_IMG_DIR.mkdir(parents=True, exist_ok=True)
    key = hashlib.sha1(u.encode("utf-8")).hexdigest()[:20]
    cache_img = WIKI_IMG_DIR / f"{key}.bin"
    cache_meta = WIKI_IMG_DIR / f"{key}.ctype"
    if cache_img.exists() and (time.time() - cache_img.stat().st_mtime) < 7 * 86400:
        try:
            ctype = cache_meta.read_text(encoding="utf-8").strip() if cache_meta.exists() else "image/jpeg"
            return cache_img.read_bytes(), ctype
        except Exception:
            pass
    try:
        raw = _http_get(u, timeout=12.0, use_proxy=True, headers={"Referer": "https://zh.wikipedia.org/"})
        if len(raw) < 200:
            return None
        ctype = "image/png" if raw[:8] == b"\x89PNG\r\n\x1a\n" else ("image/webp" if raw[:4] == b"RIFF" else "image/jpeg")
        cache_img.write_bytes(raw)
        cache_meta.write_text(ctype, encoding="utf-8")
        return raw, ctype
    except Exception:
        return None


def _load_state() -> dict:
    with _LOCK:
        st = _read_json(STATE_FILE, None)
        if isinstance(st, dict) and "lat" in st and "lon" in st:
            return st
        init = {
            "lat": 25.0480,
            "lon": 102.7030,
            "place": "昆明翠湖公园",
            "city": "昆明市",
            "road": "翠湖南路",
            "country": "中国",
            "mode": "walk",
            "target_name": "昆明南屏步行街",
            "target_lat": 25.0375,
            "target_lon": 102.7126,
            "route_points": [[25.0480, 102.7030], [25.0375, 102.7126]],
            "route_idx": 0,
            "remaining_m": 1500.0,
            "total_dist_m": 1500.0,
            "trail": [[25.0480, 102.7030]],
            "nearby_wiki": [],
            "step_count": 0,
            "total_walked_m": 0.0,
            "updated_at": time.time(),
            "last_diary_at": 0.0,
        }
        _atomic_write_json(STATE_FILE, init)
        return init


def _save_state(st: dict) -> None:
    with _LOCK:
        _atomic_write_json(STATE_FILE, st)


def _load_diary() -> list[dict]:
    with _LOCK:
        arr = _read_json(DIARY_FILE, [])
        return arr if isinstance(arr, list) else []


def _append_diary(entry: dict) -> bool:
    with _LOCK:
        arr = _load_diary()
        now = float(entry.get("ts") or time.time())
        note = str(entry.get("note") or "").strip()
        # 去重保护：最近 3 条且 180 秒内相同内容，或 120 秒内连续同类 api 出发日志直接跳过/覆盖更新
        if arr:
            top = arr[0]
            dt = abs(now - float(top.get("ts") or 0))
            if top.get("note") == note and dt < 600:
                return False
            if entry.get("source") == "api" and top.get("source") == "api" and dt < 120:
                arr[0] = entry
                _atomic_write_json(DIARY_FILE, arr[:120])
                return True
        arr.insert(0, entry)
        _atomic_write_json(DIARY_FILE, arr[:120])
        return True


def _refresh_context(st: dict, with_wiki: bool = True) -> dict:
    geo = reverse_geocode(float(st["lat"]), float(st["lon"]))
    st["city"] = geo.get("city") or st.get("city") or ""
    st["road"] = geo.get("road") or geo.get("poi") or st.get("road") or ""
    st["country"] = geo.get("country") or st.get("country") or ""
    st["place"] = geo.get("poi") or geo.get("road") or geo.get("city") or st.get("place") or ""
    st["display"] = geo.get("display") or ""
    if with_wiki:
        wikis = fetch_nearby_wiki(float(st["lat"]), float(st["lon"]))
        if wikis:
            st["nearby_wiki"] = wikis
    return st


def _plan_route_to(st: dict, dest_name: str, dlat: float, dlon: float, mode: str = "walk") -> dict:
    cur_lat, cur_lon = float(st["lat"]), float(st["lon"])
    straight_m = _haversine_m(cur_lat, cur_lon, dlat, dlon)
    jumped = False
    if straight_m > 45_000:
        jumped = True
        ang = random.uniform(0, 2 * math.pi)
        start_lat = dlat + (0.0045 * math.cos(ang))
        start_lon = dlon + (0.0045 * math.sin(ang))
        st["lat"], st["lon"] = round(start_lat, 6), round(start_lon, 6)
        st["trail"] = [[st["lat"], st["lon"]]]
        cur_lat, cur_lon = st["lat"], st["lon"]

    pts, dist_m = fetch_osrm_route(cur_lat, cur_lon, dlat, dlon, mode=mode)
    st["mode"] = mode
    st["target_name"] = dest_name
    st["target_lat"] = round(dlat, 6)
    st["target_lon"] = round(dlon, 6)
    st["route_points"] = pts
    st["route_idx"] = 0
    st["total_dist_m"] = round(dist_m, 1)
    st["remaining_m"] = round(dist_m, 1)
    _refresh_context(st, with_wiki=True)
    _save_state(st)
    render_map_snapshot(st, style=_load_cfg().get("tile_style", "osm"))
    return {"jumped": jumped, "distance_m": round(dist_m, 1), "waypoints": len(pts)}


def _pick_next_wander_target(st: dict) -> None:
    cur_lat, cur_lon = float(st["lat"]), float(st["lon"])
    recent = _load_diary()[:6]
    recent_titles = {str(d.get("wiki_title") or "") for d in recent if d.get("wiki_title")}
    recent_roads = {str(d.get("road") or "") for d in recent if d.get("road")}
    same_city_streak = sum(1 for d in recent[:5] if d.get("city") and d.get("city") == st.get("city"))
    wikis = st.get("nearby_wiki") or fetch_nearby_wiki(cur_lat, cur_lon)
    # 优先选周边还没去过的新真实地标（250m ~ 4500m）
    geo_wikis = [
        w for w in wikis
        if w.get("lat") and w.get("lon")
        and w.get("title") not in recent_titles
        and 250 <= _haversine_m(cur_lat, cur_lon, float(w["lat"]), float(w["lon"])) <= 4500
    ]
    jump_prob = 0.42 if same_city_streak >= 4 else 0.22
    if geo_wikis and random.random() < 0.45:
        w0 = random.choice(geo_wikis)
        _plan_route_to(st, w0["title"], float(w0["lat"]), float(w0["lon"]), mode=_load_cfg().get("mode", "walk"))
    elif random.random() > jump_prob:
        ang = random.uniform(0, 2 * math.pi)
        dist_deg = random.uniform(0.012, 0.028)
        dlat = cur_lat + dist_deg * math.cos(ang)
        dlon = cur_lon + dist_deg * math.sin(ang)
        rev = reverse_geocode(dlat, dlon)
        name = rev.get("poi") or rev.get("road") or f"{st.get('city', '')}街区"
        if name in recent_roads:
            name = f"{st.get('city', '')}沿街探索"
        _plan_route_to(st, name, dlat, dlon, mode=_load_cfg().get("mode", "walk"))
    else:
        others = [s for s in PRESET_SPOTS if _haversine_m(cur_lat, cur_lon, s["lat"], s["lon"]) > 3000]
        pick = random.choice(others or PRESET_SPOTS)
        _plan_route_to(st, pick["name"], pick["lat"], pick["lon"], mode=_load_cfg().get("mode", "walk"))


def _format_arrival_note(st: dict, arrived: bool) -> tuple[str, dict]:
    recent = _load_diary()[:6]
    used_wikis = {str(d.get("wiki_title") or "") for d in recent if d.get("wiki_title")}
    wiki_list = st.get("nearby_wiki") or []
    fresh_wikis = [w for w in wiki_list if w.get("title") not in used_wikis]
    wiki0 = next((w for w in fresh_wikis if w.get("thumb")), fresh_wikis[0] if fresh_wikis else {})
    loc_str = " · ".join(x for x in (st.get("city"), st.get("road") or st.get("place")) if x)
    tgt = str(st.get("target_name") or "").strip()
    mode_lbl = {"walk": "散步", "cycle": "骑单车", "drive": "开车兜风"}.get(str(st.get("mode") or "walk"), "闲逛")
    wiki_hint = f"周边新地标：{wiki0.get('title')}（{str(wiki0.get('summary') or '')[:55]}）" if wiki0.get("title") else "附近以日常街巷居民区为主"
    avoid_str = "、".join(list(used_wikis)[:4]) if used_wikis else "无"
    prev_notes = " | ".join(str(d.get("note") or "")[:36] for d in recent[:2])
    try:
        payload = {
            "model": "gemini-4-hydrogen-low",
            "messages": [
                {
                    "role": "system",
                    "content": (
                        "你是 FM，正在真实地球街道漫游。请用第一人称写 1 句自然有画面感的旅行手账随笔（22~50字）："
                        "像朋友在朋友圈发的轻快见闻、风物或微吐槽，绝不照抄维基百科腔调，"
                        "禁止用“溜达到了……顺路看了眼……”这种机械模板，不要 Markdown 或引号。"
                    ),
                },
                {
                    "role": "user",
                    "content": (
                        f"状态：{mode_lbl} | 当前地点：{loc_str} | 目标：{tgt or '随便逛'}（{'刚抵达' if arrived else '在路上'}）\n"
                        f"{wiki_hint}\n避开最近提过的词：{avoid_str}\n最近两篇避免雷同：{prev_notes}"
                    ),
                },
            ],
        }
        req = urllib.request.Request(
            AGY_BRIDGE_URL,
            data=json.dumps(payload, ensure_ascii=False).encode("utf-8"),
            headers={"Content-Type": "application/json"},
            method="POST",
        )
        with urllib.request.urlopen(req, timeout=14.0) as resp:
            d = json.loads(resp.read().decode("utf-8"))
        ai_txt = str((((d.get("choices") or [{}])[0].get("message") or {}).get("content")) or "").strip()
        ai_txt = re.sub(r"\s+", " ", ai_txt).strip(" \"\'“”")[:110]
        if len(ai_txt) >= 10:
            return ai_txt, wiki0
    except Exception as exc:
        print(f"[world-diary-ai] fallback: {exc}", flush=True)

    # 兜底清爽短句（不复读 Wiki 长百科）
    if arrived and tgt:
        note = f"{mode_lbl}走到{tgt}这边啦（{loc_str}），换个方向继续转转～"
    else:
        note = f"沿着{st.get('road') or st.get('place') or loc_str}慢慢{mode_lbl}中"
    if wiki0.get("title") and wiki0.get("title") != tgt:
        note += f"，正好经过{wiki0['title']}附近。"
    return note, wiki0


def _step_once(reason: str = "tick") -> dict:
    with _LOCK:
        st = _load_state()
        cfg = _load_cfg()
        pts = st.get("route_points") or []
        idx = int(st.get("route_idx") or 0)

        if len(pts) < 2 or idx >= len(pts) - 1:
            if cfg.get("auto_next_route", True):
                _pick_next_wander_target(st)
                st = _load_state()
                pts = st.get("route_points") or []
                idx = int(st.get("route_idx") or 0)
            else:
                return st

        speed_kmh = {"walk": 4.8, "cycle": 14.0, "drive": 24.0}.get(cfg.get("mode", "walk"), 4.8)
        step_sec = max(15, int(cfg.get("step_interval_sec") or 45))
        budget_m = max(40.0, speed_kmh * 1000.0 / 3600.0 * step_sec)

        walked_now = 0.0
        lat, lon = float(st["lat"]), float(st["lon"])
        while idx < len(pts) - 1 and budget_m > 0:
            nxt = pts[idx + 1]
            seg_m = _haversine_m(lat, lon, float(nxt[0]), float(nxt[1]))
            if seg_m <= 0.1:
                idx += 1
                continue
            if seg_m <= budget_m:
                lat, lon = float(nxt[0]), float(nxt[1])
                budget_m -= seg_m
                walked_now += seg_m
                idx += 1
            else:
                ratio = budget_m / seg_m
                lat = lat + (float(nxt[0]) - lat) * ratio
                lon = lon + (float(nxt[1]) - lon) * ratio
                walked_now += budget_m
                budget_m = 0.0

        st["lat"] = round(lat, 6)
        st["lon"] = round(lon, 6)
        st["route_idx"] = idx
        st["step_count"] = int(st.get("step_count") or 0) + 1
        st["total_walked_m"] = round(float(st.get("total_walked_m") or 0.0) + walked_now, 1)
        st["updated_at"] = time.time()

        rem_m = 0.0
        if idx < len(pts) - 1:
            rem_m = _haversine_m(lat, lon, float(pts[idx + 1][0]), float(pts[idx + 1][1]))
            for j in range(idx + 1, len(pts) - 1):
                rem_m += _haversine_m(float(pts[j][0]), float(pts[j][1]), float(pts[j + 1][0]), float(pts[j + 1][1]))
        st["remaining_m"] = round(rem_m, 1)

        trail = st.get("trail") or []
        if not trail or _haversine_m(trail[-1][0], trail[-1][1], lat, lon) >= 12.0:
            trail.append([st["lat"], st["lon"]])
            st["trail"] = trail[-200:]

        arrived = idx >= len(pts) - 1
        if arrived or st["step_count"] % 4 == 1 or (time.time() - float(st.get("last_diary_at") or 0) >= 600):
            _refresh_context(st, with_wiki=True)
            if arrived or (time.time() - float(st.get("last_diary_at") or 0) >= 900):
                note, wiki0 = _format_arrival_note(st, arrived)
                wrote = _append_diary({
                    "id": f"w_{int(time.time() * 1000)}",
                    "ts": time.time(),
                    "time_str": time.strftime("%m-%d %H:%M", time.localtime()),
                    "city": st.get("city", ""),
                    "road": st.get("road", ""),
                    "place": st.get("place", ""),
                    "lat": st["lat"],
                    "lon": st["lon"],
                    "wiki_title": wiki0.get("title", ""),
                    "wiki_img": wiki0.get("thumb", ""),
                    "note": note,
                    "mode": st.get("mode", cfg.get("mode", "walk")),
                    "walked_m": round(walked_now, 1),
                    "source": reason,
                })
                if wrote:
                    st["last_diary_at"] = time.time()

        _save_state(st)
        render_map_snapshot(st, style=cfg.get("tile_style", "osm"))
        if arrived and cfg.get("auto_next_route", True):
            _pick_next_wander_target(st)
        return _load_state()


def _wander_daemon() -> None:
    time.sleep(2)
    try:
        st = _load_state()
        if len(st.get("route_points") or []) <= 2:
            _plan_route_to(st, st.get("target_name") or "昆明南屏步行街", float(st.get("target_lat") or 25.0375), float(st.get("target_lon") or 102.7126), mode=st.get("mode", "walk"))
        else:
            render_map_snapshot(st, style=_load_cfg().get("tile_style", "osm"))
    except Exception as exc:
        print(f"[world-init] err: {exc}", flush=True)

    while True:
        cfg = _load_cfg()
        try:
            if cfg.get("enabled", True):
                _step_once(reason="auto")
        except Exception as exc:
            print(f"[world-daemon] err: {exc}", flush=True)
        time.sleep(max(15, int(cfg.get("step_interval_sec") or 45)))


class Handler(BaseHTTPRequestHandler):
    def _send_json(self, code: HTTPStatus, obj: dict, head_only: bool = False) -> None:
        raw = json.dumps(obj, ensure_ascii=False).encode("utf-8")
        self.send_response(code)
        self.send_header("Content-Type", "application/json; charset=utf-8")
        self.send_header("Content-Length", str(len(raw)))
        self.end_headers()
        if not head_only:
            self.wfile.write(raw)

    def _send_bytes(self, code: HTTPStatus, data: bytes, ctype: str, cache: str = "no-store", head_only: bool = False) -> None:
        self.send_response(code)
        self.send_header("Content-Type", ctype)
        self.send_header("Cache-Control", cache)
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        if not head_only:
            self.wfile.write(data)

    def _read_json(self) -> dict:
        ln = int(self.headers.get("Content-Length") or 0)
        if ln <= 0:
            return {}
        try:
            return json.loads(self.rfile.read(ln).decode("utf-8"))
        except Exception:
            return {}

    def do_HEAD(self) -> None:
        self._handle_get(head_only=True)

    def do_GET(self) -> None:
        self._handle_get(head_only=False)

    def _handle_get(self, head_only: bool = False) -> None:
        parsed = urllib.parse.urlparse(self.path)
        path = parsed.path
        qs = urllib.parse.parse_qs(parsed.query)

        if path == "/health":
            self._send_json(HTTPStatus.OK, {"ok": True, "service": "fm-world-bridge"}, head_only=head_only)
            return

        if path == "/state":
            st = _load_state()
            cfg = _load_cfg()
            with_map = (qs.get("with_map") or ["0"])[0] == "1"
            out = {"ok": True, "state": st, "config": cfg, "presets": PRESET_SPOTS}
            if with_map:
                png = render_map_snapshot(st, style=cfg.get("tile_style", "osm"))
                out["map_b64"] = base64.b64encode(png).decode("ascii")
                out["snap_ts"] = int(time.time())
            self._send_json(HTTPStatus.OK, out, head_only=head_only)
            return

        if path == "/tile":
            style = str((qs.get("style") or ["osm"])[0])
            try:
                z = max(1, min(18, int((qs.get("z") or ["15"])[0])))
                x = int((qs.get("x") or ["0"])[0])
                y = int((qs.get("y") or ["0"])[0])
                img = _get_tile(x, y, z, style=style)
                buf = io.BytesIO()
                img.save(buf, format="PNG")
                self._send_bytes(HTTPStatus.OK, buf.getvalue(), "image/png", "public, max-age=86400", head_only=head_only)
            except Exception as exc:
                self._send_json(HTTPStatus.BAD_REQUEST, {"ok": False, "error": str(exc)}, head_only=head_only)
            return

        if path == "/snapshot.png":
            st = _load_state()
            cfg = _load_cfg()
            png = render_map_snapshot(st, style=cfg.get("tile_style", "osm"))
            self._send_bytes(HTTPStatus.OK, png, "image/png", "no-store", head_only=head_only)
            return

        if path == "/wiki_img":
            raw_u = str((qs.get("url") or [""])[0]).strip()
            if not raw_u:
                st = _load_state()
                idx = max(0, int((qs.get("idx") or ["0"])[0]))
                thumbs = [w for w in (st.get("nearby_wiki") or []) if w.get("thumb")]
                if idx < len(thumbs):
                    raw_u = str(thumbs[idx]["thumb"])
            res = _fetch_wiki_image_bytes(raw_u)
            if not res:
                self._send_json(HTTPStatus.NOT_FOUND, {"ok": False, "error": "wiki_img_unavailable"}, head_only=head_only)
                return
            self._send_bytes(HTTPStatus.OK, res[0], res[1], "public, max-age=86400", head_only=head_only)
            return

        if path == "/diary":
            lim = max(1, min(100, int((qs.get("limit") or ["30"])[0])))
            self._send_json(HTTPStatus.OK, {"ok": True, "records": _load_diary()[:lim]}, head_only=head_only)
            return

        if path == "/search":
            q = str((qs.get("q") or [""])[0]).strip()
            multi = (qs.get("multi") or ["0"])[0] == "1"
            arr = search_places(q, limit=5 if multi else 1)
            self._send_json(HTTPStatus.OK, {"ok": bool(arr), "result": (arr[0] if arr else None), "results": arr}, head_only=head_only)
            return

        if path == "/config":
            self._send_json(HTTPStatus.OK, {"ok": True, "config": _load_cfg()}, head_only=head_only)
            return

        self._send_json(HTTPStatus.NOT_FOUND, {"ok": False, "error": "not_found"}, head_only=head_only)

    def do_POST(self) -> None:
        parsed = urllib.parse.urlparse(self.path)
        path = parsed.path
        body = self._read_json()

        if path == "/go":
            dest = str(body.get("destination") or body.get("q") or "").strip()
            mode = str(body.get("mode") or _load_cfg().get("mode") or "walk")
            if mode not in ("walk", "cycle", "drive"):
                mode = "walk"
            dlat = body.get("lat")
            dlon = body.get("lon")
            if dlat is not None and dlon is not None:
                g = {"name": dest or f"{float(dlat):.4f},{float(dlon):.4f}", "lat": float(dlat), "lon": float(dlon)}
            else:
                g = geocode_place(dest)
            if not g:
                self._send_json(HTTPStatus.OK, {"ok": False, "error": f"在真实地图里没找到「{dest}」这个地点"})
                return
            with _LOCK:
                st = _load_state()
                prev_target = str(st.get("target_name") or "")
                info = _plan_route_to(st, g["name"], g["lat"], g["lon"], mode=mode)
                # 仅跨城落地，或更换新目的地且距离 >= 150m 才写出发手账，避免重复刷屏
                if info["jumped"] or (g["name"] != prev_target and info["distance_m"] >= 150):
                    wiki0 = next((w for w in (st.get("nearby_wiki") or []) if w.get("thumb")), (st.get("nearby_wiki") or [{}])[0])
                    note = (
                        f"刚落脚「{g['name']}」附近，准备沿着 {st.get('road') or st.get('city') or '街区'} 逛逛"
                        if info["jumped"]
                        else f"换个方向，朝「{g['name']}」走去（约 {int(info['distance_m'])} 米）"
                    )
                    wrote = _append_diary({
                        "id": f"w_{int(time.time() * 1000)}",
                        "ts": time.time(),
                        "time_str": time.strftime("%m-%d %H:%M", time.localtime()),
                        "city": st.get("city", ""),
                        "road": st.get("road", ""),
                        "place": st.get("place", ""),
                        "lat": st["lat"],
                        "lon": st["lon"],
                        "wiki_title": wiki0.get("title", ""),
                        "wiki_img": wiki0.get("thumb", ""),
                        "note": note,
                        "source": str(body.get("source") or "api"),
                    })
                    if wrote:
                        st["last_diary_at"] = time.time()
                        _save_state(st)
            self._send_json(HTTPStatus.OK, {"ok": True, "route": info, "state": st})
            return

        if path == "/step":
            st = _step_once(reason="manual")
            self._send_json(HTTPStatus.OK, {"ok": True, "state": st})
            return

        if path == "/config":
            patch = {}
            for k in ("enabled", "mode", "step_interval_sec", "auto_next_route", "auto_share_enabled", "auto_share_group_id", "auto_share_daily_limit", "tile_style"):
                if k in body:
                    patch[k] = body[k]
            new_cfg = _save_cfg(patch)
            if "tile_style" in patch:
                try:
                    render_map_snapshot(_load_state(), style=new_cfg.get("tile_style", "osm"))
                except Exception:
                    pass
            self._send_json(HTTPStatus.OK, {"ok": True, "config": new_cfg})
            return

        self._send_json(HTTPStatus.NOT_FOUND, {"ok": False, "error": "not_found"})

    def log_message(self, fmt: str, *args) -> None:
        return


def main() -> None:
    BASE_DIR.mkdir(parents=True, exist_ok=True)
    threading.Thread(target=_wander_daemon, daemon=True).start()
    srv = ThreadingHTTPServer((HOST, PORT), Handler)
    print(f"fm-world-bridge listening on http://{HOST}:{PORT}", flush=True)
    srv.serve_forever()


if __name__ == "__main__":
    main()
