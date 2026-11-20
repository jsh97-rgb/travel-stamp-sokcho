"""시군구 경계 파일(www/sigungu.geojson) 만들기 - 한 번만 실행하면 됩니다.

사용법 (이 파일이 있는 travel-stamp 폴더에서):
    pip install admdongkor geopandas
    python tools/build_sigungu.py            # 가장 최근 시점으로 만듦
    python tools/build_sigungu.py 20261001   # 시점을 직접 지정

자료: 행정구역 경계 (admdongkor, 1975~2026 시계열). 기준 시점은 파일 안 meta 에 적혀요.
행정구역이 또 바뀌면 이 스크립트를 다시 돌리면 됩니다. 앱 코드는 바꿀 필요가 없어요.
"""
import json
import sys
from pathlib import Path

import admdongkor as adk

OUT = Path(__file__).resolve().parent.parent / "www" / "sigungu.geojson"
SIMPLIFY = 0.0015   # 도 단위(약 150m). 지도가 가볍도록 살짝 단순화


def main():
    versions = adk.versions()
    version = sys.argv[1] if len(sys.argv) > 1 else versions[-1]
    gdf = adk.get(version, "sgg", crs="EPSG:4326")
    gdf["geometry"] = gdf.geometry.simplify(SIMPLIFY, preserve_topology=True)

    def round_coords(c):
        if isinstance(c[0], (int, float)):
            return [round(c[0], 4), round(c[1], 4)]
        return [round_coords(x) for x in c]

    feats = []
    for _, r in gdf.iterrows():
        geom = dict(r.geometry.__geo_interface__)          # {"type": ..., "coordinates": ...}
        geom["coordinates"] = round_coords(geom["coordinates"])
        feats.append({
            "type": "Feature",
            "properties": {
                "code": str(r.sggcd),
                "name": r.sggnm,
                "sido": r.sidonm,
                "full": f"{r.sidonm} {r.sggnm}",
            },
            "geometry": geom,
        })

    out = {"type": "FeatureCollection",
           "meta": {"basis": f"행정구역 {version[:4]}-{version[4:6]}-{version[6:]} 기준 (admdongkor 시군구 경계, 단순화)"},
           "features": feats}
    OUT.parent.mkdir(parents=True, exist_ok=True)
    OUT.write_text(json.dumps(out, ensure_ascii=False, separators=(",", ":")), encoding="utf-8")
    print(f"{len(feats)}개 시군구 -> {OUT} ({OUT.stat().st_size // 1024} KB)")


if __name__ == "__main__":
    main()
