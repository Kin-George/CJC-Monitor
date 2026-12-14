"""Employment by fixed AI-potential group, August 2021–2026.

Uses the same occupational cutoffs as the IA interactive tool (OIT-NASK 0.27;
AIOE 6.0391325), frozen on the 2025 set of 418 occupations. August is used in
every year so the 2026 observation is seasonally comparable with the baseline.

Input:  GEIH_<year>_total.dta in ~/Documents/Databases/GEIH
Output: Outputs/tables/ia_empleo_agosto_2021_2026.csv
"""
from pathlib import Path
import argparse
import json

import pandas as pd
import pyreadstat


ROOT = Path(__file__).resolve().parents[2]
GEIH_DIR = Path.home() / "Documents" / "Databases" / "GEIH"
OUT = ROOT / "Outputs" / "tables" / "ia_empleo_agosto_2021_2026.csv"
TOOL_FILES = (
    ROOT / "ProductosFinales" / "03" / "Interactivo" / "index.html",
    ROOT / "ProductosFinales" / "03" / "Interactivo" / "docs" / "index.html",
)

OIT_CUTOFF = 0.27
AIOE_CUTOFF = 6.0391325
GROUPS = ("alto", "bajo", "incierto")


def occupation_groups():
    oit = pd.read_excel(
        ROOT / "DocumentacionAuxiliar" / "IA" / "correlativa_IA_ISCO08_GEIH_OFICIO_C8.xlsx",
        sheet_name="correlativa_4d",
        usecols=["oficio_c8", "ai_exposure_mean"],
    )
    aioe = pd.read_excel(
        ROOT / "DocumentacionAuxiliar" / "IA" / "AIOE_CAIOE_theta_for_sharing.xlsx",
        sheet_name="data_ISCO08",
        usecols=["isco08", "aioe_all"],
    )
    scores = oit.merge(aioe, left_on="oficio_c8", right_on="isco08", how="inner")
    scores = scores.dropna(subset=["ai_exposure_mean", "aioe_all"])
    scores["grupo"] = "incierto"
    hi_oit = scores["ai_exposure_mean"] >= OIT_CUTOFF
    hi_aioe = scores["aioe_all"] >= AIOE_CUTOFF
    scores.loc[hi_oit & hi_aioe, "grupo"] = "alto"
    scores.loc[~hi_oit & ~hi_aioe, "grupo"] = "bajo"
    return scores.set_index("oficio_c8")["grupo"].to_dict()


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument(
        "--embed-only",
        action="store_true",
        help="Embed the existing output CSV in both interactive-tool HTML files without rereading GEIH.",
    )
    args = parser.parse_args()

    if not args.embed_only:
        build_series()
    embed_series()


def build_series():
    code_to_group = occupation_groups()
    rows = []

    for year in range(2021, 2027):
        path = GEIH_DIR / f"GEIH_{year}_total.dta"
        if not path.exists():
            raise FileNotFoundError(f"No se encuentra la base GEIH: {path}")
        df, _ = pyreadstat.read_dta(
            path,
            usecols=["MES", "OCI", "FEX_C18", "OFICIO_C8"],
        )
        # Older consolidated GEIH files retain MES/OFICIO_C8 as strings.
        df["mes_num"] = pd.to_numeric(df["MES"], errors="coerce")
        df["oci_num"] = pd.to_numeric(df["OCI"], errors="coerce")
        df = df.loc[(df["mes_num"] == 8) & (df["oci_num"] == 1)].copy()
        df["oficio_c8"] = pd.to_numeric(df["OFICIO_C8"], errors="coerce").astype("Int64")
        df["grupo"] = df["oficio_c8"].map(code_to_group)
        df["FEX_C18"] = pd.to_numeric(df["FEX_C18"], errors="coerce").fillna(0)

        total = df["FEX_C18"].sum()
        classified = df.loc[df["grupo"].notna()]
        covered = classified["FEX_C18"].sum()
        counts = classified.groupby("grupo")["FEX_C18"].sum()
        for group in GROUPS:
            rows.append(
                {
                    "anio": year,
                    "mes": 8,
                    "periodo": f"Agosto {year}",
                    "grupo": group,
                    "ocupados": counts.get(group, 0.0),
                    "ocupados_total_geih": total,
                    "cobertura_clasificacion_pct": 100 * covered / total if total else 0,
                }
            )
        coverage = 100 * covered / total if total else 0
        print(f"{year}: agosto; ocupados ponderados={total:,.0f}; cobertura de clasificación={coverage:.2f}%")

    out = pd.DataFrame(rows)
    baseline = out.loc[out["anio"] == 2021].set_index("grupo")["ocupados"]
    out["indice_2021_ago_igual_100"] = out.apply(
        lambda r: 100 * r["ocupados"] / baseline[r["grupo"]], axis=1
    )
    OUT.parent.mkdir(parents=True, exist_ok=True)
    out.to_csv(OUT, index=False, float_format="%.6f")
    print(f"Guardado: {OUT}")


def embed_series():
    df = pd.read_csv(OUT)
    series = {}
    for group in GROUPS:
        rows = df.loc[df["grupo"] == group].sort_values("anio")
        series[group] = [
            {"y": int(r.anio), "empleo": int(round(r.ocupados)), "periodo": r.periodo}
            for r in rows.itertuples()
        ]

    opening = '<script type="application/json" id="ia-data">'
    closing = "</script>"
    for path in TOOL_FILES:
        html = path.read_bytes().decode("utf-8")
        start = html.index(opening) + len(opening)
        end = html.index(closing, start)
        data = json.loads(html[start:end])
        data["serieEmpleoAgosto"] = series
        payload = json.dumps(data, ensure_ascii=False, separators=(",", ":"))
        html = html[:start] + payload + html[end:]
        path.write_bytes(html.encode("utf-8"))
        print(f"Serie de empleo embebida: {path}")


if __name__ == "__main__":
    main()
