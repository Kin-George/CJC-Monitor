"""Exporta a Excel (.xlsx) las tablas del perfil de asalariados privados informales en empresas de 101+ (salida de 04_perfil_asalariados_informales_101.R).

Salida: Outputs/tables/perfil_informales_101/perfil_asalariados_informales_101.xlsx (una hoja por tabla, con notas)
Uso   : python Code/Paper_TamanoEmpresa/04b_exportar_perfil_xlsx.py   (desde la raíz de Javeriana)
"""
from pathlib import Path

import pandas as pd
from openpyxl.styles import Alignment, Font, PatternFill
from openpyxl.utils import get_column_letter

ROOT = Path(__file__).resolve().parents[2]
D = ROOT / "Outputs" / "tables" / "perfil_informales_101"
DPTO = {5: "Antioquia", 8: "Atlántico", 11: "Bogotá D.C.", 13: "Bolívar", 15: "Boyacá", 17: "Caldas", 18: "Caquetá", 19: "Cauca", 20: "Cesar",
        23: "Córdoba", 25: "Cundinamarca", 27: "Chocó", 41: "Huila", 44: "La Guajira", 47: "Magdalena", 50: "Meta", 52: "Nariño",
        54: "Norte de Santander", 63: "Quindío", 66: "Risaralda", 68: "Santander", 70: "Sucre", 73: "Tolima", 76: "Valle del Cauca"}

serie = pd.read_csv(D / "01_serie_cuantos_son.csv").rename(columns={
    "anio": "Año", "ocupados_muestra_millones": "Ocupados en la muestra (millones)", "asal_priv_millones": "Asalariados privados (millones)",
    "asal_priv_101_millones": "Asalariados privados en 101+ (millones)", "informales_101_millones": "Informales en 101+ (millones)",
    "n_informales_101": "Observaciones (informales en 101+)", "pct_de_asal_priv_101": "Informales en 101+ (% de asalariados privados en 101+)",
    "pct_de_ocupados": "Informales en 101+ (% de los ocupados)"})
perfil = pd.read_csv(D / "02_perfil_comparado_2008_2025.csv").rename(columns={"indicador": "Indicador"})
def distribucion(f, primera):
    """Distribución porcentual: encabezados explícitos y fila de total (cada columna suma 100)."""
    df = pd.read_csv(D / f).rename(columns={"cat": primera})
    grupos = [c for c in df.columns if c != primera]
    df = df[[primera, "Informales en 101+", "Formales en 101+", "Informales en 2 a 10"]]
    df = pd.concat([df, pd.DataFrame([{primera: "Total", **{g: df[g].sum() for g in grupos}}])], ignore_index=True)
    return df.rename(columns={g: f"{g} (% del grupo)" for g in grupos})


def personas_y_porcentaje(f_pct, f_n, primera):
    """Por cada grupo: personas (miles, promedio anual 2021–2025), % del grupo y observaciones; con fila de total."""
    pct = pd.read_csv(D / f_pct).rename(columns={"cat": primera})
    n = pd.read_csv(D / f_n).rename(columns={"cat": primera})
    df = pct[[primera]].merge(n, on=primera, how="left").merge(pct, on=primera, how="left")
    out = pd.DataFrame({primera: df[primera]})
    for g in ["Informales en 101+", "Formales en 101+", "Informales en 2 a 10"]:
        out[f"{g}: personas (miles)"] = df[f"{g}__miles"]
        out[f"{g}: % del grupo"] = df[g]
        out[f"{g}: observaciones"] = df[f"{g}__obs"].astype(int)
    total = {primera: "Total"}
    total.update({c: out[c].sum() for c in out.columns if c != primera})
    return pd.concat([out, pd.DataFrame([total])], ignore_index=True)


sector = personas_y_porcentaje("03_sector_2021_2025.csv", "03b_sector_2021_2025_personas.csv", "Sector (CIIU Rev. 4)")
ocup = personas_y_porcentaje("04_ocupacion_2021_2025.csv", "04b_ocupacion_2021_2025_personas.csv", "Gran grupo de ocupación (CIUO-08)")
dep = pd.read_csv(D / "05_departamentos_2021_2025.csv")
dep.insert(1, "Departamento", dep.dpto.map(DPTO).fillna(dep.dpto.astype(int).astype(str)))
dep = dep.rename(columns={"dpto": "Código DANE", "informales_miles": "Informales en 101+ (miles, promedio anual)",
                          "asal_priv_101_miles": "Asalariados privados en 101+ (miles, promedio anual)",
                          "pct_informal": "Informales (% de asalariados privados en 101+)", "pct_del_total_informales": "Participación en el total nacional de informales en 101+ (%)"})

nota_general = ("Fuente: DANE, GEIH 2008–2019 y 2021–2025 (sin 2020); cálculos propios. Muestra con las reglas del paper Beyond Formality (versión del 2 de diciembre de 2026): "
                "ocupados de 15 a 120 años, sin pensionados, con ingreso positivo del empleo principal y horas habituales válidas. Asalariado privado = P6430 = 1; "
                "informal = no cotiza a pensión (P6920 = 2); 101+ = empresa de más de 100 trabajadores. Ponderadores: fex_c_2011, FEX_C18 o FEX_C según el año "
                "(2010–2019 solo traen FEX_C).")
hojas = [
    ("1 Cuántos son", serie, "Personas = promedio anual de los ponderadores mensuales."),
    ("2 Perfil comparado", perfil, "2021–2025 acumulado (más observaciones); «Personas» es el promedio anual. Contrato: se usa P6450 (verbal o escrito) porque P6440 solo trae el código 1 desde 2015. "
                                   "Los porcentajes de régimen de salud son sobre los afiliados. Registro en Cámara de Comercio y 201+ solo existen desde 2021."),
    ("3 Sector", sector, "Para cada grupo: personas (miles, promedio anual 2021–2025), porcentaje del grupo (de cada 100 trabajadores del grupo, cuántos están en cada sector; suma 100) y observaciones de la encuesta. Con pocas observaciones (menos de unas 100) la cifra es imprecisa."),
    ("4 Ocupación", ocup, "Para cada grupo: personas (miles, promedio anual 2021–2025), porcentaje del grupo (de cada 100 trabajadores del grupo, cuántos están en cada gran grupo de ocupación; suma 100) y observaciones de la encuesta. Con pocas observaciones (menos de unas 100) la cifra es imprecisa."),
    ("5 Departamentos", dep, "Promedio anual 2021–2025. Ordenado por número de informales."),
]
salida = D / "perfil_asalariados_informales_101.xlsx"
with pd.ExcelWriter(salida, engine="openpyxl") as xw:
    for nombre, df, nota in hojas:
        df.round(2).to_excel(xw, sheet_name=nombre, index=False, startrow=0)
        ws = xw.sheets[nombre]
        for c in ws[1]:
            c.font = Font(bold=True, color="FFFFFF")
            c.fill = PatternFill("solid", fgColor="17324D")
            c.alignment = Alignment(wrap_text=True, vertical="center")
        ws.row_dimensions[1].height = 48
        for i, col in enumerate(df.columns, start=1):
            ancho = max(len(str(col)) * 0.55, df[col].astype(str).str.len().max() + 2, 10)
            ws.column_dimensions[get_column_letter(i)].width = min(ancho, 48 if i == 1 else 26)
        ws.freeze_panes = "B2"
        r = len(df) + 3
        ws.cell(row=r, column=1, value=nota).font = Font(italic=True, size=9)
        ws.cell(row=r + 1, column=1, value=nota_general).font = Font(italic=True, size=9)
print("ok", salida)
