"""Dos graficos sobre la region Caribe a partir de la tabla departamental del Radar de remuneracion educativa (Informe 04, GEIH 2025).

1. Ranking de remuneracion mensual por departamento, con el Caribe resaltado.
2. Educacion superior frente a remuneracion por hora: cuanto se paga en el Caribe frente a lo que predice su nivel educativo.

Caribe: Atlantico, Bolivar, Cesar, Cordoba, La Guajira, Magdalena, Sucre y San Andres y Providencia (DPTO 8, 13, 20, 23, 44, 47, 70 y 88).
La recta es una regresion log-lineal de la remuneracion por hora sobre la proporcion con educacion superior, ponderada por ocupados, en los 33 departamentos.

Entrada: Outputs/educacion/tables/05_ranking_departamento.csv
Salidas: Caribe/Outputs/Figures/fig_caribe_ranking_remuneracion.png y fig_caribe_educacion_vs_remuneracion.png
         Caribe/Outputs/tables/caribe_departamentos.csv
Uso    : python Caribe/Code/01_graficos_caribe_remuneracion.py   (desde la raiz del repositorio)
"""
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib import font_manager

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "Caribe" / "Outputs"
(OUT / "Figures").mkdir(parents=True, exist_ok=True)
(OUT / "tables").mkdir(parents=True, exist_ok=True)
CARIBE = ["Atlántico", "Bolívar", "Cesar", "Córdoba", "La Guajira", "Magdalena", "Sucre", "San Andrés y Providencia"]

t = pd.read_csv(ROOT / "Outputs/educacion/tables/05_ranking_departamento.csv").rename(columns={"dim_val": "depto"})
t["caribe"] = t.depto.isin(CARIBE)
nac = {c: float(np.average(t[c], weights=t.ocupados)) for c in ("rem_mensual_prom", "rem_hora_prom", "participacion_superior")}
x = 100 * t.participacion_superior.values
y = np.log(t.rem_hora_prom.values)
b, a = np.polyfit(x, y, 1, w=np.sqrt(t.ocupados.values))
t["rem_hora_esperada"] = np.exp(a + b * x)
t["brecha_pct"] = 100 * (t.rem_hora_prom / t.rem_hora_esperada - 1)
r2 = 1 - np.sum(t.ocupados * (y - (a + b * x)) ** 2) / np.sum(t.ocupados * (y - np.average(y, weights=t.ocupados)) ** 2)
car = t[t.caribe]
brecha_car = float(np.average(car.brecha_pct, weights=car.ocupados))
t.sort_values("rem_mensual_prom", ascending=False).round(2).to_csv(OUT / "tables" / "caribe_departamentos.csv", index=False, encoding="utf-8-sig")

for fn in ("segoeui.ttf", "segoeuib.ttf"):
    p = Path(r"C:\Windows\Fonts") / fn
    if p.exists():
        font_manager.fontManager.addfont(str(p))
plt.rcParams["font.family"] = ["Segoe UI", "DejaVu Sans"]
NAVY, MUTED, GRID, ORANGE, SOFT = "#17294D", "#8591A3", "#E9EDF2", "#F26B38", "#C9D1DE"
c = lambda v, d=0: f"{v:,.{d}f}".replace(",", "X").replace(".", ",").replace("X", ".")
pesos = lambda v: "$" + f"{v:,.0f}".replace(",", ".")


def lienzo(figsize, titulo, subtitulo, nota):
    fig, ax = plt.subplots(figsize=figsize, dpi=200, facecolor="white")
    for sp in ("top", "right", "left"):
        ax.spines[sp].set_visible(False)
    ax.spines["bottom"].set_color(GRID)
    ax.tick_params(length=0, labelsize=10, labelcolor=MUTED)
    fig.text(0.045, 0.965, titulo, fontsize=19, fontweight="bold", color=NAVY, va="top")
    fig.text(0.045, 0.905, subtitulo, fontsize=11, color=MUTED, va="top")
    fig.text(0.045, 0.014, nota, fontsize=8.5, color=MUTED, va="bottom", linespacing=1.5)
    fig.text(0.97, 0.014, "Centro Javeriano de Competitividad", fontsize=8.5, color=NAVY, va="bottom", ha="right", fontweight="bold")
    return fig, ax


# ------------------------------------------------------------------ 1. ranking de remuneracion mensual
d = t.sort_values("rem_mensual_prom").reset_index(drop=True)
fig, ax = lienzo((12.5, 9.2), "Los tres departamentos que menos pagan en Colombia son caribeños",
                 "Remuneración mensual promedio de los ocupados por departamento, 2025 (pesos corrientes)",
                 "Fuente: DANE, GEIH 2025; Informe 04 (Radar de remuneración educativa) y cálculos propios. El promedio nacional pondera por ocupados.\nCaribe = Atlántico, Bolívar, Cesar, Córdoba, La Guajira, Magdalena, Sucre y San Andrés y Providencia.")
ax.grid(axis="x", color=GRID, lw=1, zorder=0)
ax.set_axisbelow(True)
ax.barh(d.index, d.rem_mensual_prom, height=0.68, color=[ORANGE if v else SOFT for v in d.caribe], zorder=3)
for i, r in d.iterrows():
    ax.text(r.rem_mensual_prom + 28_000, i, pesos(r.rem_mensual_prom), va="center", fontsize=8.8, color=ORANGE if r.caribe else MUTED, fontweight="bold" if r.caribe else "normal", zorder=6, bbox=dict(boxstyle="square,pad=0.15", fc="white", ec="none"))
ax.axvline(nac["rem_mensual_prom"], color=NAVY, lw=1.4, ls=(0, (4, 3)), zorder=4)
ax.text(nac["rem_mensual_prom"] + 25_000, 1.0, f"Promedio nacional\n{pesos(nac['rem_mensual_prom'])}", color=NAVY, fontsize=9.5, fontweight="bold", va="center")
ax.set_yticks(d.index)
ax.set_yticklabels(d.depto, fontsize=9.6)
for lab, v in zip(ax.get_yticklabels(), d.caribe):
    lab.set_color(ORANGE if v else NAVY)
    lab.set_fontweight("bold" if v else "normal")
ax.set_xlim(0, 3_400_000)
ax.set_xticks([0, 1_000_000, 2_000_000, 3_000_000])
ax.set_xticklabels(["$0", "$1M", "$2M", "$3M"])
ax.text(0.99, 0.30, f"Región Caribe: {c(car.ocupados.sum() / 1e6, 1)} millones de ocupados\n({c(100 * car.ocupados.sum() / t.ocupados.sum(), 0)}% del total) y una remuneración promedio\nde {pesos(np.average(car.rem_mensual_prom, weights=car.ocupados))}, {c(100 * np.average(car.rem_mensual_prom, weights=car.ocupados) / nac['rem_mensual_prom'], 0)}% del promedio nacional",
        transform=ax.transAxes, ha="right", va="top", fontsize=10.2, color=ORANGE, fontweight="bold", linespacing=1.55,
        bbox=dict(boxstyle="round,pad=0.55,rounding_size=0.6", fc="white", ec=ORANGE, lw=1.2))
fig.subplots_adjust(top=0.865, bottom=0.075, left=0.17, right=0.97)
fig.savefig(OUT / "Figures" / "fig_caribe_ranking_remuneracion.png", dpi=200, facecolor="white")

# ------------------------------------------------------------------ 2. educacion frente a remuneracion por hora
fig, ax = lienzo((12.5, 7.6), "En el Caribe se paga menos de lo que su nivel de educación predice",
                 f"Educación superior y remuneración por hora por departamento, 2025. Cada punto más de educación superior se asocia con {c(100 * b, 1)}% más de pago por hora (R² {c(r2, 2)})",
                 "Fuente: DANE, GEIH 2025; Informe 04 (Radar de remuneración educativa) y cálculos propios. El tamaño del punto es el número de ocupados.\nLa curva es una regresión log-lineal de la remuneración por hora sobre la proporción de ocupados con educación superior, ponderada por ocupados.")
ax.grid(axis="y", color=GRID, lw=1, zorder=0)
ax.set_axisbelow(True)
xs = np.linspace(8, 52, 100)
ax.plot(xs, np.exp(a + b * xs), color=NAVY, lw=1.6, ls=(0, (4, 3)), zorder=2)
ax.text(41.5, np.exp(a + b * 41.5) * 1.1, "Lo esperado por el nivel educativo", color=NAVY, fontsize=9.5, fontweight="bold", ha="right", va="bottom")
sz = lambda o: 18 + 520 * np.sqrt(o / t.ocupados.max())
nc = t[~t.caribe]
ax.scatter(100 * nc.participacion_superior, nc.rem_hora_prom, s=sz(nc.ocupados), color=SOFT, edgecolor="white", linewidth=0.8, zorder=3)
ax.scatter(100 * car.participacion_superior, car.rem_hora_prom, s=sz(car.ocupados), color=ORANGE, edgecolor="white", linewidth=1.0, zorder=5)
pos = {"Atlántico": (1.4, 0, "left"), "Cesar": (-0.9, 330, "right"), "Bolívar": (1.0, -420, "left"), "Magdalena": (1.0, 0, "left"), "Sucre": (0.9, 400, "left"),
       "Córdoba": (-0.9, 330, "right"), "La Guajira": (1.0, 0, "left"), "San Andrés y Providencia": (1.0, 520, "left")}
for _, r in car.iterrows():
    dx, dy, ha = pos[r.depto]
    ax.text(100 * r.participacion_superior + dx, r.rem_hora_prom + dy, r.depto.replace(" y Providencia", ""), fontsize=9.6, fontweight="bold", color=ORANGE, ha=ha, va="center", zorder=6)
for dep in ("Bogotá D.C.", "Santander", "Antioquia", "Valle del Cauca"):
    r = t[t.depto == dep].iloc[0]
    ax.text(100 * r.participacion_superior - 0.8, r.rem_hora_prom + 250, dep, fontsize=8.8, color=MUTED, ha="right", va="bottom")
# brecha de Atlantico
r = t[t.depto == "Atlántico"].iloc[0]
xa = 100 * r.participacion_superior
ax.annotate("", xy=(xa, r.rem_hora_prom), xytext=(xa, r.rem_hora_esperada), arrowprops=dict(arrowstyle="-|>", color=ORANGE, lw=1.6, shrinkA=3, shrinkB=6), zorder=6)
ax.text(xa + 1.1, r.rem_hora_prom - 1150, f"Atlántico gana {c(abs(r.brecha_pct), 0)}%\nmenos de lo esperado", color=ORANGE, fontsize=9.6, fontweight="bold", va="center")
ax.text(0.015, 0.97, f"Región Caribe: gana en promedio {c(abs(brecha_car), 0)}% menos por hora\nde lo que correspondería a su educación", transform=ax.transAxes, ha="left", va="top",
        fontsize=10.2, color=ORANGE, fontweight="bold", linespacing=1.55, bbox=dict(boxstyle="round,pad=0.55,rounding_size=0.6", fc="white", ec=ORANGE, lw=1.2))
ax.set_xlabel("Ocupados con educación superior (%)", fontsize=10.5, color=MUTED, labelpad=8)
ax.set_ylabel("Remuneración por hora (pesos)", fontsize=10.5, color=MUTED, labelpad=8)
ax.set_xlim(8, 52)
ax.set_ylim(3_800, 17_800)
ax.set_xticks([10, 20, 30, 40, 50])
ax.set_xticklabels([f"{v}%" for v in (10, 20, 30, 40, 50)])
ax.set_yticks([5_000, 10_000, 15_000])
ax.set_yticklabels(["$5.000", "$10.000", "$15.000"])
fig.subplots_adjust(top=0.84, bottom=0.17, left=0.08, right=0.97)
fig.savefig(OUT / "Figures" / "fig_caribe_educacion_vs_remuneracion.png", dpi=200, facecolor="white")
print("ok", round(brecha_car, 1), round(100 * b, 2), round(r2, 2))
