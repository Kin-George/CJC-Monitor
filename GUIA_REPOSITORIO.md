# Guía del repositorio maestro del Centro Javeriano de Competitividad (CJC)

Actualizada: 13 de diciembre de 2026.

Este repositorio (`Kin-George/CJC-Monitor`, rama de trabajo `jorge`) reúne el código, los datos derivados, las salidas y
los entregables de los productos del CJC. Esta guía explica cómo está organizado, dónde está el código de cada producto,
qué hay que tener en el computador para replicarlo y qué vive en otros repositorios.

Para el detalle archivo por archivo (qué script escribe cada tabla o figura) ver
[`Trazabilidad/MAPA_DEL_PROYECTO.md`](Trazabilidad/MAPA_DEL_PROYECTO.md) y `Trazabilidad/salidas_trazabilidad.csv`.

---

## 1. Cómo se organiza el trabajo

```
Microdatos DANE (fuera del repo) ─► Code/<proyecto>/ ─► Datos/Processed/ ─► Outputs/ y Paper/ ─► ProductosFinales/NN
```

- **Un repositorio maestro (este)** con todo el código y los insumos de los productos.
- **Repositorios satélite** para los informes que se escriben en Overleaf: Overleaf se sincroniza con un repositorio de
  GitHub propio por informe, así que cada informe breve vive en su repositorio y aquí solo queda referenciado (sección 4).
- **Microdatos crudos fuera de Git**: el DANE no permite redistribuir la GEIH. Cada quien los descarga del DANE y los
  guarda en la carpeta local indicada en la sección 3.

## 2. Estructura de carpetas

| Carpeta | Qué contiene |
|---|---|
| `Code/` | Código por proyecto: `GEIH_Bases` (construcción de bases GEIH), `Paper_TamanoEmpresa`, `Informes_CJC/*` (Productividad_Sectorial, Departamentos, Remuneracion_Nacional, MercadoLaboral, Diapositivas_CJC_Monitor), `Educacion`, `IA`, `EDIT_EAM`. `Code/_paths.R` define las rutas para R. |
| `Datos/Raw/` | Insumos originales públicos: PIB del DANE, EAM, EAC, EAS, EDIT, EMICRON, IPP, WDI, Findex, informes de contexto. |
| `Datos/Processed/` | Bases derivadas por fuente (`GEIH/`, `IA/`, `EAC_EAM/`, `EDIT/`). Las más pesadas van por Git LFS (`.gitattributes`); otras no se versionan (`.gitignore`). |
| `Outputs/` | Tablas y figuras que escriben los scripts; `Informes_PDF/` guarda los PDF publicados. |
| `Paper/` | LaTeX. `Paper_TamanoEmpresa/` (artículo *Beyond Formality*) e `Informes_CJC/*` (mismos nombres que en `Code/`); `sections/`, `tables/` y `figures/` son comunes. |
| `ProductosFinales/NN/` | Entregables públicos por producto: informe, comunicado, herramienta interactiva, video, presentaciones. |
| `PTF/` | Proyecto autocontenido: productividad total de los factores (Informe 02) y simulación de productividad y salario mínimo 2026. |
| `Melitz-Polanec/` | Descomposición de Olley–Pakes dinámica (Melitz y Polanec, 2015) con EAM, EAC y EAS. El boletín se escribe en el repositorio satélite `CJC-Prod-Decomposition` (ver `Melitz-Polanec/LEEME_REPOSITORIO_ACTIVO.md`). |
| `Robustez_SegundoEmpleo/` | Robustez del artículo de tamaño de empresa excluyendo segundo empleo. |
| `SalarioMinimo_Edad/` | Salarios por edad (menores de 25 frente a 25 y más) y boletín del salario mínimo 2027 (`Boletin_2027/`). |
| `Caribe/` | Gráficos de remuneración de los departamentos del Caribe. |
| `Biblio/`, `DocumentacionAuxiliar/`, `Diccionarios/` | Referencias, clasificaciones (CIIU, CIUO), geometrías y diccionarios de datos. |
| `Trazabilidad/` | Mapa del proyecto, manifiesto de salidas e historial de la reorganización de octubre de 2026. |

## 3. Qué se necesita para replicar

1. **Programas**: R (con `fixest`, `data.table`, `haven`), Python 3.12 (`pandas`, `numpy`, `matplotlib`, `openpyxl`,
   `pyreadstat`), Stata para los `.do`, y LaTeX (pdflatex y bibtex).
2. **Git LFS** instalado antes de clonar (`git lfs install`), para bajar las bases `.rds` y `.dta` versionadas.
3. **Microdatos GEIH**: archivos anuales `GEIH_<año>_total.dta` (2008–2026) en
   `C:/Users/<usuario>/Documents/Databases/GEIH/`. Se arman con `Code/GEIH_Bases/` a partir de los módulos mensuales del
   DANE.
4. **Rutas**: varios scripts tienen rutas absolutas a `C:/Users/jorge/...` (sobre todo los `.do` de `Code/GEIH_Bases/`,
   `Code/Educacion/` y `PTF/Code/06*`, y algunos scripts de R y Python que leen la GEIH cruda). En otro computador hay que
   cambiar esa ruta al inicio de cada script. Lista actual:
   `grep -rl "C:/Users" Code PTF Robustez_SegundoEmpleo SalarioMinimo_Edad`.
5. **Cómo correr**: R desde la raíz del repositorio (usa `Code/_paths.R`); Python desde cualquier carpeta (la mayoría arma
   las rutas con `Path(__file__)`); LaTeX desde la raíz, p. ej. `pdflatex Paper/Paper_TamanoEmpresa/paper.tex`.

## 4. Productos y dónde está su código

| Producto | Código | Documento | Entregable | Repositorio |
|---|---|---|---|---|
| Informe 01. Productividad laboral por actividad 2010–2025 | `Code/Informes_CJC/Productividad_Sectorial/` | `Paper/Informes_CJC/Productividad_Sectorial/` | `ProductosFinales/01` | Este |
| Informe 02. Productividad total de los factores | `PTF/Code/` (00–15) | `PTF/Docs/` | `ProductosFinales/02` | Este |
| Informe 03. Potencial de automatización por IA | `Code/IA/` (bases y herramienta) | `main.tex` del repositorio satélite | `ProductosFinales/03/Interactivo/index.html` | Este + `oliverpardo1979/informe_ia` (texto y figuras del informe) |
| Informe 04. Radar de remuneración educativa | `Code/Educacion/` | — | `ProductosFinales/04` | Este |
| Herramienta 05. Geografía de la remuneración (rotulada «Informe 02») | `Code/Informes_CJC/Departamentos/` | — | `ProductosFinales/05` | Este |
| Artículo *Beyond Formality: The Firm-Size Wage Premium in Colombia* | `Code/Paper_TamanoEmpresa/` | `Paper/Paper_TamanoEmpresa/` | SSRN | Este (ver brechas, sección 6) |
| Robustez del artículo: segundo empleo | `Robustez_SegundoEmpleo/Code/` | `Robustez_SegundoEmpleo/Docs/` | — | Este |
| Simulación de productividad 2026 y salario mínimo 2027 | `PTF/Code/16–21`, `SalarioMinimo_Edad/` | `PTF/Docs/`, `SalarioMinimo_Edad/Boletin_2027/` | Boletín `.docx` | Este |
| Boletín *Productividad empresarial en Colombia* (Melitz–Polanec) | `Melitz-Polanec/Code/` (paneles y descomposición) | `main.tex` del satélite | PDF en Overleaf | Este + `oliverpardo1979/CJC-Prod-Decomposition` |
| Colombia frente a EE. UU.: brecha de productividad por actividad, tamaño y educación | Todo en el satélite (`scripts/colvsusa/01–06`) | `main.tex` del satélite | Informe y herramienta `herramienta/index.html` | `oliverpardo1979/CJC-Productividad-Colombia-EEUU` |
| Mercado laboral; remuneración nacional; diapositivas CJC Monitor | `Code/Informes_CJC/{MercadoLaboral,Remuneracion_Nacional,Diapositivas_CJC_Monitor}/` | `Paper/Informes_CJC/...` | — | Este |
| Gráficos del Caribe | `Caribe/Code/` | — | Figuras en `Caribe/Outputs/` | Este |

Bases que alimentan casi todo: `Code/GEIH_Bases/` (GEIH) y `Code/EDIT_EAM/` (EDIT, EDIT-S, EAM, EAC).

### Repositorios satélite (Overleaf)

Cada uno se clona como carpeta independiente; las carpetas `Informe-CJC-Desc-Prod/` y `ColVsUSAPRLAB/` están en el
`.gitignore` de este repositorio para no mezclar historias.

| Carpeta local | Repositorio | Overleaf |
|---|---|---|
| `Informe-CJC-Desc-Prod/` | `github.com/oliverpardo1979/CJC-Prod-Decomposition` | Sincronizado por GitHub |
| `ColVsUSAPRLAB/` | `github.com/oliverpardo1979/CJC-Productividad-Colombia-EEUU` | Proyecto `6b16117552759e0c1f78e0ea` |
| `../Informe_IA/` | `github.com/oliverpardo1979/informe_ia` | Sincronizado por GitHub |

Flujo con Overleaf: se hace `git push` al satélite y en Overleaf se elige *Menú → GitHub → Pull GitHub changes into
Overleaf*. Lo que se edite en Overleaf se envía a GitHub desde el mismo menú y luego se hace `git pull` local.

## 5. Reglas del repositorio

- **No se suben aquí** los proyectos `FiscalExenciones/` ni `Visa-R/` (este último tiene su propio repositorio privado),
  ni material sobre ellos.
- **No se suben microdatos crudos de la GEIH.** Las bases derivadas a nivel de persona muy pesadas tampoco (ver
  `.gitignore`); se regeneran con su script.
- Las tablas de resultados se entregan en Excel (`.xlsx`).
- Archivos de más de 100 MB solo por Git LFS; los de más de 2 GB no caben ni en LFS.
- Los scripts se numeran en el orden en que se corren (`01_`, `02_`…). Cada proyecto nuevo lleva `Code/`, `Outputs/`,
  `Docs/` y un `README.md`.
- Mensajes de commit en español, describiendo qué cambia y por qué.

## 6. Brechas de réplica conocidas

1. **Artículo *Beyond Formality*, versión del 2 de diciembre de 2026.** El código y la base que reproducen esa versión
   están en la carpeta de réplica de Oliver Pardo y **no** están en el repositorio. `Code/Paper_TamanoEmpresa/03_Model.R`
   y `Paper-GEIH_base_modelo_personas_2008_2025.dta` corresponden a la versión de junio de 2026. Hay que subir esa carpeta
   (p. ej. en `Code/Paper_TamanoEmpresa/replica_dic2026/`).
2. **Bases sin script que las escriba con su nombre final**: `GEIHfinal.dta`, `GEIH_base_modelo_{celdas,personas}_2008_2025.dta`,
   `Paper-GEIH_base_modelo_personas_2008_2025.dta`, `BaseIA.dta`. Los `.do` de `Code/GEIH_Bases/` las dejan en
   `Outputs/tables/` y se movieron a mano a `Datos/Processed/GEIH/`.
3. **Informe 03 (IA)**: el texto y las figuras del informe están en el satélite `informe_ia`; la copia local tiene una
   rama (`feature/aioe-caioe-pizzinelli`) con cambios sin confirmar ni subir.
4. **109 de 457 salidas** de `Outputs/` y `Paper/` no tienen un script identificable (ver `Trazabilidad/`).
5. **Rutas absolutas** en varios scripts (sección 3, punto 4).
6. **Archivos borrados del disco local el 15 de noviembre de 2026** (154 archivos: figuras de `Paper/figures`, PDF de
   `Biblio/` y `DocumentacionAuxiliar/`, algunas bases). Siguen en el repositorio y en LFS; se recuperan con
   `git checkout -- <ruta>`. No se deben confirmar esos borrados.
