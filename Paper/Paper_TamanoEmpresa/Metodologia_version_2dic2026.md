# Beyond Formality: The Firm-Size Wage Premium in Colombia — cómo se hicieron los cálculos

Versión de referencia: PDF del 2 de diciembre de 2026 (Pardo y Orozco, 63 páginas), copia en `Firm_Size_Paper_2dic2026.pdf` en esta carpeta.
Nota escrita el 3 de diciembre de 2026 a partir del texto del PDF y del código local. **El código de esta versión no está en el disco:** el PDF dice que la reconstrucción del ingreso, la estimación y los resultados agregados están en una «carpeta de replicación del manuscrito» que no encontramos (ni en el disco ni en otras sesiones). Lo que sigue describe el método tal como lo reporta el paper; las variables de la GEIH marcadas «por verificar» son inferencias.

## 1. Datos y muestra
- **Fuente:** GEIH 2008–2019 y 2021–2025 (sin 2020), 12 meses por año, cortes transversales (no panel).
- **Universo:** ocupados de 15 a 120 años, con ingreso positivo del empleo principal, horas semanales válidas en ese empleo y datos completos en las variables de la regresión.
- **Exclusiones:** quienes ya reciben pensión (toda la muestra). Se descarta el ingreso del segundo empleo.
- **Tamaño:** 5.426.316 observaciones; 5.426.174 tras quitar 142 singletons de las celdas sector-departamento-año.
- **Exclusión por ingreso no positivo** (antes de las demás restricciones): 16,0 % de los ocupados en 2017, 8,5 % en 2019 y 3,1 % en 2025, casi todo por ingreso faltante.
- **Posición ocupacional (P6430):** 9 categorías; la muestra con ingreso positivo tiene 8 (2 trabajadores familiares sin remuneración; ninguno en negocios de otros hogares).
- **Ponderadores:** factores de expansión del DANE con proyecciones del censo 2018; 2010–2019 con el empalme del marco viejo y nuevo; 2008–2009 retroproyectados; 2021–2025 marco nuevo. El empleo anual es el promedio de los meses.

## 2. Variables
- **Ingreso mensual del empleo principal:** salario en efectivo + pagos en especie de alimentación y vivienda + ganancia del trabajo independiente o del negocio. (Variables GEIH por verificar: P6500, P6590/P6600 en especie, P6750 o P550 para independientes. No es INGLABO.)
- **Salario real por hora (pesos de 2025):** w = 12 × ingreso mensual / (52 × horas semanales) × IPC diciembre 2025 / IPC diciembre del año. IPC de fin de año, no promedio anual. (Horas por verificar: P6800 habituales frente a P6850 de la semana pasada.)
- **Tamaño de la empresa:** autorreportado. Categorías homogéneas: Solo, 2–3, 4–5, 6–10, 11–19, 20–30, 31–50, 51–100, 101+. Antes de 2021 P6870 (9 = 101+); desde 2021 P3069 (9 = 101–200, 10 = 201+, que se unen en 101+ salvo en la sección 5.7).
  - «Solo» = reporta trabajar solo, sin importar la posición (p. ej., la única empleada doméstica de un hogar).
  - Los contratistas del Estado se registran en 101+ aunque sean cuenta propia (instrucción del DANE).
- **Formalidad:** cotiza a pensión = formal (P6920 por verificar). Es formalidad del trabajador, no de la empresa.
- **Controles X:** mujer, edad, edad², educación en 4 grupos (preescolar o menos, primaria, secundaria, superior).
- **Sector:** 17 secciones CIIU; **departamentos:** 33; **celdas sector-departamento:** 559.

## 3. Modelos
Variable dependiente: ln(salario real por hora). Referencia: 101+.
- **Ec. (2):** dummies de tamaño + X + formalidad + efectos sector×año. Error estándar por sector.
- **Ec. (3):** añade efectos de posición ocupacional y cambia a sector×departamento×año. Error estándar por sector-departamento.
- **M0 (ec. 4):** tamaño × formalidad; perfil común entre posiciones ocupacionales.
- **M1 (ec. 5):** perfil de tamaño propio por posición ocupacional + brecha formal-informal por posición; mismo perfil para formales e informales.
- **M2 (ec. 6, preferido):** un intercepto por cada combinación posición × tamaño × formalidad + X + sector×departamento×año. Referencia normalizada: asalariado privado formal en 101+. Celdas vacías no sirven de origen ni destino.
- Brechas expresadas como 100 × (exp(Δ) − 1).
- **Dinámica (ec. 7):** M2 con interceptos y coeficientes de X por año; prueba 2008 frente a 2025 estimando ambos años juntos.
- **Elasticidad (ec. 8):** tamaños asignados 1, 2,5, 4,5, 8, 15, 25, 40,5, 75,5 y 150; ln(tamaño) con interacción por formalidad, controles de M0. También versión cruda, de pendiente común y cuadrática (ec. 16, rechazada).
- **Inferencia:** fixest; agrupamientos alternativos por sector, departamento, sector-departamento y dos vías (sector y departamento). p-valores sin ajuste por comparaciones múltiples.

## 4. Escenarios de ingreso (sección 5.6)
Base: los 22,56 millones de trabajadores de la muestra 2025, con M2.
1. Informales se formalizan en su mismo tamaño.
2. Formales pasan a 101+ siguiendo formales.
3. Informales pasan a 101+ siguiendo informales.
4. Todos pasan a formal 101+ (conservando su posición ocupacional).
5. Todos los cuenta propia informales pasan a asalariado privado formal en empresas de 2–3.

Cambio total = 100 × [Σ a·h·exp(ℓ contrafactual) / Σ a·h·exp(ℓ observado) − 1], con a = ponderador, h = horas semanales y ℓ = log del salario ajustado con los efectos fijos. Intervalo por método delta para el escenario 5. Chequeo de soporte: exigir al menos 1 o 30 observaciones en la celda de destino (sector, departamento, posición).

## 5. Cifras para validar una réplica
| Resultado | Valor publicado |
|---|---|
| Salario medio por hora 2025: solo / 101+ / todos | 6.394 / 16.549 / 10.103 pesos de 2025 |
| Participación del empleo 2025: solo / 2–10 / 11–100 / 101+ | 34,6 % / 26,5 % / 13,7 % / 25,2 % |
| Formales entre solos / 6–10 / 101+ (2025) | 8,3 % / 46,6 % / 98,0 % |
| Brecha solo (log), cuadro 5, columnas 1 a 4 | −1,028 / −0,832 / −0,613 / −0,372 |
| Brecha solo, cuadro 6, columnas 1 a 4 | −0,372 / −0,352 / −0,337 / −0,343 |
| M0: solo informal / formal | −27,0 % / −14,7 % |
| M2: asalariado privado solo, formal / informal | −14,0 % / −14,1 % |
| M2: cuenta propia solo, formal / informal | −35,0 % / −31,6 % |
| M2: asalariado privado 11–19, formal / informal | −11,6 % / +4,5 % |
| 2021–2025: asalariado formal 101–200 frente a 201+ | −6,2 % |
| Elasticidad: cruda / pendiente común / formales / informales | 0,205 / 0,060 / 0,041 / 0,097 |
| Escenario 4 (todos a formal 101+) | +44,9 % total; +76,6 % entre 17,00 millones de reasignados |
| Escenario 4 con al menos 30 observaciones en destino | +26,1 % (6,3 % si se exige en 2025) |
| Escenario 4 bajo M0 | +25,9 % |
| Productividad frente a EE. UU. | de 22,2 % a 32,2 % (OCDE, 2026) |

## 6. Qué hay en el disco y qué no
- `Code/Paper_TamanoEmpresa/03_Model.R` (junio de 2026): versión anterior del modelo (feols, sin M0–M2 ni escenarios). Lee la base con `geih_personas_data_path()` de `Code/_paths.R`.
- `Code/GEIH_Bases/CreacionPanelLimpio2008-2025_2.do`: construye la base anterior del paper (tamaño homogéneo, IPC de diciembre, factor de precios de 2025).
- `Datos/Processed/GEIH/Paper-GEIH_base_modelo_personas_2008_2025.dta`: borrada del disco el 15 de noviembre; recuperable con `git checkout -- <ruta>` (LFS). Según `Robustez_SegundoEmpleo/`, esa base tiene 5.268.514 filas y no reproduce las tablas publicadas en su momento; **tampoco corresponde a esta versión** (5.426.316).
- Microdatos crudos por año: `C:/Users/jorge/Documents/Databases/GEIH/GEIH_<año>_total.dta` (2008, 2010–2026).
- `Robustez_SegundoEmpleo/`: ejercicio previo pedido por el coautor (excluir a quienes tienen segundo empleo), con la correspondencia `persona_id`.

## 7. Para hacer cálculos nuevos
Lo ideal es pedir a Oliver la carpeta de replicación de esta versión (base y código). Sin ella, hay que reconstruir la base desde los GEIH anuales con las reglas de las secciones 1 y 2 y validar contra el cuadro de la sección 5 antes de estimar nada nuevo. Las extensiones discutidas (3 de diciembre): resultado central solo con asalariados; agregar ocupación (CIUO) y antigüedad (P6426); estabilidad de coeficientes de Oster (2019); excluir contratistas del Estado del grupo 101+; comparar el gradiente salarial con el de valor agregado por trabajador de EAM, EAC, EAS y EMICRON.
