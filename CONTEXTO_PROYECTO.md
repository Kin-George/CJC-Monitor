# Contexto del proyecto

Actualizado: 22 de noviembre de 2026.

## Repositorio

Este repositorio reúne investigación aplicada del Centro Javeriano de Competitividad y productos relacionados con productividad, empleo, educación y empresas en Colombia. El `README.md` de la raíz describe la estructura y enlaza los README de datos, código, artículos, informes y productos. La carpeta `Trazabilidad/` contiene el mapa y el manifiesto de archivos.

- `Datos/`: bases originales y procesadas; los microdatos GEIH de DANE no se redistribuyen.
- `Code/`: código de análisis y generación de productos.
- `Paper/`: fuentes, tablas y figuras de informes y artículos.
- `Outputs/`: resultados generados.
- `ProductosFinales/`: herramientas y entregables públicos.

## Informe 03: potencial de automatización e IA

El marco de resultados clasifica cada ocupación como **potencial alto**, **potencial bajo** o **potencial incierto**. La clasificación compara dos medidas distintas —tareas y habilidades— usando la mediana entre 418 ocupaciones con ambos puntajes. Los cortes equivalen al percentil 50; en la herramienta, ambos ejes se muestran de 0 a 100. Las participaciones nacionales GEIH 2025 son 27,1 % alto, 54,1 % bajo y 18,8 % incierto.

La herramienta es un HTML autónomo con JSON integrado:

- Fuente: `ProductosFinales/03/Interactivo/index.html`.
- Espejo para publicación: `ProductosFinales/03/Interactivo/docs/index.html`; mantener ambos sincronizados.
- El texto para público general debe ser sencillo. Los nombres técnicos OIT-NASK y AIOE se reservan para metodología o fuentes; el índice de habilidades se llama AIOE, no Pizzinelli.
- La herramienta incluye buscador de ocupaciones, clasificación, percentiles, ingreso y cantidad de ocupados, perfil por grupo, evolución 2021–2025, mapa de cuadrantes, comparaciones por subgrupos y ranking.

El informe LaTeX está en `C:\Users\jorge\Documents\Trabajo-Profesional\Informe_IA\main.tex` (fuera de la raíz de este repositorio) y sus figuras y tablas se generan desde `Informe_IA/code/03_analisis_incertidumbre.py`. Para regenerarlas se define `CJC_MONITOR_ROOT=C:/Users/jorge/Documents/Trabajo-Profesional/Javeriana`. El PDF se compila con pdflatex, bibtex y dos pasadas adicionales de pdflatex.

### Pendiente de la herramienta interactiva

La última solicitud del usuario quedó interrumpida antes de implementarse. Al continuar, actualizar la ficha de ocupación y el lenguaje de toda la herramienta:

1. Hacer más visible la clasificación y nombrarla **“Potencial alto de automatización relativa”**, **“Potencial bajo de automatización relativa”** o **“Potencial incierto de automatización relativa”**.
2. Ordenar las tarjetas de la ficha así: percentil de parecido de tareas con IA; percentil de parecido de habilidades con IA; personas ocupadas; ingreso.
3. Compactar la ficha para que la clasificación, las cuatro cifras y la distribución educativa se entiendan de un vistazo.
4. Aumentar el contraste entre los colores de los niveles educativos.
5. Aplicar los tres nombres de categoría en el resto de la herramienta y en textos, leyendas, filtros, tooltips y visualizaciones.

Antes de reescribir la plantilla del HTML, leer el estado actual de `index.html` y `docs/index.html`: algunas ediciones recientes se hicieron directamente sobre ambos. Probar búsquedas con categorías alto, bajo e incierto, revisar la ficha en escritorio y móvil, comprobar la distribución educativa y confirmar que los archivos fuente y espejo coinciden.

## Figuras GEIH: estructura del empleo

Se generaron figuras modernas por periodos 2010–2025, 2010–2019 y 2019–2025. Los scripts están en `Code/`; las salidas en `Outputs/Figures/` y `Paper/figures/`.

- Cambio estructural sectorial: productividad por trabajador frente a cambio en participación del empleo.
- Burbujas por tipo de empleo: el eje independiente incluye **solo trabajadores por cuenta propia** (posición GEIH 4); asalariados incluye posiciones 1, 2, 3 y jornaleros, que están codificados como 8 antes de 2021 y como 7 desde 2021.
- Barras apiladas por grupos de sectores: independientes por cuenta propia y asalariados. Patrones, familiares sin remuneración y otras posiciones quedan fuera de ambos segmentos. El tamaño/total de sector se interpreta según la nota de cada figura.
- No hay GEIH anual comparable para 2020.

## Convenciones de trabajo

- Verificar qué archivo se está editando antes de regenerar: el HTML publicado vive en `ProductosFinales/03/Interactivo/docs/index.html`.
- Mantener denominadores, población de análisis, regla de corte y unidades explícitos en análisis y figuras.
- En percentiles entre ocupaciones, decir que la posición se calcula entre ocupaciones, no entre personas; explicitar la regla de empates cuando afecte el corte.
- Mantener el lenguaje colombiano claro y evitar presentar el potencial de automatización como predicción de pérdida de empleo.
- No cambiar automáticamente el informe cuando la instrucción sea solo sobre la herramienta interactiva, ni viceversa.
