# Perfil de los asalariados privados INFORMALES en empresas de más de 100 trabajadores (GEIH 2008–2025, sin 2020).
#
# Muestra según las reglas del paper "Beyond Formality" (versión del 2 dic 2026; ver Paper/Paper_TamanoEmpresa/Metodologia_version_2dic2026.md):
#   ocupados de 15 a 120 años; se excluye a quien ya es pensionado (P6920 = 3); ingreso positivo del empleo principal
#   (salario P6500 + especie alimentación P6590S1 + vivienda P6600S1 + ganancia independiente P6750, o P550/12); horas habituales
#   P6800 en (0, 168]; datos completos en sexo, edad, educación, tamaño, formalidad, departamento y posición.
# Grupo objetivo: P6430 = 1 (obrero o empleado de empresa particular), P6920 = 2 (no cotiza a pensión), tamaño 101+
#   (P6870 = 9 hasta 2019; P3069 = 9 o 10 desde 2021).
# Comparaciones: asalariados privados formales en 101+; asalariados privados informales en unidades de 2 a 10.
# Ponderador: fex_c_2011 > FEX_C18 > FEX_C (misma regla de la base anterior del paper); totales anuales = suma / número de meses.
#   Aviso: para 2010–2019 los archivos solo traen FEX_C, así que los totales de esos años pueden diferir de los del paper.
# Entradas: C:/Users/jorge/Documents/Databases/GEIH/GEIH_<año>_total.dta (2009: construccion/2009/GEIH_2009_total_fex_corregido.dta)
# Salidas : Outputs/tables/perfil_informales_101/*.csv  y  base_reducida_asalariados_privados.rds (local, no versionar)
# Uso     : Rscript Code/Paper_TamanoEmpresa/04_perfil_asalariados_informales_101.R   (desde la raíz de Javeriana)

suppressMessages({library(haven); library(dplyr); library(tidyr)})
GEIH <- Sys.getenv("GEIH_DIR", "C:/Users/jorge/Documents/Databases/GEIH")
OUT <- file.path("Outputs", "tables", "perfil_informales_101")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
anios <- c(2008:2019, 2021:2025)
archivo <- function(a) if (a == 2009) file.path(GEIH, "construccion", "2009", "GEIH_2009_total_fex_corregido.dta") else file.path(GEIH, sprintf("GEIH_%d_total.dta", a))
num <- function(x) suppressWarnings(as.numeric(as.character(zap_labels(x))))
pick <- function(nms, cands) { u <- toupper(nms); for (c in cands) { i <- match(toupper(c), u); if (!is.na(i)) return(nms[i]) }; NA_character_ }
monto <- function(x) { x <- num(x); x[x %in% c(98, 99, 999, 9999)] <- NA; x[x < 0] <- NA; x }

leer <- function(a) {
  f <- archivo(a)
  nms <- names(read_dta(f, n_max = 0))
  m <- list(mes = pick(nms, "MES"), fex = pick(nms, c("fex_c_2011", "FEX_C18", "FEX_C")), dpto = pick(nms, "DPTO"), clase = pick(nms, "CLASE"),
            sexo = pick(nms, c("P6020", "P3271", "SEXO")), edad = pick(nms, c("P6040", "EDAD")),
            educ = pick(nms, c("P3042", "NIVEL_MAS_ALTO", "P6210")), pos = pick(nms, "P6430"),   # 2022 trae SEXO, EDAD y NIVEL_MAS_ALTO (codificación de P3042)
            tam = pick(nms, c("P3069", "P6870")), pens = pick(nms, "P6920"), horas = pick(nms, "P6800"), sal = pick(nms, "P6500"),
            esp_al = pick(nms, "P6590S1"), esp_viv = pick(nms, "P6600S1"), gan = pick(nms, "P6750"), gan_anual = pick(nms, "P550"),
            antig = pick(nms, "P6426"), contrato = pick(nms, "P6440"), escrito = pick(nms, "P6450"), termino = pick(nms, "P6460"),
            misma = pick(nms, "P6400"), quien = pick(nms, "P6410"), salud = pick(nms, "P6090"), regimen = pick(nms, "P6100"),
            camara = pick(nms, "P3045S1"), rut = pick(nms, "P3045S2"), contador = pick(nms, "P3046"),
            ofic8 = pick(nms, "OFICIO_C8"), ofic = pick(nms, "OFICIO"), rama4 = pick(nms, "RAMA2D_R4"), oci = pick(nms, "OCI"))
  m <- m[!is.na(m)]
  d <- read_dta(f, col_select = all_of(unname(unlist(m))))
  names(d) <- names(m)[match(names(d), unlist(m))]
  for (v in setdiff(names(m), c("ofic8", "ofic", "rama4"))) d[[v]] <- num(d[[v]])
  for (v in intersect(c("ofic8", "ofic", "rama4"), names(d))) d[[v]] <- as.character(zap_labels(d[[v]]))
  for (v in c("antig", "contrato", "escrito", "termino", "misma", "quien", "salud", "regimen", "camara", "rut", "contador", "ofic8", "ofic", "rama4", "oci", "gan", "gan_anual", "esp_al", "esp_viv"))
    if (!v %in% names(d)) d[[v]] <- NA
  nmes <- length(unique(d$mes))
  ocupado <- if (all(is.na(d$oci))) !is.na(d$pos) else d$oci == 1
  d %>% mutate(anio = a, w = fex / nmes, ocupado = ocupado,
               ingreso = rowSums(cbind(monto(sal), monto(esp_al), monto(esp_viv), ifelse(is.na(monto(gan)), monto(gan_anual) / 12, monto(gan))), na.rm = TRUE),
               tam_cat = case_when(tam == 1 ~ "Solo", tam %in% 2:4 ~ "2 a 10", tam %in% 5:8 ~ "11 a 100", (a <= 2019 & tam == 9) | (a >= 2021 & tam %in% 9:10) ~ "101+"),
               tam_101 = case_when(a >= 2021 & tam == 9 ~ "101 a 200", a >= 2021 & tam == 10 ~ "201+"),
               educ4 = if (a >= 2021) case_when(educ %in% 1:2 ~ "Preescolar o menos", educ == 3 ~ "Primaria", educ %in% 4:6 ~ "Secundaria y media", educ %in% 7:13 ~ "Superior")
                       else case_when(educ %in% 1:2 ~ "Preescolar o menos", educ == 3 ~ "Primaria", educ %in% 4:5 ~ "Secundaria y media", educ == 6 ~ "Superior"),
               superior_tipo = if (a >= 2021) case_when(educ %in% 7:9 ~ "Técnica o tecnológica", educ %in% 10:13 ~ "Universitaria o posgrado") else NA_character_) %>%
    filter(ocupado, edad >= 15, edad <= 120, pens %in% 1:2, ingreso > 0, horas > 0, horas <= 168,
           sexo %in% 1:2, !is.na(educ4), !is.na(tam_cat), !is.na(dpto), pos %in% 1:9) %>%
    select(anio, w, mes, dpto, clase, sexo, edad, educ4, superior_tipo, pos, tam_cat, tam_101, pens, horas, ingreso, sal,
           antig, contrato, escrito, termino, misma, quien, salud, regimen, camara, rut, contador, ofic8, ofic, rama4)
}

# La base de la muestra se guarda localmente (no versionar) para no releer la GEIH; borrar el archivo para reconstruirla.
cache <- file.path(OUT, "base_muestra_paper.rds")
if (file.exists(cache)) base <- readRDS(cache) else {
  base <- bind_rows(lapply(anios, function(a) { cat("leyendo", a, "\n"); leer(a) }))
  saveRDS(base, cache)
}
cat("Muestra total (todas las posiciones):", nrow(base), "observaciones\n")

# ---- grupos ---------------------------------------------------------------------------------------------------------------
priv <- base %>% filter(pos == 1) %>%
  mutate(grupo = case_when(pens == 2 & tam_cat == "101+" ~ "Informales en 101+", pens == 1 & tam_cat == "101+" ~ "Formales en 101+",
                           pens == 2 & tam_cat == "2 a 10" ~ "Informales en 2 a 10"))
saveRDS(priv, file.path(OUT, "base_reducida_asalariados_privados.rds"))

# IPC de diciembre (mismos valores que la base del paper) para pesos de 2025
ipc <- c(`2008` = 69.80, `2009` = 71.20, `2010` = 73.45, `2011` = 76.19, `2012` = 78.05, `2013` = 79.56, `2014` = 82.47, `2015` = 88.05,
         `2016` = 93.11, `2017` = 96.92, `2018` = 100.00, `2019` = 103.80, `2021` = 111.41, `2022` = 126.03, `2023` = 137.72, `2024` = 144.88, `2025` = 152.27)
smmlv <- c(`2008` = 461500, `2009` = 496900, `2010` = 515000, `2011` = 535600, `2012` = 566700, `2013` = 589500, `2014` = 616000, `2015` = 644350,
           `2016` = 689455, `2017` = 737717, `2018` = 781242, `2019` = 828116, `2021` = 908526, `2022` = 1000000, `2023` = 1160000, `2024` = 1300000, `2025` = 1423500)
priv <- priv %>% mutate(salario_hora_real = ingreso * 12 / (52 * horas) * 152.27 / ipc[as.character(anio)],
                        ingreso_en_smmlv = ingreso / smmlv[as.character(anio)])

# ---- 1. Cuántos son, por año ----------------------------------------------------------------------------------------------
serie <- base %>% group_by(anio) %>% summarise(ocupados_muestra_millones = sum(w) / 1e6,
  asal_priv_millones = sum(w[pos == 1]) / 1e6, asal_priv_101_millones = sum(w[pos == 1 & tam_cat == "101+"]) / 1e6,
  informales_101_millones = sum(w[pos == 1 & tam_cat == "101+" & pens == 2]) / 1e6, n_informales_101 = sum(pos == 1 & tam_cat == "101+" & pens == 2), .groups = "drop") %>%
  mutate(pct_de_asal_priv_101 = 100 * informales_101_millones / asal_priv_101_millones, pct_de_ocupados = 100 * informales_101_millones / ocupados_muestra_millones)
write.csv(serie, file.path(OUT, "01_serie_cuantos_son.csv"), row.names = FALSE)
print(serie %>% mutate(across(where(is.double), ~ round(.x, 3))), n = 30)

# ---- 2. Perfil comparado (2025, y 2008 para el cambio) ---------------------------------------------------------------------
wmean <- function(x, w) sum(w[!is.na(x)] * x[!is.na(x)]) / sum(w[!is.na(x)])
wq <- function(x, w, p = .5) { k <- !is.na(x); o <- order(x[k]); xs <- x[k][o]; ws <- w[k][o]; xs[which(cumsum(ws) >= p * sum(ws))[1]] }
pct <- function(cond, w, base_cond = TRUE) { b <- base_cond & !is.na(cond); 100 * sum(w[b & cond]) / sum(w[b]) }
perfil <- function(d) {
  w <- d$w
  tibble(
    `Personas (millones)` = sum(w) / 1e6, `Observaciones` = nrow(d),
    `Mujeres (%)` = pct(d$sexo == 2, w), `Edad media` = wmean(d$edad, w),
    `15 a 24 años (%)` = pct(d$edad <= 24, w), `25 a 44 años (%)` = pct(d$edad >= 25 & d$edad <= 44, w), `45 años o más (%)` = pct(d$edad >= 45, w),
    `Preescolar o menos (%)` = pct(d$educ4 == "Preescolar o menos", w), `Primaria (%)` = pct(d$educ4 == "Primaria", w),
    `Secundaria y media (%)` = pct(d$educ4 == "Secundaria y media", w), `Superior (%)` = pct(d$educ4 == "Superior", w),
    `Superior técnica o tecnológica (%)` = pct(d$superior_tipo == "Técnica o tecnológica", w, !is.na(d$educ4)),
    `Superior universitaria o posgrado (%)` = pct(d$superior_tipo == "Universitaria o posgrado", w, !is.na(d$educ4)),
    `Cabecera municipal (%)` = pct(d$clase == 1, w),
    # P6440 (tiene contrato) no es comparable: desde 2015 los archivos solo traen el código 1 para todos los asalariados. Se usa P6450.
    `Contrato escrito (% del grupo)` = pct(d$escrito %in% 2, w, TRUE), `Contrato verbal (% del grupo)` = pct(d$escrito %in% 1, w, TRUE),
    `Término indefinido (% de escritos)` = pct(d$termino == 1, w, d$escrito == 2),
    `Contratado por un tercero (%)` = pct(d$misma == 2, w), `Vía empresa de servicios temporales (%)` = pct(d$misma == 2 & d$quien == 1, w),
    `Vía cooperativa de trabajo asociado (%)` = pct(d$misma == 2 & d$quien == 2, w),
    `Afiliado a salud (%)` = pct(d$salud == 1, w), `Régimen contributivo (% afiliados)` = pct(d$regimen == 1, w, d$salud == 1),
    `Régimen subsidiado (% afiliados)` = pct(d$regimen == 3, w, d$salud == 1),
    `Antigüedad mediana (meses)` = wq(ifelse(d$antig >= 0 & d$antig < 900, d$antig, NA), w),
    `Menos de 12 meses en la empresa (%)` = pct(d$antig < 12, w, d$antig >= 0 & d$antig < 900),
    `Horas semanales medias` = wmean(d$horas, w), `Más de 48 horas (%)` = pct(d$horas > 48, w),
    `Salario real por hora, mediana (pesos 2025)` = wq(d$salario_hora_real, w),
    `Ingreso mensual, mediana (veces el SMMLV)` = wq(d$ingreso_en_smmlv, w),
    `Gana menos de 0,95 SMMLV (%)` = pct(d$ingreso_en_smmlv < .95, w),
    `Entre 0,95 y 1,05 SMMLV (%)` = pct(d$ingreso_en_smmlv >= .95 & d$ingreso_en_smmlv <= 1.05, w),
    `Empresa registrada en Cámara de Comercio (%)` = pct(d$camara == 1, w, d$camara %in% 1:2),
    `Empresa de 201+ (% de 101+)` = pct(d$tam_101 == "201+", w, !is.na(d$tam_101)))
}
grupos <- c("Informales en 101+", "Formales en 101+", "Informales en 2 a 10")
periodos <- list(`2021-2025` = 2021:2025, `2025` = 2025, `2008` = 2008)
tab <- bind_rows(lapply(names(periodos), function(a) bind_rows(lapply(grupos, function(g) perfil(filter(priv, anio %in% periodos[[a]], grupo == g)) %>%
  mutate(Personas_aj = if (a == "2021-2025") NA else NA) %>% mutate(anio = a, grupo = g)))))
# en el periodo acumulado, "Personas" es el promedio anual
tab <- tab %>% mutate(`Personas (millones)` = ifelse(anio == "2021-2025", `Personas (millones)` / 5, `Personas (millones)`)) %>% select(-Personas_aj)
largo <- tab %>% pivot_longer(-c(anio, grupo), names_to = "indicador", values_to = "valor") %>%
  mutate(col = paste(grupo, anio)) %>% select(indicador, col, valor) %>% pivot_wider(names_from = col, values_from = valor)
largo <- largo[, c("indicador", paste(rep(grupos, each = 3), c("2021-2025", "2025", "2008")))]
write.csv(largo, file.path(OUT, "02_perfil_comparado_2008_2025.csv"), row.names = FALSE)
options(width = 220); print(largo %>% mutate(across(where(is.double), ~ round(.x, 1))), n = 60)

# ---- 3. Sector y ocupación (2025) -------------------------------------------------------------------------------------------
seccion <- function(r) { r <- suppressWarnings(as.integer(substr(gsub("\\D", "", r), 1, 2)))
  case_when(r <= 3 ~ "A Agropecuario", r <= 9 ~ "B Minería", r <= 33 ~ "C Industria", r <= 39 ~ "D-E Electricidad y agua", r <= 43 ~ "F Construcción",
            r <= 47 ~ "G Comercio", r <= 53 ~ "H Transporte", r <= 56 ~ "I Alojamiento y comidas", r <= 63 ~ "J Información y comunicaciones",
            r <= 66 ~ "K Financieras", r == 68 ~ "L Inmobiliarias", r <= 75 ~ "M Profesionales", r <= 82 ~ "N Servicios administrativos y de apoyo",
            r == 84 ~ "O Administración pública", r == 85 ~ "P Educación", r <= 88 ~ "Q Salud", r <= 93 ~ "R Artes", r <= 96 ~ "S Otros servicios",
            r <= 98 ~ "T Hogares", r == 99 ~ "U Extraterritoriales") }
gran_grupo <- c(`0` = "0 Fuerzas militares", `1` = "1 Directores y gerentes", `2` = "2 Profesionales", `3` = "3 Técnicos", `4` = "4 Apoyo administrativo",
                `5` = "5 Servicios y vendedores", `6` = "6 Agropecuarios calificados", `7` = "7 Oficiales y artesanos", `8` = "8 Operadores de máquinas", `9` = "9 Ocupaciones elementales")
# 2021-2025 acumulado: más observaciones
d25 <- priv %>% filter(anio %in% 2021:2025, grupo %in% grupos) %>% mutate(sector = seccion(rama4), ocupacion = gran_grupo[substr(gsub("\\D", "", ofic8), 1, 1)])
dist <- function(var) d25 %>% filter(!is.na(.data[[var]])) %>% group_by(grupo, cat = .data[[var]]) %>% summarise(w = sum(w), .groups = "drop") %>%
  group_by(grupo) %>% mutate(pct = 100 * w / sum(w)) %>% select(-w) %>% pivot_wider(names_from = grupo, values_from = pct, values_fill = 0) %>%
  arrange(desc(`Informales en 101+`))
sec <- dist("sector"); ocu <- dist("ocupacion")
write.csv(sec, file.path(OUT, "03_sector_2021_2025.csv"), row.names = FALSE); write.csv(ocu, file.path(OUT, "04_ocupacion_2021_2025.csv"), row.names = FALSE)
# Número de personas (miles, promedio anual 2021-2025) y observaciones muestrales por categoría y grupo
conteo <- function(var) d25 %>% filter(!is.na(.data[[var]])) %>% group_by(grupo, cat = .data[[var]]) %>%
  summarise(miles = sum(w) / 5 / 1e3, obs = n(), .groups = "drop") %>%
  pivot_wider(names_from = grupo, values_from = c(miles, obs), values_fill = 0, names_glue = "{grupo}__{.value}")
write.csv(conteo("sector"), file.path(OUT, "03b_sector_2021_2025_personas.csv"), row.names = FALSE)
write.csv(conteo("ocupacion"), file.path(OUT, "04b_ocupacion_2021_2025_personas.csv"), row.names = FALSE)
print(sec %>% mutate(across(where(is.double), ~ round(.x, 1)))); print(ocu %>% mutate(across(where(is.double), ~ round(.x, 1))))

# ---- 4. Departamentos (2025) --------------------------------------------------------------------------------------------------
dep <- priv %>% filter(anio %in% 2021:2025, pos == 1, tam_cat == "101+") %>% group_by(dpto) %>%
  summarise(informales_miles = sum(w[pens == 2]) / 5e3, asal_priv_101_miles = sum(w) / 5e3, .groups = "drop") %>%   # promedio anual 2021-2025
  mutate(pct_informal = 100 * informales_miles / asal_priv_101_miles, pct_del_total_informales = 100 * informales_miles / sum(informales_miles)) %>% arrange(desc(informales_miles))
write.csv(dep, file.path(OUT, "05_departamentos_2021_2025.csv"), row.names = FALSE)
print(head(dep %>% mutate(across(where(is.double), ~ round(.x, 1))), 12))
