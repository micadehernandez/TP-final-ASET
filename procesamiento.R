## ----paquetes----
#1. Carga de paquetes que voy a usar
library("tidyverse")
library("eph")
library("readxl")


## ----base----
#2. Cargar las bases de la EPH (individual) que estén en la carpeta bases/.
#Si se agrega otro trimestre a la carpeta, se carga automáticamente.
archivos <- list.files("bases", pattern = "usu_individual.*\\.xlsx$", full.names = TRUE)

EPH <- archivos %>%
  map(~ read_excel(.x, guess_max = 50000)) %>%
  bind_rows()

#Control: qué trimestres se cargaron y cuántos casos tiene cada uno.
EPH %>% count(ANO4, TRIMESTRE)


## ----códigos laborales----
#3. Sumar CAES, CNO y cambiar nombre a variables
#CAES.
EPH$PP04B_COD<-as.numeric(EPH$PP04B_COD)
EPH<-organize_caes(base=EPH)

#CNO.
EPH<-organize_cno(base = EPH)

#Renombrar variable de CNO Categoria a Caracter // Renombrar variable CAES a Rama de actividad.
EPH<-EPH %>%
  rename(CARACTER=CATEGORIA)

EPH<-EPH %>%
  rename(Rama.de.Actividad=caes_seccion_label)

#Limpiar las variables que no quiero.
EPH <- subset(EPH, select = -c(caes_version, PP04B_label, caes_seccion_cod, caes_division_cod, caes_division_label, caes_eph_cod, caes_eph_label))

#Renombrar las variables y categorías.
EPH$Sexo<-as.character(EPH$CH04)
EPH$Sexo[EPH$Sexo == 1] <- "Varón"
EPH$Sexo[EPH$Sexo == 2] <- "Mujer"

#Rangos etarios.
EPH <- EPH %>%
  mutate(Rango.etario = cut(CH06,
                            breaks = c(-Inf, 13, 24, 34, 49, 64, Inf),
                            labels = c("0 a 13", "14 a 24", "25 a 34", "35 a 49", "50 a 64", "65 y más")))


## ----crear variable informales----
#4. Crear variable Informales.
#Población: asalariados ocupados (CAT_OCUP == 3, ESTADO == 1).
#Informal = sin descuento jubilatorio (PP07H == 2). Formal = con descuento (PP07H == 1).
#El resto (no asalariados, desocupados, inactivos) queda como NA.
EPH <- EPH %>%
  mutate(Informales = case_when(ESTADO == 1 & CAT_OCUP == 3 & PP07H == 2 ~ 1,
                                ESTADO == 1 & CAT_OCUP == 3 & PP07H == 1 ~ 0))

EPH <- EPH %>%
  mutate(Informales = factor(Informales, levels = c(0, 1), labels = c("Formal", "Informal")))


## ----calcular ingreso por hora----
#5. Ingreso laboral por hora de la ocupación principal.
#P21 = ingreso mensual de la ocupación principal. PP3E_TOT = horas semanales en la ocupación principal.
#Las horas se multiplican por 4.3 (semanas promedio en un mes) para llevarlas a nivel mensual.
EPH <- EPH %>%
  mutate(Ingreso.por.hora = P21 / (PP3E_TOT * 4.3))


## ----cantidad de casos----
#6. Cantidad de casos de la muestra (sin ponderar), por rango etario y sexo. Gran Córdoba.
Casos.Córdoba <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  count(Rango.etario, Sexo, name = "Casos")


## ----calcular tasa actividad----
#7. Cálculo de Tasas de actividad. País y CBA
#a. Tasa de actividad país.
Actividad.País <- EPH %>%
  filter(CH06 >= 14) %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Desocupados = sum(PONDERA[ESTADO == 2]),
            Tasa.Actividad = 100 * ((Ocupados + Desocupados) / Poblacion))

#b. Tasa de actividad país por sexo.
Actividad.País.sexo <- EPH %>%
  filter(CH06 >= 14) %>%
  group_by(Sexo) %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Desocupados = sum(PONDERA[ESTADO == 2]),
            Tasa.Actividad = 100 * ((Ocupados + Desocupados) / Poblacion))

#c. Tasa de actividad Córdoba.
Actividad.Cba <- EPH %>%
  filter(CH06 >= 14) %>%
  filter(AGLOMERADO == 13) %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Desocupados = sum(PONDERA[ESTADO == 2]),
            Tasa.Actividad = 100 * ((Ocupados + Desocupados) / Poblacion))

#d. Tasa de actividad Córdoba por sexo.
Actividad.Cba.sexo <- EPH %>%
  filter(CH06 >= 14) %>%
  filter(AGLOMERADO == 13) %>%
  group_by(Sexo) %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Desocupados = sum(PONDERA[ESTADO == 2]),
            Tasa.Actividad = 100 * ((Ocupados + Desocupados) / Poblacion))


## ----calcular tasa empleo----
#8. Cálculo de Tasas de empleo. País y CBA
#a. País.
Empleo.País <- EPH %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Tasa.Empleo = 100 * (Ocupados / Poblacion))

#b. País por sexo.
Empleo.País.sexo <- EPH %>%
  group_by(Sexo) %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Tasa.Empleo = 100 * (Ocupados / Poblacion))

#c. Córdoba.
Empleo.Córdoba <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Tasa.Empleo = 100 * (Ocupados / Poblacion))

#d. Córdoba por sexo.
Empleo.Córdoba.sexo <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  group_by(Sexo) %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Tasa.Empleo = 100 * (Ocupados / Poblacion))


## ----calcular tasa desempleo----
#9. Cálculo de Tasas de desempleo. País y CBA
#a. País.
Desempleo.País <- EPH %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Desocupados = sum(PONDERA[ESTADO == 2]),
            Tasa.Desempleo = 100 * (Desocupados / (Ocupados + Desocupados)))

#b. País por sexo.
Desempleo.País.sexo <- EPH %>%
  group_by(Sexo) %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Desocupados = sum(PONDERA[ESTADO == 2]),
            Tasa.Desempleo = 100 * (Desocupados / (Ocupados + Desocupados)))

#c. Córdoba.
Desempleo.Córdoba <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Desocupados = sum(PONDERA[ESTADO == 2]),
            Tasa.Desempleo = 100 * (Desocupados / (Ocupados + Desocupados)))

#d. Córdoba por sexo.
Desempleo.Córdoba.sexo <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  group_by(Sexo) %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Desocupados = sum(PONDERA[ESTADO == 2]),
            Tasa.Desempleo = 100 * (Desocupados / (Ocupados + Desocupados)))


## ----calcular informalidad laboral----
#10. Cálculo de Informalidad laboral (sobre asalariados ocupados).

#a. Informalidad país.
Informalidad.País <- EPH %>%
  filter(Informales %in% c("Formal", "Informal")) %>%
  summarise(Asalariados = sum(PONDERA),
            Informales = sum(PONDERA[Informales == "Informal"]),
            Tasa.Informalidad = 100 * (Informales / Asalariados))

#b. Informalidad país por sexo.
Informalidad.País.sexo <- EPH %>%
  filter(Informales %in% c("Formal", "Informal")) %>%
  group_by(Sexo) %>%
  summarise(Asalariados = sum(PONDERA),
            Informales = sum(PONDERA[Informales == "Informal"]),
            Tasa.Informalidad = 100 * (Informales / Asalariados))

#c. Informalidad Córdoba.
Informalidad.Córdoba <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  filter(Informales %in% c("Formal", "Informal")) %>%
  summarise(Asalariados = sum(PONDERA),
            Informales = sum(PONDERA[Informales == "Informal"]),
            Tasa.Informalidad = 100 * (Informales / Asalariados))

#d. Informalidad Córdoba por sexo.
Informalidad.Córdoba.sexo <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  filter(Informales %in% c("Formal", "Informal")) %>%
  group_by(Sexo) %>%
  summarise(Asalariados = sum(PONDERA),
            Informales = sum(PONDERA[Informales == "Informal"]),
            Tasa.Informalidad = 100 * (Informales / Asalariados))

#e. Informalidad país por rango etario y sexo.
Informalidad.País.edad.sexo <- EPH %>%
  filter(Informales %in% c("Formal", "Informal")) %>%
  group_by(Rango.etario, Sexo) %>%
  summarise(Asalariados = sum(PONDERA),
            Informales = sum(PONDERA[Informales == "Informal"]),
            Tasa.Informalidad = 100 * (Informales / Asalariados),
            .groups = "drop")

#f. Informalidad Córdoba por rango etario y sexo.
#Ojo: el grupo de 65 y más tiene muy pocos casos (9 mujeres y 9 varones asalariados).
Informalidad.Córdoba.edad.sexo <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  filter(Informales %in% c("Formal", "Informal")) %>%
  group_by(Rango.etario, Sexo) %>%
  summarise(Asalariados = sum(PONDERA),
            Informales = sum(PONDERA[Informales == "Informal"]),
            Tasa.Informalidad = 100 * (Informales / Asalariados),
            .groups = "drop")


## ----calcular tasa subocupación----
#11. Cálculo de Tasas de subocupación. País y CBA
#a. País.
Subocupado.País <- EPH %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Desocupados = sum(PONDERA[ESTADO == 2]),
            Subocupados = sum(PONDERA[ESTADO == 1 & INTENSI == 1 & PP03J %in% c(1, 2)]),
            Tasa.Subocupados = 100 * (Subocupados / (Ocupados + Desocupados)))

#b. País por sexo.
Subocupado.País.sexo <- EPH %>%
  group_by(Sexo) %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Desocupados = sum(PONDERA[ESTADO == 2]),
            Subocupados = sum(PONDERA[ESTADO == 1 & INTENSI == 1 & PP03J %in% c(1, 2)]),
            Tasa.Subocupados = 100 * (Subocupados / (Ocupados + Desocupados)))

#c. Córdoba.
Subocupado.Córdoba <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Desocupados = sum(PONDERA[ESTADO == 2]),
            Subocupados = sum(PONDERA[ESTADO == 1 & INTENSI == 1 & PP03J %in% c(1, 2)]),
            Tasa.Subocupados = 100 * (Subocupados / (Ocupados + Desocupados)))

#d. Córdoba por sexo.
Subocupado.Córdoba.sexo <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  group_by(Sexo) %>%
  summarise(Poblacion = sum(PONDERA),
            Ocupados = sum(PONDERA[ESTADO == 1]),
            Desocupados = sum(PONDERA[ESTADO == 2]),
            Subocupados = sum(PONDERA[ESTADO == 1 & INTENSI == 1 & PP03J %in% c(1, 2)]),
            Tasa.Subocupados = 100 * (Subocupados / (Ocupados + Desocupados)))


## ----calcular ingresos y horas----
#12. Ingresos laborales y horas trabajadas en la ocupación principal.
#Se toman ocupados con ingreso y horas declarados (P21 > 0; PP3E_TOT entre 1 y 998, el 999 es Ns/Nr).
#Ingresos ponderados con PONDIIO (ponderador del ingreso de la ocupación principal). Horas ponderadas con PONDERA.
Ocupados.con.ingresos <- EPH %>%
  filter(ESTADO == 1) %>%
  filter(P21 > 0) %>%
  filter(PP3E_TOT > 0, PP3E_TOT < 999)

#a. País por sexo.
Ingresos.horas.País.sexo <- Ocupados.con.ingresos %>%
  group_by(Sexo) %>%
  summarise(Ingreso.promedio = weighted.mean(P21, w = PONDIIO),
            Horas.semanales = weighted.mean(PP3E_TOT, w = PONDERA),
            Ingreso.por.hora = weighted.mean(Ingreso.por.hora, w = PONDIIO))

#b. Córdoba por sexo.
Ingresos.horas.Córdoba.sexo <- Ocupados.con.ingresos %>%
  filter(AGLOMERADO == 13) %>%
  group_by(Sexo) %>%
  summarise(Ingreso.promedio = weighted.mean(P21, w = PONDIIO),
            Horas.semanales = weighted.mean(PP3E_TOT, w = PONDERA),
            Ingreso.por.hora = weighted.mean(Ingreso.por.hora, w = PONDIIO))

#c. País por sexo e informalidad (solo asalariados).
Ingresos.horas.País.sexo.informalidad <- Ocupados.con.ingresos %>%
  filter(Informales %in% c("Formal", "Informal")) %>%
  group_by(Informales, Sexo) %>%
  summarise(Ingreso.promedio = weighted.mean(P21, w = PONDIIO),
            Horas.semanales = weighted.mean(PP3E_TOT, w = PONDERA),
            Ingreso.por.hora = weighted.mean(Ingreso.por.hora, w = PONDIIO),
            .groups = "drop")

#d. Córdoba por sexo e informalidad (solo asalariados).
Ingresos.horas.Córdoba.sexo.informalidad <- Ocupados.con.ingresos %>%
  filter(AGLOMERADO == 13) %>%
  filter(Informales %in% c("Formal", "Informal")) %>%
  group_by(Informales, Sexo) %>%
  summarise(Ingreso.promedio = weighted.mean(P21, w = PONDIIO),
            Horas.semanales = weighted.mean(PP3E_TOT, w = PONDERA),
            Ingreso.por.hora = weighted.mean(Ingreso.por.hora, w = PONDIIO),
            .groups = "drop")

#e. País por sexo y calificación.
Ingresos.horas.País.sexo.calificacion <- Ocupados.con.ingresos %>%
  group_by(CALIFICACION, Sexo) %>%
  summarise(Ingreso.promedio = weighted.mean(P21, w = PONDIIO),
            Horas.semanales = weighted.mean(PP3E_TOT, w = PONDERA),
            Ingreso.por.hora = weighted.mean(Ingreso.por.hora, w = PONDIIO),
            .groups = "drop")

#f. Córdoba por sexo y calificación.
Ingresos.horas.Córdoba.sexo.calificacion <- Ocupados.con.ingresos %>%
  filter(AGLOMERADO == 13) %>%
  group_by(CALIFICACION, Sexo) %>%
  summarise(Ingreso.promedio = weighted.mean(P21, w = PONDIIO),
            Horas.semanales = weighted.mean(PP3E_TOT, w = PONDERA),
            Ingreso.por.hora = weighted.mean(Ingreso.por.hora, w = PONDIIO),
            .groups = "drop")


## ----transferencias del estado----
#13. Transferencias del Estado entre ocupados (sin jubilaciones).
#AUH y Asignación por Embarazo (V5_01_M), planes sociales (V5_02_M),
#seguro de desempleo (V4_M) y becas Progresar (V11_01_M).
EPH <- EPH %>%
  mutate(Recibe.AUH = V5_01_M > 0,
         Recibe.Plan = V5_02_M > 0,
         Recibe.Transferencia = V5_01_M > 0 | V5_02_M > 0 | V4_M > 0 | V11_01_M > 0)

#a. País por sexo.
Transferencias.País.sexo <- EPH %>%
  filter(ESTADO == 1) %>%
  group_by(Sexo) %>%
  summarise(Ocupados = sum(PONDERA),
            AUH = sum(PONDERA[Recibe.AUH]),
            Planes = sum(PONDERA[Recibe.Plan]),
            Alguna = sum(PONDERA[Recibe.Transferencia]),
            Porc.AUH = 100 * AUH / Ocupados,
            Porc.Planes = 100 * Planes / Ocupados,
            Porc.Alguna = 100 * Alguna / Ocupados)

#b. Córdoba por sexo.
Transferencias.Córdoba.sexo <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  filter(ESTADO == 1) %>%
  group_by(Sexo) %>%
  summarise(Ocupados = sum(PONDERA),
            AUH = sum(PONDERA[Recibe.AUH]),
            Planes = sum(PONDERA[Recibe.Plan]),
            Alguna = sum(PONDERA[Recibe.Transferencia]),
            Porc.AUH = 100 * AUH / Ocupados,
            Porc.Planes = 100 * Planes / Ocupados,
            Porc.Alguna = 100 * Alguna / Ocupados)


## ----CNO----
#14. CNO. Jerarquía y calificación laboral de los ocupados, según sexo.
#a. Jerarquía.
#País.
CNO.Jerarquía.País.sexo <- EPH %>%
  filter(ESTADO == 1) %>%
  group_by(JERARQUIA, Sexo) %>%
  summarise(Poblacion = sum(PONDERA, na.rm = TRUE), .groups = "drop") %>%
  group_by(Sexo) %>%
  mutate(Porcentaje = round((Poblacion / sum(Poblacion, na.rm = TRUE)) * 100, 2))

#Córdoba.
CNO.Jerarquía.Córdoba.sexo <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  filter(ESTADO == 1) %>%
  group_by(JERARQUIA, Sexo) %>%
  summarise(Poblacion = sum(PONDERA, na.rm = TRUE), .groups = "drop") %>%
  group_by(Sexo) %>%
  mutate(Porcentaje = round((Poblacion / sum(Poblacion, na.rm = TRUE)) * 100, 2))

#b. Calificación.
#País.
CNO.Calificación.País.sexo <- EPH %>%
  filter(ESTADO == 1) %>%
  group_by(CALIFICACION, Sexo) %>%
  summarise(Poblacion = sum(PONDERA, na.rm = TRUE), .groups = "drop") %>%
  group_by(Sexo) %>%
  mutate(Porcentaje = round((Poblacion / sum(Poblacion, na.rm = TRUE)) * 100, 2))

#Córdoba.
CNO.Calificación.Córdoba.sexo <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  filter(ESTADO == 1) %>%
  group_by(CALIFICACION, Sexo) %>%
  summarise(Poblacion = sum(PONDERA, na.rm = TRUE), .groups = "drop") %>%
  group_by(Sexo) %>%
  mutate(Porcentaje = round((Poblacion / sum(Poblacion, na.rm = TRUE)) * 100, 2))


## ----CAES----
#15. CAES. Ramas de actividad de los ocupados, según sexo.
#Separar Alimentación dentro de Industria.
EPH <- EPH %>%
  mutate(Rama.de.Actividad = case_when(
    PP04B_COD %in% c("1001":"1009") ~ "ALIMENTACION",
    TRUE ~ Rama.de.Actividad))

#a. Feminización de cada rama (% de mujeres y varones dentro de cada rama).
#País.
Caes.País.sexo <- EPH %>%
  filter(ESTADO == 1) %>%
  group_by(Rama.de.Actividad, Sexo) %>%
  summarise(Poblacion = sum(PONDERA, na.rm = TRUE), .groups = "drop") %>%
  group_by(Rama.de.Actividad) %>%
  mutate(Porcentaje = round((Poblacion / sum(Poblacion, na.rm = TRUE)) * 100, 2))

#Córdoba.
Caes.Córdoba.sexo <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  filter(ESTADO == 1) %>%
  group_by(Rama.de.Actividad, Sexo) %>%
  summarise(Poblacion = sum(PONDERA, na.rm = TRUE), .groups = "drop") %>%
  group_by(Rama.de.Actividad) %>%
  mutate(Porcentaje = round((Poblacion / sum(Poblacion, na.rm = TRUE)) * 100, 2))

#b. Distribución de mujeres y de varones entre las ramas (FTF).
#País.
Caes.País.FTF.sexo <- EPH %>%
  filter(ESTADO == 1) %>%
  group_by(Sexo, Rama.de.Actividad) %>%
  summarise(Poblacion = sum(PONDERA, na.rm = TRUE), .groups = "drop") %>%
  group_by(Sexo) %>%
  mutate(Porcentaje = round((Poblacion / sum(Poblacion, na.rm = TRUE)) * 100, 2))

#Córdoba.
Caes.Córdoba.FTF.sexo <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  filter(ESTADO == 1) %>%
  group_by(Sexo, Rama.de.Actividad) %>%
  summarise(Poblacion = sum(PONDERA, na.rm = TRUE), .groups = "drop") %>%
  group_by(Sexo) %>%
  mutate(Porcentaje = round((Poblacion / sum(Poblacion, na.rm = TRUE)) * 100, 2))

#c. Informalidad por rama y sexo (sobre asalariados).
#País.
Informalidad.País.rama.sexo <- EPH %>%
  filter(Informales %in% c("Formal", "Informal")) %>%
  group_by(Rama.de.Actividad, Sexo) %>%
  summarise(Asalariados = sum(PONDERA),
            Informales = sum(PONDERA[Informales == "Informal"]),
            Tasa.Informalidad = 100 * (Informales / Asalariados),
            .groups = "drop")

#Córdoba.
Informalidad.Córdoba.rama.sexo <- EPH %>%
  filter(AGLOMERADO == 13) %>%
  filter(Informales %in% c("Formal", "Informal")) %>%
  group_by(Rama.de.Actividad, Sexo) %>%
  summarise(Asalariados = sum(PONDERA),
            Informales = sum(PONDERA[Informales == "Informal"]),
            Tasa.Informalidad = 100 * (Informales / Asalariados),
            .groups = "drop")



## ----guardar resultados----
#16. Guardar todas las tablas en la carpeta resultados/, en formato .csv (para el informe y el dashboard).
dir.create("resultados", showWarnings = FALSE)

for (nombre in ls()) {
  objeto <- get(nombre)
  #Se guardan solo las tablas de resultados (no la base EPH ni las bases intermedias).
  if (is.data.frame(objeto) && !nombre %in% c("EPH", "Ocupados.con.ingresos")) {
    nombre.archivo <- chartr("áéíóúñÁÉÍÓÚÑ", "aeiounAEIOUN", nombre)
    write_csv(objeto, file.path("resultados", paste0(nombre.archivo, ".csv")))
  }
}


## ----graficos----
#17. Gráficos principales, guardados como .png en resultados/graficos/.
dir.create("resultados/graficos", showWarnings = FALSE)

colores <- c("Mujer" = "#7B3F8C", "Varón" = "#2A9D8F")
fuente <- paste0("Fuente: elaboración propia en base a EPH-INDEC, ", paste(unique(paste0(EPH$TRIMESTRE, "º trimestre ", EPH$ANO4)), collapse = ", "), ".")
tema <- theme_minimal(base_size = 12) +
  theme(legend.position = "top", legend.title = element_blank(), panel.grid.minor = element_blank(),
        plot.title.position = "plot", plot.title = element_text(face = "bold"),
        plot.caption = element_text(color = "grey40"))

#Gráfico de barras por sexo, comparando el total del país y Gran Córdoba.
grafico_regiones <- function(pais, cordoba, variable, titulo, archivo, eje = "%") {
  datos <- bind_rows(mutate(pais, Region = "Total país"), mutate(cordoba, Region = "Gran Córdoba")) %>%
    mutate(Region = factor(Region, levels = c("Total país", "Gran Córdoba")))
  grafico <- ggplot(datos, aes(x = Region, y = .data[[variable]], fill = Sexo)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    geom_text(aes(label = formatC(.data[[variable]], format = "f", digits = 1, decimal.mark = ",")), position = position_dodge(width = 0.8), vjust = -0.4, size = 3.5) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    scale_fill_manual(values = colores) +
    labs(title = titulo, x = NULL, y = eje, caption = fuente) +
    tema
  ggsave(file.path("resultados/graficos", archivo), grafico, width = 7, height = 4.5, dpi = 150, bg = "white")
}

#a. Cantidad de casos por rango etario y sexo. Gran Córdoba.
grafico.casos <- ggplot(Casos.Córdoba, aes(x = Rango.etario, y = Casos, fill = Sexo)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = Casos), position = position_dodge(width = 0.8), vjust = -0.4, size = 3.3) +
  scale_fill_manual(values = colores) +
  labs(title = "Casos de la muestra por rango etario y sexo. Gran Córdoba",
       x = "Rango etario", y = "Casos (sin ponderar)", caption = fuente) +
  tema
ggsave("resultados/graficos/01_casos_cordoba.png", grafico.casos, width = 7, height = 4.5, dpi = 150, bg = "white")

#b. Tasas por sexo.
grafico_regiones(Empleo.País.sexo, Empleo.Córdoba.sexo, "Tasa.Empleo",
                 "Tasa de empleo por sexo (%)", "02_tasa_empleo.png")
grafico_regiones(Desempleo.País.sexo, Desempleo.Córdoba.sexo, "Tasa.Desempleo",
                 "Tasa de desempleo por sexo (%)", "03_tasa_desempleo.png")
grafico_regiones(Informalidad.País.sexo, Informalidad.Córdoba.sexo, "Tasa.Informalidad",
                 "Tasa de informalidad de asalariados/as por sexo (%)", "04_informalidad_sexo.png")

#c. Informalidad por rango etario y sexo.
grafico.informalidad.edad <- bind_rows(mutate(Informalidad.País.edad.sexo, Region = "Total país"),
                                       mutate(Informalidad.Córdoba.edad.sexo, Region = "Gran Córdoba")) %>%
  filter(Rango.etario != "0 a 13") %>%
  mutate(Region = factor(Region, levels = c("Total país", "Gran Córdoba"))) %>%
  ggplot(aes(x = Rango.etario, y = Tasa.Informalidad, fill = Sexo)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_text(aes(label = round(Tasa.Informalidad)), position = position_dodge(width = 0.8), vjust = -0.4, size = 3) +
  facet_wrap(~ Region) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  scale_fill_manual(values = colores) +
  labs(title = "Tasa de informalidad de asalariados/as por rango etario y sexo (%)",
       x = "Rango etario", y = "%", caption = fuente) +
  tema
ggsave("resultados/graficos/05_informalidad_edad.png", grafico.informalidad.edad, width = 9, height = 4.5, dpi = 150, bg = "white")

#d. Ingresos y transferencias.
grafico_regiones(Ingresos.horas.País.sexo %>% mutate(Ingreso.miles = Ingreso.promedio / 1000),
                 Ingresos.horas.Córdoba.sexo %>% mutate(Ingreso.miles = Ingreso.promedio / 1000),
                 "Ingreso.miles", "Ingreso mensual promedio de la ocupación principal (miles de $)", "06_ingresos.png",
                 eje = "Miles de pesos")
grafico_regiones(Transferencias.País.sexo, Transferencias.Córdoba.sexo, "Porc.AUH",
                 "Ocupadas y ocupados que cobran AUH / Asig. por Embarazo (%)", "07_auh.png")


## ----log----
#18. Registrar cada vez que se corre el script en resultados/log_ejecuciones.csv.
archivo.log <- "resultados/log_ejecuciones.csv"
corridas.anteriores <- if (file.exists(archivo.log)) nrow(read_csv(archivo.log, show_col_types = FALSE)) else 0

registro <- tibble(Ejecucion = corridas.anteriores + 1,
                   Fecha.hora = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                   Bases.leidas = paste(basename(archivos), collapse = ", "),
                   Casos = nrow(EPH))

write_csv(registro, archivo.log, append = file.exists(archivo.log))



