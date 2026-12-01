# Figuras estáticas de la presentación: la historia del Mundial 2026 (guion en presentacion/guion.md).
# Mismos insumos y colores que el tablero.
# Uso, desde la raíz del repositorio:  py scripts/preparar_mundial.py  y luego  Rscript --vanilla presentacion/figuras.R
.libPaths(unique(c(file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", "4.6"), .libPaths())))
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(sf); library(ggplot2); library(scales); library(jsonlite) })
sf_use_s2(FALSE)
leer <- function(x) readRDS(file.path("app", "datos", paste0(x, ".rds")))
csv <- function(x) read.csv(file.path("app", "datos", paste0(x, ".csv.gz")), colClasses = c(listing_id = "character"), encoding = "UTF-8")
zonas <- leer("zonas"); alcaldias <- leer("alcaldias"); red <- leer("red"); perfiles <- leer("perfiles"); meta <- leer("meta")
jun <- read.csv("app/datos/mundial_anuncios.csv.gz", colClasses = c(listing_id = "character", host_id = "character"), encoding = "UTF-8")
mar <- csv("mundial_marzo"); jun23 <- csv("mundial_anuncios_2023"); mar23 <- csv("mundial_marzo_2023"); serie <- read.csv("app/datos/mundial_serie.csv") |> mutate(corte = as.Date(corte))
dir.create("presentacion/figuras", showWarnings = FALSE)
unlink(list.files("presentacion/figuras", full.names = TRUE))

ESTADIO <- c(lng = -99.1505, lat = 19.3029)
ANILLOS <- c("0 a 3 km", "3 a 6 km", "6 a 10 km", "10 a 15 km", "más de 15 km")
COL <- list(ink = "#111827", text = "#374151", muted = "#6b7280", grid = "#e5e7eb", presion = "#b42318", presion_l = "#f4b9a4",
            oferta = "#1f4e79", oferta_l = "#9db6d1", vivienda = "#2f7d68", gris = "#9aa3ad", gris_l = "#d5d9de", fondo = "#eef0f3")
ANI_COL <- setNames(c(COL$presion, "#1f4e79", "#4f77a3", "#8fa9c7", "#c3cfdd"), ANILLOS)
PERFIL_COL <- c(A = "#416B9A", B = "#2D8C82", C = "#C3A052", D = "#BE7468", E = "#8D7BA8", F = "#7C946E")
CORTO <- c(A = "Actividad e inmobiliario altos", B = "Actividad y servicios altos", C = "Índices intermedios",
           D = "Índices medios bajos", E = "Predominio inmobiliario", F = "Menor registro")
num <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",")
pct <- function(x, d = 0) paste0(num(x, d), " %")
FUENTE <- "Inter"

tema <- theme_minimal(base_family = FUENTE, base_size = 8.5) +
  theme(text = element_text(color = COL$text), axis.text = element_text(color = COL$muted, size = 7.3),
        axis.title = element_text(color = COL$text, size = 7.6), panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = COL$grid, linewidth = .3), legend.position = "top", legend.justification = "left",
        legend.title = element_blank(), legend.text = element_text(size = 7.4, color = COL$text), legend.key.size = unit(8, "pt"),
        legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(3, "pt"), plot.margin = margin(4, 8, 4, 4),
        plot.title = element_text(face = "bold", color = COL$ink, size = 9.2, margin = margin(0, 0, 3, 0)),
        plot.subtitle = element_text(color = COL$muted, size = 7.4, margin = margin(0, 0, 6, 0)),
        plot.title.position = "plot")
tema_mapa <- theme_void(base_family = FUENTE, base_size = 8.5) +
  theme(legend.position = "right", legend.title = element_text(size = 7.6, color = COL$ink, face = "bold"),
        legend.text = element_text(size = 7.2, color = COL$text), legend.key.size = unit(9, "pt"), plot.margin = margin(2, 2, 2, 2),
        plot.title = element_text(face = "bold", color = COL$ink, size = 9.2, margin = margin(0, 0, 3, 0)),
        plot.subtitle = element_text(color = COL$muted, size = 7.4, margin = margin(0, 0, 4, 0)), plot.title.position = "plot")
guardar <- function(p, nombre, ancho, alto) {
  png(file.path("presentacion/figuras", paste0(nombre, ".png")), width = ancho, height = alto, units = "in", res = 300, type = "cairo")
  print(p); invisible(dev.off()); cat("ok", nombre, "\n")
}
cifras <- list()

# Anuncios de junio con su zona (hexágono H3 de resolución 8) y perfil urbano
zdf <- st_drop_geometry(zonas)
jun <- jun |> left_join(zdf[, c("h3_8", "perfil")], by = "h3_8")
jun$entra <- jun$estado != "permanece"
jun$completo <- jun$completo %in% c("True", "TRUE", "1")

# ---------------------------------------------------------------- F1b la serie con 2023, solo para la presentación
# Eje por corte (no por fecha) con un hueco para 2024, que no tiene microdatos.
s <- serie |> arrange(corte) |> mutate(x = c(1:4, 6:10), et = meta$etiquetas[match(corte, meta$cortes)])
JUN25 <- s$anuncios[s$corte == as.Date("2025-06-25")]
s$ultimo <- s$corte == max(s$corte)
etq1 <- s |> filter(x %in% c(1, 4, 6, 9, 10))
f1 <- ggplot(s, aes(x, anuncios)) +
  annotate("rect", xmin = 4.45, xmax = 5.55, ymin = 0, ymax = 36000, fill = COL$fondo) +
  annotate("text", x = 5, y = 5000, label = "Sin datos\nde 2024", family = FUENTE, size = 2.2, color = COL$muted, lineheight = .9) +
  geom_line(data = s |> filter(x <= 4), color = COL$oferta, linewidth = .8) +
  geom_line(data = s |> filter(x >= 6, x <= 9), color = COL$oferta, linewidth = .8) +
  geom_line(data = s |> filter(x >= 9), color = COL$presion, linewidth = 1.2) +
  geom_point(aes(color = ultimo), size = 1.8) +
  geom_text(data = etq1, aes(label = num(anuncios), color = ultimo, vjust = ifelse(x %in% c(1, 9), 2, -1.1)), size = 2.4, family = FUENTE, fontface = "bold") +
  annotate("text", x = 9.85, y = 31430, label = "+38 % en tres meses", hjust = 1, family = FUENTE, size = 2.4, color = COL$presion, fontface = "bold") +
  # Partido inaugural del Mundial: 11 de junio de 2026, 73 de los 77 días entre los dos últimos cortes.
  annotate("segment", x = 9 + 73 / 77, xend = 9 + 73 / 77, y = 0, yend = 29600, linetype = "22", color = COL$ink, linewidth = .4) +
  annotate("text", x = 9 + 73 / 77 - .07, y = 5200, label = "Mundial", hjust = 1, vjust = 0, family = FUENTE, size = 2.6, fontface = "bold", color = COL$ink) +
  annotate("text", x = 9 + 73 / 77 - .07, y = 4700, label = "partido inaugural,
11 de junio", hjust = 1, vjust = 1, family = FUENTE, size = 2.2,
           color = COL$muted, lineheight = .9) +
  annotate("text", x = 7.6, y = 21300, label = "−14 % en nueve meses", family = FUENTE, size = 2.3, color = COL$oferta) +
  scale_color_manual(values = c(`FALSE` = COL$oferta, `TRUE` = COL$presion), guide = "none") +
  scale_x_continuous(breaks = s$x, labels = sub(" ", "\n", s$et), expand = expansion(add = c(.4, .4))) +
  scale_y_continuous(labels = label_comma(), limits = c(0, 36000), breaks = seq(0, 30000, 10000), expand = expansion(mult = c(0, 0))) +
  labs(title = "Tras caer 14 % en nueve meses, la oferta subió 38 % en solo tres",
       subtitle = "Anuncios activos de Airbnb en la Ciudad de México en cada corte de Inside Airbnb", x = NULL, y = "Anuncios activos") +
  tema + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(lineheight = .9))
guardar(f1, "f01_serie_historia", 6.9, 2.6)
# Reporte: misma serie sin título y con 2023 en gris, el color de la referencia sin Mundial en todo el reporte.
f1r <- f1 + labs(title = NULL, subtitle = NULL)
f1r$layers[[3]]$aes_params$colour <- COL$gris
f1r$layers[[7]]$data <- etq1 |> filter(x > 4)   # las cifras de 2023 se vuelven a poner abajo, en gris
f1r <- f1r + geom_point(data = s |> filter(x <= 4), color = COL$gris, size = 1.8) +
  geom_text(data = etq1 |> filter(x <= 4), aes(label = num(anuncios), vjust = ifelse(x == 1, 2, -1.1)), color = COL$muted,
            size = 2.4, family = FUENTE, fontface = "bold") +
  annotate("text", x = 2.5, y = 31500, label = "+5 % de marzo a junio de 2023, sin Mundial", family = FUENTE, size = 2.3, color = COL$muted)

# ---------------------------------------------------------------- F1 la serie: cinco cortes trimestrales continuos
# Los cortes de 2023 no se grafican: entre diciembre de 2023 y junio de 2025 no hay datos.
s <- serie |> filter(corte >= as.Date("2025-06-25")) |> arrange(corte) |> mutate(et = meta$etiquetas[match(corte, meta$cortes)], i = row_number())
JUN25 <- s$anuncios[1]
s$ultimo <- s$i == nrow(s)
f1 <- ggplot(s, aes(i, anuncios)) +
  geom_line(data = s |> filter(i <= 4), color = COL$oferta, linewidth = .9) +
  geom_line(data = s |> filter(i >= 4), color = COL$presion, linewidth = 1.4) +
  geom_point(aes(color = ultimo), size = 2.2) +
  geom_text(aes(label = num(anuncios), color = ultimo, vjust = ifelse(i == 4, 1.9, -1.1)), size = 2.6, family = FUENTE, fontface = "bold") +
  annotate("text", x = 4.62, y = 24300, label = "+38 %\nen tres meses", hjust = 0, lineheight = .9, family = FUENTE, size = 2.5, color = COL$presion, fontface = "bold") +
  annotate("text", x = 2.8, y = 21500, label = "−14 % en nueve meses", family = FUENTE, size = 2.4, color = COL$oferta) +
  scale_color_manual(values = c(`FALSE` = COL$oferta, `TRUE` = COL$presion), guide = "none") +
  scale_x_continuous(breaks = s$i, labels = s$et, expand = expansion(add = c(.3, .3))) +
  scale_y_continuous(labels = label_comma(), limits = c(0, 35000), breaks = seq(0, 30000, 10000), expand = expansion(mult = c(0, 0))) +
  labs(title = "Tras caer 14 % en nueve meses, la oferta subió 38 % en solo tres",
       subtitle = "Anuncios activos de Airbnb en la Ciudad de México en cada corte trimestral de Inside Airbnb", x = NULL, y = "Anuncios activos") +
  tema + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(color = COL$ink, size = 7.6))
guardar(f1, "f01_serie", 6.9, 2.5)

# ---------------------------------------------------------------- F2 crecimiento por anillo, 2026 frente a 2023
por_anillo <- function(m, j) data.frame(anillo = ANILLOS, marzo = as.numeric(table(factor(m$anillo, ANILLOS))), junio = as.numeric(table(factor(j$anillo, ANILLOS)))) |>
  mutate(crec = 100 * (junio / marzo - 1))
an <- por_anillo(mar, jun); an23 <- por_anillo(mar23, jun23)
cifras$anillos <- an; cifras$anillos_2023 <- an23
d2 <- bind_rows(an |> mutate(per = "2026"), an23 |> mutate(per = "2023")) |>
  mutate(anillo = factor(anillo, levels = rev(ANILLOS)), per = factor(per, c("2023", "2026")),
         relleno = ifelse(per == "2026", as.character(anillo), "2023"))
signo <- function(x) paste0(ifelse(x >= 0, "+", "−"), pct(abs(x)))
f2 <- ggplot(d2, aes(crec, anillo, fill = relleno, group = per)) +
  geom_col(width = .78, position = position_dodge(width = .8)) +
  geom_text(aes(x = crec + 3, label = signo(crec), color = per, fontface = ifelse(per == "2026", "bold", "plain")),
            position = position_dodge(width = .8), hjust = 0, size = 2.5, family = FUENTE) +
  scale_fill_manual(values = c(ANI_COL, `2023` = "#c3c8cf"), guide = "none") +
  scale_color_manual(values = c(`2026` = COL$ink, `2023` = COL$muted), guide = "none") +
  scale_x_continuous(limits = c(0, 168), expand = expansion(mult = c(0, 0))) +
  labs(title = "Junto al estadio la oferta más que se duplicó;
en 2023 apenas se movió",
       subtitle = "Cambio de anuncios de marzo a junio por distancia al\nEstadio Azteca. Barra gris: mismas fechas de 2023", x = NULL, y = NULL) +
  tema + theme(panel.grid.major = element_blank(), axis.text.x = element_blank(), axis.text.y = element_text(color = COL$ink, size = 7.6))
guardar(f2, "f02_anillos", 3.35, 2.75)
# Lámina: barras agrupadas con eje de porcentaje. 2026 en azul (rojo el anillo del estadio), 2023 en gris.
d2l <- bind_rows(an |> mutate(per = "2026"), an23 |> mutate(per = "2023")) |>
  mutate(anillo = factor(anillo, rev(ANILLOS)), per = factor(per, c("2023", "2026"), c("2023 · mismas fechas, sin Mundial", "2026 · 30 de marzo → 15 de junio, con Mundial")),
         col = case_when(grepl("^2023", per) ~ "#c3c8cf", anillo == "0 a 3 km" ~ COL$presion, TRUE ~ COL$oferta))
f2l <- ggplot(d2l, aes(crec, anillo, group = per)) +
  geom_col(aes(fill = per), position = position_dodge(width = .78), width = .72, fill = d2l$col) +
  geom_text(aes(x = crec + 1.5, label = signo(crec), color = per), position = position_dodge(width = .78), hjust = 0, size = 3.3, family = FUENTE, fontface = "bold") +
  geom_point(aes(fill = per), x = -100, shape = 22, size = 4.5, stroke = 0) +   # solo para la leyenda
  scale_fill_manual(values = c(COL$oferta, "#c3c8cf") |> setNames(rev(levels(d2l$per))), breaks = rev(levels(d2l$per)), name = NULL) +
  scale_color_manual(values = c("#6b7280", COL$ink) |> setNames(levels(d2l$per)), guide = "none") +
  scale_x_continuous(limits = c(0, 140), breaks = seq(0, 125, 25), labels = function(x) paste0(x, " %"), expand = expansion(mult = c(0, 0))) +
  labs(x = "Cambio en el número de anuncios, de marzo a junio", y = NULL) +
  tema + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(color = "#e5e7eb", linewidth = .3),
               axis.text.y = element_text(color = COL$ink, size = 11), axis.text.x = element_text(size = 9.5, color = COL$muted),
               axis.title.x = element_text(size = 9.5, color = COL$muted, margin = margin(8, 0, 0, 0)),
               axis.line.x = element_line(color = "#9ca3af", linewidth = .4), axis.ticks.x = element_line(color = "#9ca3af", linewidth = .3),
               legend.position = "top", legend.justification = "left", legend.direction = "horizontal", legend.text = element_text(size = 10),
               legend.key.spacing.x = unit(18, "pt"), plot.margin = margin(4, 10, 4, 4)) +
  guides(fill = guide_legend(override.aes = list(size = 5)))
guardar(f2l, "f02_anillos_lamina", 8.6, 3.8)

# ---------------------------------------------------------------- F3 mapa: dónde aparecieron los anuncios nuevos o que reaparecen
# Círculo: anuncios nuevos o que reaparecen en la zona. Variable categórica: el anillo.
km_e <- function(x, y) 6371 * 2 * asin(sqrt(sin((y - ESTADIO[["lat"]]) * pi / 360)^2 +
  cos(y * pi / 180) * cos(ESTADIO[["lat"]] * pi / 180) * sin((x - ESTADIO[["lng"]]) * pi / 360)^2))
anillo_de <- function(k) factor(as.character(cut(k, c(0, 3, 6, 10, 15, Inf), labels = ANILLOS, right = FALSE)), levels = ANILLOS)
cent <- suppressWarnings(st_centroid(zonas[, "h3_8"])) |> mutate(x = st_coordinates(geometry)[, 1], y = st_coordinates(geometry)[, 2]) |> st_drop_geometry()
ent_z <- jun |> filter(entra, !is.na(h3_8)) |> count(h3_8, name = "n") |> inner_join(cent, by = "h3_8")
cifras$entran_zonas <- nrow(ent_z)
# Zonas amplias (H3 de resolución 7, unos 5 km²), con el círculo en el centro de la zona, como en la vista de ciudad del tablero.
padre <- distinct(bind_rows(jun[, c("h3_8", "h3_7")], jun23[, c("h3_8", "h3_7")])) |> filter(!is.na(h3_8), !is.na(h3_7))
cent7 <- padre |> inner_join(cent, by = "h3_8") |> group_by(h3_7) |> summarise(x = mean(x), y = mean(y), .groups = "drop")
PER_ET <- c(`2023` = "2023 · 29 de marzo → 27 de junio", `2026` = "2026 · 30 de marzo → 15 de junio")
zonas7 <- function(j, per) j |> filter(estado != "permanece", !is.na(h3_7)) |> count(h3_7, name = "n") |> inner_join(cent7, by = "h3_7") |> mutate(per = per)
ent_z <- bind_rows(zonas7(jun23, "2023"), zonas7(jun, "2026"))
ent_z$anillo <- anillo_de(km_e(ent_z$x, ent_z$y))
tot <- ent_z |> group_by(per) |> summarise(n = sum(n))
PER_L <- c(`2023` = "2023 · sin Mundial", `2026` = "2026 · con Mundial")
PER_F <- c(`2023` = "29 de marzo → 27 de junio", `2026` = "30 de marzo → 15 de junio")
et_panel <- function(p) sprintf("%s · %s entraron
%s", PER_L[p], num(tot$n[match(p, tot$per)]), PER_F[p])
ent_z <- ent_z |> mutate(panel = factor(et_panel(per), levels = et_panel(c("2023", "2026")))) |>
  arrange(desc(anillo), n)
circulo <- function(r) { t <- seq(0, 2 * pi, length.out = 200)
  data.frame(r = r, x = ESTADIO[["lng"]] + r / (111.32 * cos(ESTADIO[["lat"]] * pi / 180)) * cos(t), y = ESTADIO[["lat"]] + r / 110.57 * sin(t)) }
aros <- bind_rows(lapply(c(3, 6, 10, 15), circulo))
etq_aros <- data.frame(r = c(3, 6, 10)) |> mutate(x = ESTADIO[["lng"]] + r / (111.32 * cos(ESTADIO[["lat"]] * pi / 180)) * cos(-pi / 5),
                                                  y = ESTADIO[["lat"]] + r / 110.57 * sin(-pi / 5))
ciudad <- st_union(alcaldias)
alc_lineas <- st_cast(st_boundary(alcaldias), "MULTILINESTRING")
rot <- suppressWarnings(st_point_on_surface(st_make_valid(alcaldias))) |>
  mutate(x = st_coordinates(geometry)[, 1], y = st_coordinates(geometry)[, 2]) |> st_drop_geometry() |>
  filter(alcaldia %in% c("Cuauhtémoc", "Miguel Hidalgo", "Benito Juárez", "Coyoacán", "Iztacalco", "Venustiano Carranza", "Álvaro Obregón", "Iztapalapa", "Tlalpan", "Azcapotzalco")) |>
  mutate(et = recode(alcaldia, "Venustiano Carranza" = "V. Carranza"),
         y = ifelse(alcaldia == "Tlalpan", 19.274, y), x = case_when(alcaldia == "Coyoacán" ~ x - .028, alcaldia == "Miguel Hidalgo" ~ x - .024, alcaldia == "Cuauhtémoc" ~ x + .012, alcaldia == "Álvaro Obregón" ~ -99.215, TRUE ~ x))
caja <- c(xmin = -99.255, xmax = -99.035, ymin = 19.255, ymax = 19.49)
f3 <- ggplot() +
  geom_sf(data = ciudad, fill = "#f6f7f9", color = NA) +
  facet_wrap(~panel) +
  geom_sf(data = alc_lineas, color = "#9aa3ad", linewidth = .3) +
  geom_path(data = aros, aes(x, y, group = r), linetype = "dashed", color = "#4b5563", linewidth = .3) +
  # Radio = mínimo + raíz del conteo, como en el tablero: las zonas chicas siguen visibles y el área crece con los anuncios.
  geom_point(data = ent_z, aes(x, y, size = sqrt(n), fill = anillo), alpha = .82, shape = 21, color = "white", stroke = .45) +
  geom_text(data = rot, aes(x, y, label = et), size = 2.2, family = FUENTE, color = "#374151", fontface = "bold", alpha = .85) +
  geom_label(data = etq_aros, aes(x, y, label = paste(r, "km")), size = 2.1, family = FUENTE, color = COL$text, fill = "white",
             linewidth = 0, label.padding = unit(1.2, "pt")) +
  annotate("point", x = ESTADIO[["lng"]], y = ESTADIO[["lat"]], shape = 21, size = 2.4, stroke = .9, fill = COL$ink, color = "white") +
  annotate("label", x = ESTADIO[["lng"]] - .006, y = ESTADIO[["lat"]] - .006, label = "Estadio Azteca", hjust = 1, vjust = 1, size = 2.5,
           family = FUENTE, fontface = "bold", color = COL$ink, fill = "white", linewidth = .2, label.r = unit(1.5, "pt")) +
  scale_fill_manual(values = ANI_COL, name = "Distancia al estadio", drop = FALSE) +
  scale_color_manual(values = ANI_COL, guide = "none", drop = FALSE) +
  scale_radius(range = c(1.1, 10.5), limits = c(0, sqrt(max(ent_z$n))), breaks = sqrt(c(10, 100, 500)), labels = c("10", "100", "500"),
               name = "Anuncios que\nentraron") +
  guides(fill = guide_legend(order = 1, override.aes = list(size = 3.2, alpha = 1)), size = guide_legend(order = 2, override.aes = list(fill = COL$gris, color = "white"))) +
  coord_sf(xlim = caja[c("xmin", "xmax")], ylim = caja[c("ymin", "ymax")], expand = FALSE) +
  labs(title = "En 2023 casi nada entró junto al estadio; en 2026 se llenó",
       subtitle = "Anuncios de junio que no estaban en marzo, por zona de unos 5 km². Misma escala en los dos años") +
  tema_mapa + theme(legend.spacing.y = unit(8, "pt"), panel.border = element_rect(fill = NA, color = "#e5e7eb", linewidth = .3),
                    strip.text = element_text(family = FUENTE, face = "bold", size = 8, color = COL$ink, hjust = 0, lineheight = 1.1, margin = margin(2, 0, 4, 2)),
                    panel.spacing = unit(8, "pt"))
guardar(f3, "f03_mapa_anillos", 6.9, 3.55)
CAJA_L <- c(xmin = -99.262, xmax = -99.008, ymin = 19.262, ymax = 19.488)
guardar(f3 + labs(title = NULL, subtitle = NULL) +
          coord_sf(xlim = CAJA_L[c("xmin", "xmax")], ylim = CAJA_L[c("ymin", "ymax")], expand = FALSE) +
          theme(legend.position = "right", legend.box = "vertical", legend.spacing.y = unit(16, "pt"),
                legend.title = element_text(size = 9, face = "bold"), legend.text = element_text(size = 8.5),
                strip.text = element_text(family = FUENTE, face = "bold", size = 10, color = COL$ink, hjust = 0, lineheight = 1.2, margin = margin(2, 0, 6, 2)),
                panel.spacing = unit(14, "pt")) +
          guides(fill = guide_legend(order = 1, override.aes = list(size = 4.2, alpha = 1)),
                 size = guide_legend(order = 2, override.aes = list(fill = COL$gris, color = "white"))),
        "f03_mapa_lamina", 9.6, 3.95)

# ---------------------------------------------------------------- F4 aumento por alcaldía: mapa y barras en una figura
alc <- full_join(count(mar, alcaldia, name = "marzo"), count(jun, alcaldia, name = "junio"), by = "alcaldia") |>
  filter(!is.na(alcaldia)) |> mutate(across(c(marzo, junio), ~ coalesce(.x, 0L)), aumento = junio - marzo) |> arrange(desc(aumento))
cifras$alcaldias <- alc
top4 <- 100 * sum(alc$aumento[1:4]) / sum(alc$aumento)
cifras$top4 <- top4
alc <- alc |> mutate(et = recode(alcaldia, "Cuajimalpa de Morelos" = "Cuajimalpa", "La Magdalena Contreras" = "Magdalena Contreras", "Gustavo A. Madero" = "GAM",
                                 "Venustiano Carranza" = "V. Carranza"),
                     top = row_number() <= 4,
                     clase = cut(aumento, c(-Inf, 100, 300, 1000, Inf), labels = c("menos de 100", "100 a 299", "300 a 999", "1,000 o más"), right = FALSE))
PAL_ALC <- c(`menos de 100` = "#e3eaf2", `100 a 299` = "#b3c6dc", `300 a 999` = "#6f95bf", `1,000 o más` = "#1f4e79")
am <- alcaldias |> select(alcaldia) |> inner_join(alc, by = "alcaldia")
pt <- suppressWarnings(st_point_on_surface(st_make_valid(am))) |> mutate(x = st_coordinates(geometry)[, 1], y = st_coordinates(geometry)[, 2]) |> st_drop_geometry()
# Rótulo en las cuatro que explican el aumento y en las alcaldías grandes; las demás se leen en las barras.
# Las tres alcaldías centrales son chicas: su rótulo va fuera, con una línea guía.
pt$et2 <- recode(pt$alcaldia, "Gustavo A. Madero" = "GAM")
fuera <- data.frame(alcaldia = c("Miguel Hidalgo", "Cuauhtémoc", "Benito Juárez"),
                    lx = c(-99.268, -99.07, -99.07), ly = c(19.432, 19.462, 19.392), hj = c(1, 0, 0))
pt <- pt |> left_join(fuera, by = "alcaldia") |> mutate(y = ifelse(alcaldia == "Iztapalapa", y - .022, y))
guia <- pt |> filter(!is.na(lx))
pt <- pt |> filter(alcaldia %in% c("Cuauhtémoc", "Miguel Hidalgo", "Benito Juárez", "Coyoacán", "Tlalpan", "Álvaro Obregón", "Iztapalapa",
                                   "Gustavo A. Madero", "Xochimilco", "Milpa Alta", "Tláhuac"))
m4 <- ggplot() +
  geom_sf(data = am, aes(fill = clase), color = "white", linewidth = .4) +
  geom_segment(data = guia, aes(x, y, xend = lx, yend = ly), color = COL$ink, linewidth = .25) +
  annotate("point", x = guia$x, y = guia$y, size = .5, color = "white") +
  geom_text(data = pt |> filter(is.na(lx)), aes(x, y, label = paste0(et2, "\n+", num(aumento)), color = top), size = 2.1, family = FUENTE, lineheight = .9, fontface = "bold") +
  geom_text(data = guia, aes(lx + ifelse(hj == 1, -.004, .004), ly, label = paste0(et2, "\n+", num(aumento)), hjust = hj), size = 2.1, family = FUENTE, lineheight = .9,
            fontface = "bold", color = COL$ink) +
  annotate("point", x = ESTADIO[["lng"]], y = ESTADIO[["lat"]], shape = 21, size = 1.6, fill = COL$presion, color = "white", stroke = .5) +
  scale_fill_manual(values = PAL_ALC, name = "Anuncios más,\nmarzo → junio", drop = FALSE) +
  scale_color_manual(values = c(`TRUE` = "white", `FALSE` = COL$ink), guide = "none") +
  coord_sf(xlim = c(-99.40, -98.94), expand = FALSE) + tema_mapa + theme(legend.position = c(.01, .99), legend.justification = c(0, 1), legend.key.size = unit(7, "pt"),
                                               legend.title = element_text(size = 6.6), legend.text = element_text(size = 6.3))
alc$et <- factor(alc$et, levels = rev(alc$et))
b4 <- ggplot(alc, aes(aumento, et, fill = top)) +
  geom_col(width = .7) +
  geom_text(aes(label = paste0("+", num(aumento))), hjust = -.15, size = 2.15, family = FUENTE, color = ifelse(alc$top, COL$ink, COL$muted),
            fontface = ifelse(alc$top, "bold", "plain")) +
  scale_fill_manual(values = c(`TRUE` = COL$oferta, `FALSE` = COL$gris_l), guide = "none") +
  scale_x_continuous(limits = c(0, max(alc$aumento) * 1.22), expand = expansion(mult = c(0, 0))) +
  labs(x = NULL, y = NULL) +
  tema + theme(panel.grid.major = element_blank(), axis.text.x = element_blank(), axis.text.y = element_text(color = COL$ink, size = 6.8))
f04 <- function(nombre, ancho, alto, titulo = TRUE) {
  png(file.path("presentacion/figuras", paste0(nombre, ".png")), width = ancho, height = alto, units = "in", res = 300, type = "cairo")
  grid::grid.newpage()
  if (titulo) {
    grid::grid.text(sprintf("Cuatro alcaldías explican %s del aumento", pct(top4)), x = grid::unit(4, "pt"), y = grid::unit(1, "npc") - grid::unit(9, "pt"),
                    hjust = 0, gp = grid::gpar(fontfamily = FUENTE, fontface = "bold", fontsize = 9.2, col = COL$ink))
    grid::grid.text("Anuncios en junio menos anuncios en marzo de 2026. En el mapa, el punto rojo es el Estadio Azteca",
                    x = grid::unit(4, "pt"), y = grid::unit(1, "npc") - grid::unit(21, "pt"), hjust = 0, gp = grid::gpar(fontfamily = FUENTE, fontsize = 7.4, col = COL$muted))
  }
  h <- if (titulo) .9 else 1
  print(m4, vp = grid::viewport(x = 0, y = 0, width = .54, height = h, just = c(0, 0)))
  print(b4, vp = grid::viewport(x = .55, y = 0, width = .45, height = h, just = c(0, 0)))
  invisible(dev.off()); cat("ok", nombre, "\n")
}
f04("f04_alcaldias", 6.9, 3.55)
f04("f04_alcaldias_lamina", 7.4, 3.3, titulo = FALSE)

# ---------------------------------------------------------------- F5 sin reseñas por estado
EST_ET <- c(permanece = "Ya estaban\nen marzo", reaparece = "Reaparecen", nuevo = "Nunca vistos")
sr <- jun |> group_by(estado) |> summarise(n = n(), pct = 100 * mean(sin_resenas), .groups = "drop") |>
  mutate(et = factor(EST_ET[estado], levels = EST_ET))
cifras$sin_resenas <- sr
f5 <- ggplot(sr, aes(et, pct, fill = estado == "nuevo")) +
  geom_col(width = .62) +
  geom_text(aes(label = pct(pct)), vjust = -.5, size = 3, family = FUENTE, fontface = "bold", color = ifelse(sr$estado == "nuevo", COL$presion, COL$ink)) +
  geom_text(aes(y = 0, label = paste(num(n), "anuncios")), vjust = 1.6, size = 2.1, family = FUENTE, color = COL$muted) +
  scale_fill_manual(values = c(`TRUE` = COL$presion, `FALSE` = COL$oferta_l), guide = "none") +
  scale_y_continuous(limits = c(-6, 72), breaks = seq(0, 60, 20), labels = function(x) paste0(x, " %"), expand = expansion(mult = c(0, 0))) +
  labs(title = "Seis de cada diez anuncios nunca vistos\nno tienen reseñas",
       subtitle = "Anuncios de junio de 2026 sin ninguna reseña", x = NULL, y = NULL) +
  tema + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(color = COL$ink, size = 7.6, lineheight = .9), plot.margin = margin(4, 8, 8, 4))
guardar(f5, "f05_resenas", 3.35, 2.95)

# ---------------------------------------------------------------- F6 tamaño de la cuenta
TAM <- c("1", "2 a 4", "5 a 19", "20 o más")
tm <- bind_rows(jun |> filter(estado == "nuevo") |> count(tamano) |> mutate(g = "Nunca vistos"),
                jun |> count(tamano) |> mutate(g = "Todos los anuncios de junio")) |>
  group_by(g) |> mutate(p = 100 * n / sum(n)) |> ungroup() |> mutate(tamano = factor(tamano, levels = TAM),
                                                                    g = factor(g, levels = c("Nunca vistos", "Todos los anuncios de junio")))
cifras$tamano <- tm
f6 <- ggplot(tm, aes(tamano, p, fill = g)) +
  geom_col(position = position_dodge(.74), width = .68) +
  geom_text(aes(label = pct(p)), position = position_dodge(.74), vjust = -.5, size = 2.3, family = FUENTE, color = COL$ink) +
  scale_fill_manual(values = c(`Nunca vistos` = COL$presion, `Todos los anuncios de junio` = COL$gris_l)) +
  scale_y_continuous(limits = c(0, 50), labels = function(x) paste0(x, " %"), expand = expansion(mult = c(0, 0))) +
  labs(title = "Los nunca vistos vienen más de cuentas\ncon un solo anuncio",
       subtitle = "Reparto según cuántos anuncios tiene la cuenta", x = "Anuncios de la cuenta", y = NULL) +
  tema + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(color = COL$ink, size = 7.6))
guardar(f6, "f06_cuentas", 3.35, 2.95)

# ---------------------------------------------------------------- F7 red de alcaldías (posiciones esquemáticas con orientación geográfica)
ULTIMO <- meta$ultimo
POS <- tribble(~alcaldia, ~x, ~y,
  "Azcapotzalco", -1.3, 2.3, "Gustavo A. Madero", 1.0, 2.5, "Miguel Hidalgo", -1.5, 1.0, "Cuauhtémoc", 0.2, 1.05,
  "Venustiano Carranza", 1.9, 1.2, "Iztacalco", 2.3, 0.1, "Benito Juárez", -0.3, -0.5, "Álvaro Obregón", -1.9, -0.75,
  "Cuajimalpa de Morelos", -3.2, -0.05, "Coyoacán", 0.5, -1.85, "Iztapalapa", 2.3, -1.3, "Tlalpan", -0.6, -2.95,
  "Xochimilco", 1.4, -2.95, "La Magdalena Contreras", -2.4, -2.2, "Tláhuac", 2.9, -2.6, "Milpa Alta", 2.4, -3.6)
nod <- red$nodos |> filter(corte == ULTIMO) |> inner_join(POS, by = "alcaldia")
ari <- red$aristas |> filter(corte == ULTIMO, cuentas >= 15) |>
  inner_join(POS, by = c("desde" = "alcaldia")) |> inner_join(POS, by = c("hasta" = "alcaldia"), suffix = c("", "_h")) |> arrange(cuentas)
nod <- nod |> filter(alcaldia %in% c(ari$desde, ari$hasta))
nod$corto <- recode(nod$alcaldia, "Cuajimalpa de Morelos" = "Cuajimalpa", "La Magdalena Contreras" = "Magdalena Contreras")
radio <- sqrt(nod$anuncios / max(nod$anuncios)); nod$arriba <- nod$alcaldia %in% c("Cuauhtémoc", "Miguel Hidalgo", "Azcapotzalco")
cifras$aristas_top <- red$aristas |> filter(corte == ULTIMO) |> arrange(desc(cuentas)) |> head(5)
f7 <- ggplot() +
  geom_segment(data = ari, aes(x, y, xend = x_h, yend = y_h, linewidth = cuentas, color = cuentas >= 70), lineend = "round") +
  geom_point(data = nod, aes(x, y, size = anuncios, fill = multi_pct), shape = 21, color = "white", stroke = .6) +
  geom_text(data = nod, aes(x, ifelse(arriba, y + .2 + .55 * radio, y - .2 - .55 * radio), label = corto, vjust = ifelse(arriba, 0, 1)),
            size = 2.3, family = FUENTE, color = COL$ink) +
  geom_label(data = ari |> filter(cuentas >= 70), aes((x + x_h) / 2, (y + y_h) / 2, label = cuentas), size = 2.15, family = FUENTE,
             color = COL$presion, fill = "white", linewidth = 0, label.padding = unit(1.2, "pt")) +
  scale_linewidth(range = c(.3, 4), guide = "none") +
  scale_color_manual(values = c(`FALSE` = "#b8c0ca", `TRUE` = COL$presion), guide = "none") +
  scale_size_area(max_size = 17, breaks = c(1000, 5000, 14000), labels = label_comma(), name = "Anuncios en la alcaldía") +
  scale_fill_gradient(low = "#dbe4ee", high = "#16375a", limits = c(0, 45), oob = squish, name = "% de anuncios de cuentas\nque publican en varias alcaldías") +
  guides(size = guide_legend(override.aes = list(fill = "#9aa3ad", color = "white"), order = 1), fill = guide_colorbar(order = 2, barheight = unit(50, "pt"))) +
  coord_equal(xlim = c(-3.7, 3.4), ylim = c(-3.6, 2.8)) +
  labs(title = "Las cuentas con anuncios en varias alcaldías unen sobre todo el centro",
       subtitle = "Cada vínculo une dos alcaldías donde las mismas cuentas tienen anuncios
(15 cuentas o más; en rojo, 70 o más). Junio de 2026") +
  tema_mapa + theme(legend.box = "vertical", legend.spacing.y = unit(8, "pt"))
guardar(f7, "f07_red", 6.9, 3.75)
guardar(f7 + labs(title = NULL, subtitle = NULL), "f07_red_lamina", 6.6, 3.5)

# cuentas en varias alcaldías (junio de 2026)
ct <- jun |> filter(!is.na(alcaldia)) |> group_by(host_id) |> summarise(alc = n_distinct(alcaldia), n = n(), .groups = "drop")
cifras$cuentas <- list(total = nrow(ct), varias = sum(ct$alc > 1), pct_cuentas = 100 * mean(ct$alc > 1),
                       pct_anuncios = 100 * sum(ct$n[ct$alc > 1]) / sum(ct$n))

# ---------------------------------------------------------------- F8 precio por anillo
pr <- jun |> filter(!is.na(precio), precio > 0) |>
  mutate(grupo = factor(ifelse(entra, "Nuevos o que reaparecen", "Ya estaban en marzo"), levels = c("Ya estaban en marzo", "Nuevos o que reaparecen")),
         anillo = factor(anillo, levels = ANILLOS))
med8 <- pr |> group_by(anillo, grupo) |>
  summarise(p10 = quantile(precio, .1), p25 = quantile(precio, .25), m = median(precio), p75 = quantile(precio, .75),
            p90 = quantile(precio, .9), n = n(), .groups = "drop")
cifras$precios <- med8
cifras$precio_fuera6 <- pr |> filter(anillo %in% ANILLOS[3:5]) |> group_by(grupo) |> summarise(m = median(precio), n = n())
f8 <- ggplot(med8, aes(anillo, fill = grupo, color = grupo)) +
  geom_boxplot(aes(ymin = p10, lower = p25, middle = m, upper = p75, ymax = p90), stat = "identity",
               position = position_dodge(.76), width = .62, alpha = .5, linewidth = .35) +
  geom_text(aes(y = p90 * 1.08, label = paste0("$", num(m)), group = grupo), position = position_dodge(.76), vjust = 0,
            size = 2.3, family = FUENTE, fontface = "bold", show.legend = FALSE) +
  scale_fill_manual(values = c(`Ya estaban en marzo` = COL$gris, `Nuevos o que reaparecen` = COL$presion)) +
  scale_color_manual(values = c(`Ya estaban en marzo` = "#4b5563", `Nuevos o que reaparecen` = COL$presion)) +
  scale_y_log10(breaks = c(300, 500, 1000, 2000, 4000, 8000), labels = function(x) paste0("$", num(x))) +
  coord_cartesian(ylim = c(300, 12000)) +
  labs(title = "Solo a menos de 3 km los anuncios que entraron piden claramente más",
       subtitle = "Precio por noche publicado en junio de 2026 (pesos, escala logarítmica). Caja: mitad central; bigotes: percentiles 10 y 90; cifra: mediana",
       x = "Distancia al Estadio Azteca", y = NULL) +
  tema + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(color = COL$ink, size = 7.6))
guardar(f8, "f08_precio", 6.9, 2.9)
guardar(f8 + labs(title = NULL, subtitle = NULL), "f08_precio_lamina", 7.6, 3.4)

# ---------------------------------------------------------------- F9 mapa de perfiles urbanos
zp <- zonas |> mutate(perfil = factor(perfil, levels = names(PERFIL_COL)))
cp <- st_bbox(zp[!is.na(zp$perfil), ])
f9 <- ggplot() +
  geom_sf(data = zp, aes(fill = perfil), color = "white", linewidth = .05) +
  geom_sf(data = alc_lineas, color = "#4b5563", linewidth = .22) +
  annotate("point", x = ESTADIO[["lng"]], y = ESTADIO[["lat"]], shape = 4, size = 2, stroke = .9, color = COL$ink) +
  scale_fill_manual(values = PERFIL_COL, na.value = "#eceef1", labels = c(paste0(names(PERFIL_COL), ". ", CORTO), "Sin contexto suficiente")) +
  coord_sf(xlim = c(cp[["xmin"]], cp[["xmax"]]), ylim = c(cp[["ymin"]], cp[["ymax"]]), expand = FALSE) +
  labs(title = "El perfil A ocupa el centro y el poniente",
       subtitle = "Perfil urbano de cada zona (112 variables, sin datos\nde Airbnb). La cruz marca el Estadio Azteca") +
  tema_mapa + theme(legend.position = "bottom", legend.direction = "vertical", legend.title = element_blank(), legend.margin = margin(3, 0, 0, 0)) +
  guides(fill = guide_legend(ncol = 2))
guardar(f9, "f09_mapa_perfiles", 3.35, 4.55)

# ---------------------------------------------------------------- F10 presión por perfil
con <- zdf |> filter(censo_ok)
PRES_CIUDAD <- 1000 * sum(con$completos) / sum(con$viviendas)
PRES_CIUDAD_MAR <- 1000 * sum(con$completos_mar, na.rm = TRUE) / sum(con$viviendas)
comp <- zdf |> filter(comparable, !is.na(perfil)) |> mutate(y = pmax(presion, .05), perfil = factor(perfil, levels = names(PERFIL_COL)))
nuevos_comp <- jun |> filter(entra, completo, h3_8 %in% comp$h3_8)
bal <- comp |> group_by(perfil) |> summarise(viv = sum(viviendas), med = median(presion), .groups = "drop") |>
  mutate(viv_pct = 100 * viv / sum(viv)) |>
  left_join(nuevos_comp |> count(perfil, name = "nuevos") |> mutate(perfil = factor(perfil, levels = names(PERFIL_COL))), by = "perfil") |>
  mutate(nuevos_pct = 100 * nuevos / sum(nuevos))
cifras$perfiles <- bal
cifras$presion <- list(ciudad_jun = PRES_CIUDAD, ciudad_mar = PRES_CIUDAD_MAR,
  A_jun = with(con |> filter(perfil == "A"), 1000 * sum(completos) / sum(viviendas)),
  A_mar = with(con |> filter(perfil == "A"), 1000 * sum(completos_mar, na.rm = TRUE) / sum(viviendas)))
f10 <- ggplot(comp, aes(perfil, y)) +
  geom_hline(yintercept = PRES_CIUDAD, color = COL$ink, linewidth = .35, linetype = "dashed") +
  annotate("text", x = 1.34, y = PRES_CIUDAD * 1.2, label = sprintf("Ciudad: %s", num(PRES_CIUDAD, 1)), hjust = 0, vjust = 0, size = 2.2,
           family = FUENTE, color = COL$ink) +
  geom_boxplot(aes(fill = perfil, color = perfil), width = .55, alpha = .55, linewidth = .35, outlier.size = .5, outlier.alpha = .5, median.linewidth = .8) +
  geom_text(data = bal, aes(perfil, 2400, label = sprintf("%s de la vivienda\n%s de los que entraron", pct(viv_pct), pct(nuevos_pct))),
            size = 2.05, family = FUENTE, color = COL$text, lineheight = .9, vjust = 1) +
  scale_fill_manual(values = PERFIL_COL, guide = "none") + scale_color_manual(values = PERFIL_COL, guide = "none") +
  scale_y_log10(breaks = c(.1, 1, 10, 100), labels = c("0.1", "1", "10", "100")) + coord_cartesian(ylim = c(.05, 2600)) +
  scale_x_discrete(labels = function(k) paste0(k, ". ", gsub(" e ", " e\n", gsub(" y ", " y\n", gsub("Índices ", "Índices\n", gsub("Predominio ", "Predominio\n", gsub("Menor ", "Menor\n", CORTO[k]))))))) +
  labs(title = sprintf("%s de los alojamientos completos que entraron cayeron en el perfil A, que tiene %s de la vivienda", pct(bal$nuevos_pct[bal$perfil == "A"]), pct(bal$viv_pct[bal$perfil == "A"])),
       subtitle = "Alojamientos completos por cada 1,000 viviendas en cada zona, junio de 2026 (escala logarítmica; las zonas sin completos van en la base).\nArriba: parte de la vivienda habitada y de los alojamientos completos nuevos o que reaparecen en cada perfil",
       x = NULL, y = "Completos por 1,000 viviendas") +
  tema + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(size = 6.8, color = COL$ink, lineheight = .9))
guardar(f10, "f10_presion_perfil", 6.9, 3.0)

# ---------------------------------------------------------------- F11 vivienda: dónde ya había más Airbnb antes del aumento
# Nivel de cada zona según los alojamientos completos por cada 1,000 viviendas en MARZO de 2026 (antes del aumento), para no
# clasificar las zonas con los mismos anuncios que se quieren contar. Mismo cálculo que el tablero.
BANDAS <- c("Pocos", "Algunos", "Muchos")
BANDA_COL <- c(Pocos = "#cfe0d8", Algunos = "#eea58c", Muchos = COL$presion)
ent8 <- jun |> filter(entra, !is.na(h3_8)) |> count(h3_8, name = "entran")
zb <- zdf |> filter(comparable) |> left_join(ent8, by = "h3_8") |>
  mutate(entran = coalesce(entran, 0L), completos_mar = coalesce(completos_mar, 0L), pres_mar = 1000 * completos_mar / viviendas,
         banda = factor(as.character(cut(pres_mar, c(-Inf, 5, 20, Inf), labels = BANDAS, right = FALSE)), BANDAS))
vb <- zb |> group_by(banda) |>
  summarise(zonas = n(), viviendas = sum(viviendas), comp_mar = sum(completos_mar), comp_jun = sum(completos), entran = sum(entran), .groups = "drop") |>
  mutate(viv = 100 * viviendas / sum(viviendas), ent = 100 * entran / sum(entran), x1000 = 1000 * entran / viviendas,
         uno_mar = viviendas / comp_mar, uno_jun = viviendas / comp_jun)
cifras$bandas <- vb
# Junto al estadio: zonas cuyo centro está a menos de 3 km del Estadio Azteca (mismas zonas y viviendas).
zdf$km_est <- km_e(cent$x[match(zdf$h3_8, cent$h3_8)], cent$y[match(zdf$h3_8, cent$h3_8)])
EST3 <- zdf |> filter(km_est < 3, viviendas > 0) |> left_join(ent8, by = "h3_8") |>
  summarise(zonas = n(), viviendas = sum(viviendas), comp_mar = sum(coalesce(completos_mar, 0L)), comp_jun = sum(coalesce(completos, 0L)),
            entran = sum(coalesce(entran, 0L)))
cifras$viv_estadio <- EST3
ETQ_B <- with(vb, setNames(sprintf("%s Airbnb\n%s zonas · 1 por cada %s viviendas", c("Muchos", "Algunos", "Pocos")[match(banda, rev(BANDAS))],
                                   num(zonas), num(uno_mar)), banda))
ETQ_B[["Muchos"]] <- sub("^Muchos Airbnb", "Muchos Airbnb", ETQ_B[["Muchos"]])
dv <- vb |> select(banda, viv, ent) |> pivot_longer(-banda) |>
  mutate(serie = factor(ifelse(name == "viv", "Viviendas de la ciudad", "Anuncios que entraron"), c("Viviendas de la ciudad", "Anuncios que entraron")),
         banda = factor(banda, BANDAS))
g_rep <- ggplot(dv, aes(value, banda, fill = serie)) +
  geom_col(position = position_dodge(width = .78, reverse = TRUE), width = .72) +
  geom_text(aes(x = value + 1.5, label = pct(value), color = serie), position = position_dodge(width = .78, reverse = TRUE),
            hjust = 0, size = 2.8, family = FUENTE, fontface = "bold") +
  scale_fill_manual(values = c(`Viviendas de la ciudad` = COL$vivienda, `Anuncios que entraron` = COL$presion)) +
  scale_color_manual(values = c(`Viviendas de la ciudad` = COL$vivienda, `Anuncios que entraron` = COL$presion), guide = "none") +
  scale_y_discrete(labels = ETQ_B) +
  scale_x_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0))) +
  labs(x = NULL, y = NULL) +
  tema + theme(panel.grid.major = element_blank(), axis.text.x = element_blank(), axis.text.y = element_text(color = COL$ink, size = 7.4, lineheight = 1.05, hjust = 1),
               legend.position = "top", legend.justification = "left", plot.margin = margin(4, 6, 4, 4))
# mapa: nivel de cada zona en marzo
zm <- zonas |> left_join(zb[, c("h3_8", "banda")], by = "h3_8")
g_mapa <- ggplot() +
  geom_sf(data = zm, aes(fill = banda), color = "white", linewidth = .05) +
  geom_sf(data = alc_lineas, color = "#4b5563", linewidth = .22) +
  scale_fill_manual(values = BANDA_COL, na.value = "#eceef1", breaks = rev(BANDAS),
                    labels = c(Muchos = "Muchos: 20 o más por 1,000 viviendas", Algunos = "Algunos: 5 a 19", Pocos = "Pocos: menos de 5"),
                    name = "Airbnb completos en marzo de 2026") +
  coord_sf(xlim = c(-99.27, -99.03), ylim = c(19.27, 19.50), expand = FALSE) +
  tema_mapa + theme(legend.position = "bottom", legend.direction = "vertical", legend.title = element_text(size = 7.2, face = "bold"))
f11 <- function(nombre, ancho, alto, titulo = TRUE) {
  png(file.path("presentacion/figuras", paste0(nombre, ".png")), width = ancho, height = alto, units = "in", res = 300, type = "cairo")
  grid::grid.newpage()
  m <- vb[vb$banda == "Muchos", ]
  if (titulo) {
    grid::grid.text(sprintf("Donde ya había más Airbnb, %s de las viviendas, entró %s de lo nuevo", pct(m$viv), pct(m$ent)),
                    x = grid::unit(4, "pt"), y = grid::unit(1, "npc") - grid::unit(9, "pt"), hjust = 0, gp = grid::gpar(fontfamily = FUENTE, fontface = "bold", fontsize = 9.2, col = COL$ink))
    grid::grid.text("Zonas según los alojamientos completos por cada 1,000 viviendas en marzo de 2026, antes del aumento. 905 zonas con al menos 200 viviendas",
                    x = grid::unit(4, "pt"), y = grid::unit(1, "npc") - grid::unit(21, "pt"), hjust = 0, gp = grid::gpar(fontfamily = FUENTE, fontsize = 7.4, col = COL$muted))
    print(g_rep, vp = grid::viewport(x = 0, y = 0, width = 1, height = .84, just = c(0, 0)))
  } else {   # lámina: mapa de las zonas y barras
    print(g_mapa, vp = grid::viewport(x = 0, y = 0, width = .36, height = 1, just = c(0, 0)))
    print(g_rep, vp = grid::viewport(x = .38, y = .05, width = .62, height = .9, just = c(0, 0)))
  }
  invisible(dev.off()); cat("ok", nombre, "\n")
}
f11("f11_vivienda", 6.9, 2.5)
f11("f11_vivienda_lamina", 8.4, 3.75, titulo = FALSE)
# Lámina 11: solo dos grupos, las 41 zonas con más Airbnb en marzo (rojo) y el resto (gris).
rot_v <- rot |> filter(alcaldia %in% c("Cuauhtémoc", "Miguel Hidalgo", "Benito Juárez", "Coyoacán", "Álvaro Obregón", "Iztacalco", "Venustiano Carranza", "Azcapotzalco")) |>
  mutate(x = ifelse(alcaldia == "Coyoacán", -99.122, x), y = ifelse(alcaldia == "Coyoacán", 19.342, y))
g_dos <- ggplot() +
  geom_sf(data = zm |> mutate(g = case_when(banda == "Muchos" ~ "muchos", h3_8 %in% zdf$h3_8[zdf$km_est < 3 & zdf$viviendas > 0] ~ "estadio",
                                              is.na(banda) ~ "sin", TRUE ~ "resto")), aes(fill = g), color = "white", linewidth = .06) +
  geom_path(data = circulo(3), aes(x, y), color = COL$oferta, linewidth = .35, linetype = "22") +
  geom_sf(data = alc_lineas, color = "#6b7280", linewidth = .25) +
  geom_text(data = rot_v, aes(x, y, label = et), size = 2.5, family = FUENTE, color = COL$ink, fontface = "bold") +
  annotate("point", x = ESTADIO[["lng"]], y = ESTADIO[["lat"]], shape = 21, size = 2.6, stroke = .9, fill = COL$ink, color = "white") +
  annotate("label", x = ESTADIO[["lng"]] + .006, y = ESTADIO[["lat"]] - .007, label = "Estadio Azteca", hjust = 0, vjust = 1, size = 2.4,
           family = FUENTE, fontface = "bold", color = COL$ink, fill = "white", linewidth = .2) +
  scale_fill_manual(values = c(muchos = COL$presion, estadio = COL$oferta, resto = "#e3e6ea", sin = "#f3f4f6"), guide = "none") +
  coord_sf(xlim = c(-99.25, -99.04), ylim = c(19.262, 19.50), expand = FALSE) +
  tema_mapa
guardar(g_dos, "f11_mapa_lamina", 4.4, 4.6)
# Lámina 11: barras agrupadas, misma escala para los tres lugares. Marzo en gris, junio en el color del lugar.
# Por cada 1,000 viviendas, la misma unidad del tablero y del reporte.
LUG <- c("Centro
41 zonas en rojo", "Junto al estadio
a menos de 3 km", "Toda la ciudad
promedio")
vm <- vb[vb$banda == "Muchos", ]
d11 <- data.frame(lugar = rep(LUG, 2), mes = rep(c("Marzo de 2026", "Junio de 2026"), each = 3),
                  v = 1000 * c(vm$comp_mar / vm$viviendas, EST3$comp_mar / EST3$viviendas, sum(vb$comp_mar) / sum(vb$viviendas),
                              vm$comp_jun / vm$viviendas, EST3$comp_jun / EST3$viviendas, sum(vb$comp_jun) / sum(vb$viviendas))) |>
  mutate(lugar = factor(lugar, rev(LUG)), mes = factor(mes, c("Marzo de 2026", "Junio de 2026")),
         col = ifelse(mes == "Marzo de 2026", "#c3c8cf", c(COL$presion, COL$oferta, "#4b5563")[match(lugar, LUG)]))
f11b <- ggplot(d11, aes(v, lugar, group = mes)) +
  geom_col(position = position_dodge(width = .8, reverse = TRUE), width = .74, fill = d11$col) +
  geom_text(aes(x = v + 1.5, label = formatC(v, format = "f", digits = 1), color = mes), position = position_dodge(width = .8, reverse = TRUE),
            hjust = 0, size = 3.6, family = FUENTE, fontface = "bold") +
  geom_point(aes(fill = mes), x = -100, shape = 22, size = 4.5, stroke = 0) +   # solo para la leyenda
  scale_fill_manual(values = c(`Marzo de 2026` = "#c3c8cf", `Junio de 2026` = COL$ink), name = NULL) +
  scale_color_manual(values = c(`Marzo de 2026` = "#6b7280", `Junio de 2026` = COL$ink), guide = "none") +
  scale_x_continuous(limits = c(0, 104), breaks = seq(0, 100, 20), expand = expansion(mult = c(0, 0))) +
  labs(x = "Alojamientos completos de Airbnb por cada 1,000 viviendas", y = NULL) +
  tema + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(color = "#e5e7eb", linewidth = .3),
               axis.text.y = element_text(color = COL$ink, size = 10.5, lineheight = 1.1, hjust = 0), axis.text.x = element_text(size = 9.5, color = COL$muted),
               axis.title.x = element_text(size = 9.5, color = COL$muted, margin = margin(8, 0, 0, 0)),
               axis.line.x = element_line(color = "#9ca3af", linewidth = .4), axis.ticks.x = element_line(color = "#9ca3af", linewidth = .3),
               legend.position = "top", legend.justification = "left", legend.direction = "horizontal", legend.text = element_text(size = 10),
               legend.key.spacing.x = unit(18, "pt"), plot.margin = margin(4, 10, 4, 4)) +
  guides(fill = guide_legend(override.aes = list(size = 5)))
guardar(f11b, "f11_barras_lamina", 6.6, 3.45)

# ================================================================ Versiones para el reporte (reporte_final.Rmd)
# Las mismas figuras, sin título: en el reporte el título va en el texto y la explicación en el pie.
# Prefijo r: ancho de 6.9 in, el ancho de texto del PDF.
guardar(f1r, "r01_serie", 6.9, 2.55)

# F2 en el reporte: barras agrupadas con eje; 2026 en los colores del mapa (figura 3), 2023 en gris.
d2r <- d2 |> mutate(per = factor(ifelse(per == "2026", "2026, con Mundial", "2023, sin Mundial"), c("2023, sin Mundial", "2026, con Mundial")),
                    et = ifelse(per == "2026, con Mundial", sprintf("%s  (%s → %s)", signo(crec), num(marzo), num(junio)), signo(crec)))
f2r <- ggplot(d2r, aes(crec, anillo, group = per)) +
  geom_col(position = position_dodge(width = .8), width = .74, fill = ifelse(d2r$per == "2023, sin Mundial", "#c3c8cf", ANI_COL[as.character(d2r$anillo)])) +
  geom_text(aes(x = crec + 1.5, label = et, color = per, fontface = ifelse(per == "2026, con Mundial", "bold", "plain")),
            position = position_dodge(width = .8), hjust = 0, size = 2.5, family = FUENTE) +
  geom_point(aes(fill = per), x = -100, shape = 22, size = 3.6, stroke = 0) +   # solo para la leyenda
  scale_fill_manual(values = c(`2026, con Mundial` = COL$oferta, `2023, sin Mundial` = "#c3c8cf"), breaks = c("2026, con Mundial", "2023, sin Mundial"),
                    labels = c("2026, con Mundial (rojo a azul claro: del anillo más cercano al más lejano)", "2023, mismas fechas, sin Mundial")) +
  scale_color_manual(values = c(`2026, con Mundial` = COL$ink, `2023, sin Mundial` = COL$muted), guide = "none") +
  scale_x_continuous(limits = c(0, 175), breaks = seq(0, 125, 25), labels = function(x) paste0(x, " %"), expand = expansion(mult = c(0, 0))) +
  labs(x = "Cambio en el número de anuncios, de marzo a junio", y = NULL) +
  tema + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(color = COL$ink, size = 7.8),
               axis.line.x = element_line(color = "#9ca3af", linewidth = .3), legend.key.spacing.x = unit(12, "pt"))
guardar(f2r, "r02_anillos", 6.9, 2.75)

guardar(f3 + labs(title = NULL, subtitle = NULL), "r03_mapa_anillos", 6.9, 3.25)
f04("r04_alcaldias", 6.9, 3.25, titulo = FALSE)
guardar(f5 + labs(title = NULL, subtitle = NULL, y = "Anuncios sin ninguna reseña") + theme(axis.title.y = element_text(size = 7.4)),
        "r05_resenas", 4.4, 2.3)
guardar(f6 + labs(title = NULL, subtitle = NULL, y = "% de los anuncios del grupo") + theme(axis.title.y = element_text(size = 7.4)),
        "r06_cuentas", 4.4, 2.3)
guardar(f7 + labs(title = NULL, subtitle = NULL), "r07_red", 6.9, 3.4)
guardar(f8 + labs(title = NULL, subtitle = NULL, y = "Precio por noche (escala logarítmica)"), "r08_precio", 6.9, 2.75)

# F9 en el reporte: el mapa de la lámina 11 y las mismas barras, en alojamientos por cada 1,000 viviendas como el tablero.
d11r <- d11
f9r <- ggplot(d11r, aes(v, lugar, group = mes)) +
  geom_col(position = position_dodge(width = .8, reverse = TRUE), width = .74, fill = d11r$col) +
  geom_text(aes(x = v + 1.5, label = formatC(v, format = "f", digits = 1), color = mes), position = position_dodge(width = .8, reverse = TRUE),
            hjust = 0, size = 2.5, family = FUENTE, fontface = "bold") +
  geom_point(aes(fill = mes), x = -100, shape = 22, size = 3.6, stroke = 0) +   # solo para la leyenda
  scale_fill_manual(values = c(`Marzo de 2026` = "#c3c8cf", `Junio de 2026` = COL$ink), name = NULL,
                    labels = c(`Marzo de 2026` = "Marzo de 2026", `Junio de 2026` = "Junio de 2026")) +
  scale_color_manual(values = c(`Marzo de 2026` = "#6b7280", `Junio de 2026` = COL$ink), guide = "none") +
  scale_x_continuous(limits = c(0, 104), breaks = seq(0, 100, 20), expand = expansion(mult = c(0, 0))) +
  labs(x = "Alojamientos completos de Airbnb por cada 1,000 viviendas", y = NULL) +
  tema + theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(color = COL$ink, size = 7.6, lineheight = 1.05, hjust = 0),
               axis.line.x = element_line(color = "#9ca3af", linewidth = .3), legend.key.spacing.x = unit(10, "pt"))
png(file.path("presentacion/figuras", "r09_vivienda.png"), width = 6.9, height = 3.2, units = "in", res = 300, type = "cairo")
grid::grid.newpage()
g_dos_r <- g_dos   # en el reporte el mapa es más angosto: se recorren los rótulos que se salen o se enciman
g_dos_r$layers[[4]]$data <- rot_v |> mutate(x = case_when(alcaldia == "Miguel Hidalgo" ~ x + .022, alcaldia == "Venustiano Carranza" ~ x + .012, TRUE ~ x),
                                            y = ifelse(alcaldia == "Venustiano Carranza", y - .008, y))
print(g_dos_r + theme(plot.margin = margin(0, 0, 0, 0)), vp = grid::viewport(x = 0, y = 0, width = .37, height = 1, just = c(0, 0)))
print(f9r, vp = grid::viewport(x = .38, y = .04, width = .62, height = .92, just = c(0, 0)))
invisible(dev.off()); cat("ok r09_vivienda\n")

writeBin(charToRaw(enc2utf8(as.character(toJSON(cifras, auto_unbox = TRUE, digits = 4, pretty = TRUE, dataframe = "rows")))), "presentacion/cifras.json")
cat("listo\n")
