# A grade deve estar em uma projeção métrica. Use um recorte de cada vez.
preparar_global <- function(grade, recorte, snap_m) {
  stopifnot(inherits(grade, "sf"), inherits(recorte, "sf"), "id" %in% names(grade),
            !anyNA(grade$id), !anyDuplicated(grade$id), snap_m >= 0,
            sf::st_crs(grade)$units_gdal %in% c("metre","meter","metres","meters"),
            all(sf::st_is_valid(grade)), !any(sf::st_is_empty(grade)))
  area <- sf::st_make_valid(sf::st_transform(recorte, sf::st_crs(grade)))
  centro <- sf::st_centroid(sf::st_geometry(grade))
  selecionada <- lengths(sf::st_intersects(centro, area)) > 0
  if (sum(selecionada) < 4) stop("Recorte com menos de quatro células.")
  grade[selecionada, ]
}

pesos_global <- function(g, campo, snap_m) {
  x <- g[[campo]]
  stopifnot(is.numeric(x), length(x) == nrow(g))
  ok <- is.finite(x)
  x <- x[ok]
  if (length(x) < 4 || sd(x) == 0 || any(x < 0 | x > 100))
    stop("Use percentuais variáveis entre 0 e 100 e ao menos quatro valores válidos.")
  nb <- spdep::poly2nb(sf::st_geometry(g)[ok], queen = TRUE, snap = snap_m)
  isolado <- spdep::card(nb) == 0
  if (sum(!isolado) < 4) stop("Poucas unidades com vizinhos.")
  w <- spdep::nb2listw(nb, style = "W", zero.policy = TRUE)
  list(x = x, ok = ok, w = w, isolado = isolado)
}

moran_global <- function(grade, recorte, campo, snap_m = 1) {
  g <- preparar_global(grade, recorte, snap_m)
  a <- pesos_global(g, campo, snap_m)
  m <- spdep::moran.test(a$x, a$w, zero.policy = TRUE, adjust.n = TRUE,
                          randomisation = TRUE, alternative = "greater")
  data.frame(campo, total = nrow(g), validos = length(a$x), isolados = sum(a$isolado),
             I = unname(m$estimate[1]), expectativa = unname(m$estimate[2]),
             variancia = unname(m$estimate[3]), z = unname(m$statistic),
             p = m$p.value, log10_p = unname(pnorm(m$statistic, lower.tail=FALSE, log.p=TRUE)/log(10)))
}

# Exemplo fictício em grade hexagonal.
if (sys.nframe() == 0L) {
  caixa <- sf::st_bbox(c(xmin=0, ymin=0, xmax=18000, ymax=18000), crs=3857)
  area <- sf::st_sf(geometry = sf::st_as_sfc(caixa))
  celulas <- sf::st_make_grid(area, cellsize = 2000, square = FALSE)
  grade <- sf::st_sf(id = seq_along(celulas), geometry = celulas)
  xy <- sf::st_coordinates(sf::st_centroid(celulas))
  grade$inicio <- 50 + 40 * sin(xy[,1] / 3800)
  grade$fim <- 50 + 40 * sin(xy[,2] / 3500)
  resultado <- rbind(moran_global(grade, area, "inicio"), moran_global(grade, area, "fim"))
  print(resultado)
  write.csv2(resultado, "exemplo_global.csv", row.names = FALSE)
}
