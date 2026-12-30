# A grade deve estar em uma projeção métrica. Use um recorte de cada vez.
preparar_lisa <- function(grade, recorte, snap_m) {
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

pesos_lisa <- function(g, campo, snap_m) {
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

lisa <- function(grade, recorte, inicio, fim, snap_m = 1, alfa = 0.05) {
  stopifnot(inicio != fim, alfa > 0, alfa < 1)
  g <- preparar_lisa(grade, recorte, snap_m)
  n <- nrow(g)
  classes <- c("HH","LL","HL","LH","NS","NAval")
  calcular <- function(campo) {
    a <- pesos_lisa(g, campo, snap_m)
    z <- as.numeric(scale(a$x))
    lag <- spdep::lag.listw(a$w, z, zero.policy = TRUE)
    m <- spdep::localmoran(a$x, a$w, conditional = TRUE,
                           alternative = "two.sided", zero.policy = TRUE)
    p <- m[,5]
    q <- paste0(ifelse(z > 0,"H","L"), ifelse(lag > 0,"H","L"))
    q[which(p > alfa | z == 0 | lag == 0)] <- "NS"
    q[a$isolado | !is.finite(p)] <- "NAval"
    r <- data.frame(classe = rep("NAval", n), I = NA_real_, p = NA_real_,
                    isolado = NA, z = NA_real_, lag = NA_real_)
    r[a$ok, ] <- list(q, m[,1], p, a$isolado, z, lag)
    r$classe <- factor(r$classe, levels = classes)
    r
  }
  antes <- calcular(inicio)
  depois <- calcular(fim)
  x <- antes$classe
  y <- depois$classe
  grupo <- ifelse(x == "NAval" | y == "NAval", "NAval",
           ifelse(x == y, "Inalterada",
           ifelse(y %in% c("HH","LL","NS"), paste("Para", y), "Outras")))
  for (k in names(antes)) {
    g[[paste0(k,"_inicio")]] <- antes[[k]]
    g[[paste0(k,"_fim")]] <- depois[[k]]
  }
  g$transicao <- grupo
  resumo <- function(t) transform(as.data.frame(t), pct = 100 * Freq / n)
  anual <- data.frame(classe = classes, inicio = as.integer(table(x)),
                      fim = as.integer(table(y)))
  anual <- transform(anual, pct_inicio = 100*inicio/n, pct_fim = 100*fim/n,
                     saldo_pp = 100*(fim-inicio)/n)
  list(grade = g, anual = anual, matriz = resumo(table(origem=x, destino=y)),
       grupos = resumo(table(grupo)))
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
  res <- lisa(grade, area, "inicio", "fim")
  stopifnot(sum(res$matriz$Freq) == nrow(res$grade), nrow(res$matriz) == 36)
  for (k in c("anual","matriz","grupos"))
    write.csv2(res[[k]], paste0("exemplo_",k,".csv"), row.names = FALSE)
}
