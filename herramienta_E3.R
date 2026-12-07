# =============================================================================
# herramienta_E3.R - Herramienta de riesgo (Examen E3, Parte B) - FIN443, UAI Magíster en Finanzas 2026
# Uso:  Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Lee los datos crudos de <carpeta_datos> (sin modificarlos), toma la cartera del RUT en
# carteras_E3.csv y escribe en <carpeta_salida>: resultados_E3.csv (30 métricas) y las salidas
# completas de cada desafío (riesgo.csv, resultados_D5.csv, calidad_tasas.csv, resultados_D6.csv, calidad_D6.csv).
# =============================================================================
options(stringsAsFactors = FALSE, warn = 1)
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3) stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>")
DIR <- normalizePath(args[1], mustWork = TRUE); RUT <- args[2]
dir.create(args[3], recursive = TRUE, showWarnings = FALSE); OUT <- normalizePath(args[3], mustWork = TRUE)
ruta <- function(f) file.path(DIR, f)
msg <- function(...) cat(sprintf("[%s] ", format(Sys.time(), "%H:%M:%S")), ..., "\n", sep = "")

if (!requireNamespace("data.table", quietly = TRUE))
  install.packages("data.table", repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(library(data.table))

sep_de <- function(f) {
  l1 <- readLines(f, n = 1L, warn = FALSE)
  if (grepl(";", l1, fixed = TRUE)) ";" else ","
}
leer_chico <- function(f) {
  d <- fread(f, sep = sep_de(f), colClasses = "character", strip.white = TRUE,
             data.table = TRUE, showProgress = FALSE)
  setnames(d, gsub("[^a-z0-9_]", "", tolower(names(d))))
  d
}
num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- trimws(as.character(x))
  con_coma <- grepl(",", x, fixed = TRUE)
  x[con_coma] <- gsub(".", "", x[con_coma], fixed = TRUE)
  as.numeric(sub(",", ".", x, fixed = TRUE))
}
parse_fecha <- function(x) {
  if (inherits(x, "IDate")) return(x)
  if (inherits(x, "Date"))  return(as.IDate(x))
  u <- unique(x)
  out <- rep(NA_real_, length(u))
  iso <- grepl("^[0-9]{4}[-/][0-9]{1,2}[-/][0-9]{1,2}", u)
  dmy <- grepl("^[0-9]{1,2}[-/.][0-9]{1,2}[-/.][0-9]{4}", u)
  if (any(iso)) out[iso] <- as.numeric(as.Date(gsub("/", "-", substr(u[iso], 1, 10)), "%Y-%m-%d"))
  if (any(dmy)) out[dmy] <- as.numeric(as.Date(gsub("[/.]", "-", substr(u[dmy], 1, 10)), "%d-%m-%Y"))
  as.IDate(as.Date(out[match(x, u)], origin = "1970-01-01"))
}
leer_precios <- function(f, scl) {
  sep <- sep_de(f); dec <- if (sep == ";") "," else "."
  h0 <- names(fread(f, sep = sep, nrows = 0L))
  h  <- gsub("[^a-z0-9_]", "", tolower(h0))
  pos <- function(nom) { i <- which(h %in% nom); if (length(i)) i[1L] else NA_integer_ }
  ic <- c(pos(c("fecha", "date")), pos("ticker"), pos(c("cierre", "close")), pos("version"))
  if (anyNA(ic[1:3])) ic <- c(1L, 2L, 3L, if (length(h) >= 5L) 5L else NA_integer_)
  nuevo <- c("fecha", "ticker", "cierre", "version")
  cls <- c("character", "character", "numeric", "numeric")
  ok <- !is.na(ic)
  d <- fread(f, sep = sep, dec = dec, select = setNames(cls[ok], h0[ic[ok]]), showProgress = FALSE)
  setnames(d, h0[ic[ok]], nuevo[ok])
  if (!"version" %in% names(d)) d[, version := 1]
  d[, fecha := parse_fecha(fecha)]
  d[, scl := scl]
  d
}
asignar_id <- function(dt, Mm) {
  X <- Mm[dt, on = "ticker", allow.cartesian = TRUE, nomatch = NULL]
  X[fecha >= desde & fecha <= hasta]
}

# Igual que el D4, pero además devuelve d = parte del retorno que viene del dividendo
construir_retornos <- function(P, M, EV, SAL, cal, Xcal, uid) {
  P[, ord := .I]
  utk <- unique(P$ticker); P[, tk := chmatch(ticker, utk)]
  setorderv(P, c("tk", "fecha", "version", "ord"))
  n <- nrow(P)
  ultimo_del_par <- c(P$tk[-1L] != P$tk[-n] | P$fecha[-1L] != P$fecha[-n], TRUE)
  P <- P[ultimo_del_par]
  P[, c("ord", "tk") := NULL]
  P <- P[!is.na(cierre)]

  Mm <- M[, .(idn = chmatch(id, uid), ticker, desde, hasta)]
  X <- asignar_id(P, Mm)
  rm(P)
  X[, c("desde", "hasta", "ticker", "version") := NULL]

  SAL[, idn := chmatch(id, uid)]
  ud <- SAL$ultimo_dia[match(X$idn, SAL$idn)]
  X <- X[!(!is.na(ud) & X$fecha > ud)]

  X[, X := fifelse(scl, Xcal[match(fecha, cal)], 1)]

  E <- asignar_id(EV[, .(ticker, fecha, tipo, valor)], Mm)
  E[, idn := as.integer(idn)]
  setkey(X, idn, fecha)
  X[, `:=`(k = 1, D = 0)]
  ks <- E[tipo == "SPLIT", .(k = prod(valor)), by = .(idn, fecha)]
  ds <- E[tipo == "DIVIDENDO", .(D = sum(valor)), by = .(idn, fecha)]
  X[ks, on = .(idn, fecha), k := i.k]
  X[ds, on = .(idn, fecha), D := i.D]

  n <- nrow(X)
  misma <- c(FALSE, X$idn[-1L] == X$idn[-n])
  Pp <- c(NA_real_, X$cierre[-n]); Xp <- c(NA_real_, X$X[-n])
  r <- ((X$cierre * X$k + X$D) / X$X) / (Pp / Xp) - 1
  d <- (X$D / X$X) / (Pp / Xp)                       # parte del retorno por dividendo
  r[!misma] <- NA_real_
  ok <- is.finite(r) & is.finite(d)
  R <- data.table(idn = X$idn[ok], fecha = X$fecha[ok], r = r[ok], d = d[ok])

  if (nrow(SAL)) {
    S <- SAL[!is.na(idn), .(idn, fecha = cal[findInterval(ultimo_dia, cal) + 1L], r = retorno_final, d = 0)]
    S <- S[!is.na(fecha) & !is.na(r)]
    R <- rbind(R, S)
  }
  R
}


# ---- Pruebas y modelos de riesgo del D4 (VaR, ES, backtest, Kupiec, Christoffersen) ----
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))           # convención 0 * ln(0) = 0

kupiec_lr <- function(I, p) {                                    # I: 0/1; p = 1 - alfa
  N <- length(I); x <- sum(I)
  if (N == 0) return(NA_real_)
  max(0, -2 * ((N - x) * log(1 - p) + x * log(p)) +
         2 * (xlogy(N - x, 1 - x / N) + xlogy(x, x / N)))
}
christ_ind_lr <- function(I) {                                   # independencia (Markov de 1er orden)
  a <- I[-length(I)]; b <- I[-1L]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1)
  n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  p01 <- n01 / (n00 + n01); p11 <- n11 / (n10 + n11); p <- (n01 + n11) / (n00 + n01 + n10 + n11)
  l0 <- xlogy(n00 + n10, 1 - p) + xlogy(n01 + n11, p)
  l1 <- xlogy(n00, 1 - p01) + xlogy(n01, p01) + xlogy(n10, 1 - p11) + xlogy(n11, p11)
  max(0, -2 * (l0 - l1))
}
pchi <- function(lr, df) pchisq(lr, df, lower.tail = FALSE)

riesgo_modelos <- function(rp, rm, fechas, alfa, v, lambda, ga, gb) {
  n <- length(rp); L <- -rp; z <- qnorm(alfa); p <- 1 - alfa

  # --- 1. Toda la muestra: histórico y normal ---
  var_hist <- quantile(L, alfa, type = 7, names = FALSE)         # interpolación lineal
  es_hist  <- mean(L[L >= var_hist])
  mu <- mean(rp); s <- sd(rp)                                    # desviación estándar muestral
  var_norm <- -mu + s * z
  es_norm  <- -mu + s * dnorm(z) / (1 - alfa)

  # --- 2. Backtest histórico y normal: t = v+1..n con las v pérdidas anteriores ---
  idx <- (v + 1L):n; nb <- length(idx)
  var_h <- es_h <- var_n <- numeric(nb)
  for (j in seq_len(nb)) {
    t <- idx[j]; w <- L[(t - v):(t - 1L)]
    q <- quantile(w, alfa, type = 7, names = FALSE)
    var_h[j] <- q; es_h[j] <- mean(w[w >= q])
    var_n[j] <- mean(w) + sd(w) * z                              # = -mean(r) + sd(r) z
  }

  # --- 3. RiskMetrics y 4. GARCH(1,1) (parámetros dados), ambos desde sigma^2_{v+1} ---
  s2 <- g2 <- numeric(n + 1L)
  s2[v + 1L] <- g2[v + 1L] <- var(rp[1:v])
  om <- (1 - ga - gb) * s2[v + 1L]
  for (t in (v + 2L):(n + 1L)) {
    s2[t] <- lambda * s2[t - 1L] + (1 - lambda) * rp[t - 1L]^2
    g2[t] <- om + ga * rp[t - 1L]^2 + gb * g2[t - 1L]
  }
  var_rm <- z * sqrt(s2[idx]); var_g <- z * sqrt(g2[idx])

  # --- 5. Simulación histórica filtrada (sigma de RiskMetrics) ---
  e <- rep(NA_real_, n); e[idx] <- L[idx] / sqrt(s2[idx])
  var_f <- rep(NA_real_, n)
  if (n >= 2L * v + 1L)
    for (t in (2L * v + 1L):n) var_f[t] <- sqrt(s2[t]) * quantile(e[(t - v):(t - 1L)], alfa, type = 7, names = FALSE)
  var_f <- var_f[idx]

  # --- 6. VaR del día n+1 ---
  var_rm_sig <- z * sqrt(s2[n + 1L]); var_g_sig <- z * sqrt(g2[n + 1L])
  var_f_sig <- if (n >= 2L * v) sqrt(s2[n + 1L]) * quantile(e[(n - v + 1L):n], alfa, type = 7, names = FALSE) else NA_real_

  # --- Incumplimientos: L_t > VaR_t ---
  Lb <- L[idx]
  i_h <- as.integer(Lb > var_h); i_n <- as.integer(Lb > var_n)
  i_rm <- as.integer(Lb > var_rm); i_g <- as.integer(Lb > var_g)
  i_f <- as.integer(Lb > var_f)                                  # NA antes de 2v+1
  i_f_ok <- i_f[!is.na(i_f)]

  # --- 7. Kupiec y Christoffersen (sin sufijo: VaR histórico) ---
  ku <- kupiec_lr(i_h, p); ci <- christ_ind_lr(i_h); cc <- ku + ci
  ku_rm <- kupiec_lr(i_rm, p); cc_rm <- ku_rm + christ_ind_lr(i_rm)
  ku_g  <- kupiec_lr(i_g, p);  cc_g  <- ku_g  + christ_ind_lr(i_g)
  ku_f  <- kupiec_lr(i_f_ok, p)

  # --- 8. Backtest del ES (Acerbi y Székely 2014), con los incumplimientos del VaR histórico ---
  Z2 <- sum(Lb * i_h / es_h) / (nb * (1 - alfa)) - 1

  # --- 9. Contra el mercado (en la muestra) ---
  ret_acum <- prod(1 + rp) - 1; ret_mkt <- prod(1 + rm) - 1
  beta <- cov(rp, rm) / var(rm)
  var_act <- quantile(rm - rp, alfa, type = 7, names = FALSE)

  met <- c(VAR_HIST = var_hist, ES_HIST = es_hist, VAR_NORMAL = var_norm, ES_NORMAL = es_norm,
           VAR_RM_SIGUIENTE = var_rm_sig, VAR_GARCH_SIGUIENTE = var_g_sig, VAR_FHS_SIGUIENTE = var_f_sig,
           N_DIAS = n, RET_ACUM = ret_acum, BT_N_OBS = nb,
           BT_INCUMPL_HIST = sum(i_h), BT_INCUMPL_NORMAL = sum(i_n),
           BT_INCUMPL_RM = sum(i_rm), BT_INCUMPL_GARCH = sum(i_g),
           KUPIEC_LR = ku, KUPIEC_PVALOR = pchi(ku, 1),
           CHRIST_LR_IND = ci, CHRIST_PVALOR_IND = pchi(ci, 1),
           CHRIST_LR_CC = cc, CHRIST_PVALOR_CC = pchi(cc, 2),
           KUPIEC_PVALOR_RM = pchi(ku_rm, 1), CHRIST_PVALOR_CC_RM = pchi(cc_rm, 2),
           KUPIEC_PVALOR_GARCH = pchi(ku_g, 1), CHRIST_PVALOR_CC_GARCH = pchi(cc_g, 2),
           BT_N_OBS_FHS = length(i_f_ok), BT_INCUMPL_FHS = sum(i_f_ok),
           KUPIEC_PVALOR_FHS = pchi(ku_f, 1), ES_BT_Z2 = Z2,
           RET_ACUM_MERCADO = ret_mkt, BETA_MERCADO = beta, VAR_HIST_ACTIVO = var_act)

  bt <- data.table(fecha = fechas[idx], perdida = Lb, var_hist = var_h, es_hist = es_h,
                   var_normal = var_n, var_rm = var_rm, var_garch = var_g, var_fhs = var_f,
                   incumpl_hist = i_h, incumpl_normal = i_n, incumpl_rm = i_rm,
                   incumpl_garch = i_g, incumpl_fhs = i_f)
  list(met = met, bt = bt)
}

# ---- Fechas del proveedor (D6) ----
# Fechas del proveedor: ISO, día/mes/año o mes/día/año (FRED usa mes/día/año). Si un componente
# es > 12 decide el formato; si todas son ambiguas, gana el formato que deja las fechas en orden
# creciente (y, si empatan, mes/día/año). El parse_fecha del D4 supone día/mes/año.
fecha_tbill <- function(x) {
  x <- trimws(x); out <- rep(NA_real_, length(x))
  iso <- grepl("^[0-9]{4}[-/.][0-9]{1,2}[-/.][0-9]{1,2}", x)
  if (any(iso)) out[iso] <- as.numeric(as.Date(gsub("[/.]", "-", substr(x[iso], 1, 10)), "%Y-%m-%d"))
  oth <- !iso & grepl("^[0-9]{1,2}[-/.][0-9]{1,2}[-/.][0-9]{4}", x)
  if (any(oth)) {
    p <- do.call(rbind, strsplit(sub("^([0-9]{1,2}[-/.][0-9]{1,2}[-/.][0-9]{4}).*", "\\1", x[oth]), "[-/.]"))
    a <- as.integer(p[, 1]); b <- as.integer(p[, 2]); y <- as.integer(p[, 3])
    mk <- function(m, d) suppressWarnings(as.numeric(as.Date(sprintf("%04d-%02d-%02d", y, m, d))))
    dmy <- mk(b, a); mdy <- mk(a, b)
    ndec <- sum(a > 12, na.rm = TRUE); mdec <- sum(b > 12, na.rm = TRUE)
    bajadas <- function(z) sum(diff(z[!is.na(z)]) < 0)
    def_dmy <- if (ndec != mdec) ndec > mdec else bajadas(dmy) < bajadas(mdy)
    usa_dmy <- ifelse(a > 12, TRUE, ifelse(b > 12, FALSE, def_dmy))
    out[oth] <- ifelse(usa_dmy, dmy, mdy)
  }
  as.IDate(as.Date(out, origin = "1970-01-01"))
}

# =============================================================================
# 1. Panel diario: cartera del RUT, mercado equiponderado y parte por dividendos
# =============================================================================
norm_rut <- function(x) toupper(gsub("[^0-9Kk]", "", x))

cargar_panel <- function() {
  M <- leer_chico(ruta("maestro_emisores.csv"))
  M[, `:=`(desde = parse_fecha(desde), hasta = parse_fecha(hasta))]
  EV <- leer_chico(ruta("eventos_corporativos.csv"))
  EV[, `:=`(fecha = parse_fecha(fecha), valor = num(valor), tipo = toupper(trimws(tipo)))]
  SAL <- leer_chico(ruta("salidas_de_bolsa.csv"))
  SAL <- SAL[, .(id, ultimo_dia = parse_fecha(ultimo_dia), retorno_final = num(retorno_final))]
  SAL <- unique(SAL, by = "id")
  TC <- leer_chico(ruta("tipo_cambio.csv"))
  TC <- TC[, .(f = parse_fecha(fecha), v = num(clp_por_usd))][!is.na(f) & !is.na(v)]
  setorder(TC, f); TC <- TC[!duplicated(f, fromLast = TRUE)]

  CAR <- leer_chico(ruta("carteras_E3.csv"))
  cart <- CAR[norm_rut(rut) == norm_rut(RUT), .(id, peso = num(peso))]
  if (nrow(cart) == 0L) stop("El RUT ", RUT, " no está en carteras_E3.csv")
  if (abs(sum(cart$peso) - 1) > 1e-6) warning("Los pesos de la cartera suman ", sum(cart$peso))
  msg("Cartera de ", RUT, ": ", nrow(cart), " emisores")

  P <- rbindlist(list(leer_precios(ruta("precios_SCL.csv"), TRUE),
                      leer_precios(ruta("precios_NYC.csv"), FALSE)), use.names = TRUE)
  cal <- sort(unique(P$fecha))                           # regla 1: días hábiles del fondo
  i <- findInterval(cal, TC$f); i[i == 0L] <- 1L         # regla 5: último tipo de cambio anterior
  Xcal <- TC$v[i]
  uid <- unique(c(M$id, SAL$id, cart$id))
  R <- construir_retornos(P, M, EV, SAL, cal, Xcal, uid); rm(P); invisible(gc())
  msg("Retornos construidos: ", nrow(R), " pares (emisor, día); días del fondo: ", length(cal))

  D <- data.table(fecha = cal, rm = 0, rp = 0, dp = 0)
  rmk <- R[, .(rm = mean(r)), by = fecha]                # regla 8: promedio simple de todos los emisores
  D[rmk, rm := i.rm, on = "fecha"]
  cart[, idn := chmatch(id, uid)]
  Rc <- R[cart, on = "idn", nomatch = NULL]              # regla 7: pesos fijos; sin retorno = 0
  rpk <- Rc[, .(rp = sum(peso * r), dp = sum(peso * d)), by = fecha]
  D[rpk, `:=`(rp = i.rp, dp = i.dp), on = "fecha"]
  D
}

num_p <- function(pr, nm) num(pr[[nm]][1])
fmt <- function(x) format(x, digits = 15, scientific = FALSE, trim = TRUE)
escribe <- function(nombre, v, cab) {
  d <- data.frame(a = names(v), b = vapply(v, fmt, ""))
  names(d) <- cab
  write.csv(d, file.path(OUT, nombre), row.names = FALSE, quote = FALSE)
}

# =============================================================================
# 2. Pieza D4: VaR, ES, backtest, pruebas y mercado
# =============================================================================
pieza_D4 <- function(D) {
  pr <- leer_chico(ruta("parametros_riesgo.csv"))
  alfa <- num_p(pr, "alfa"); v <- as.integer(num_p(pr, "ventana")); inicio <- parse_fecha(pr$inicio[1])
  lambda <- num_p(pr, "lambda"); ga <- num_p(pr, "garch_alfa"); gb <- num_p(pr, "garch_beta")
  S <- D[fecha >= inicio]
  rs <- riesgo_modelos(S$rp, S$rm, S$fecha, alfa, v, lambda, ga, gb)
  escribe("riesgo.csv", rs$met, c("metrica", "valor"))
  rs$met
}

# =============================================================================
# 3. Pieza D5: curva, subyacente, opciones y bonos
# =============================================================================
pieza_D5 <- function(D) {
  PRM <- leer_chico(ruta("parametros_D5.csv"))
  fval <- as.Date(parse_fecha(PRM$fecha_valoracion[1]))
  inicio <- parse_fecha(PRM$inicio[1]); v <- as.integer(num_p(PRM, "ventana"))
  lam <- num_p(PRM, "lambda"); a <- num_p(PRM, "garch_alfa"); bb <- num_p(PRM, "garch_beta")
  S0 <- num_p(PRM, "s0"); K <- num_p(PRM, "k_put") * S0; Tt <- num_p(PRM, "t")
  H <- as.integer(num_p(PRM, "horizonte_dias")); N <- as.integer(num_p(PRM, "n_binomial"))
  n_mc <- num_p(PRM, "n_mc"); semilla <- num_p(PRM, "semilla_mc"); shock_pb <- num_p(PRM, "shock_pb")

  # ---- A. La curva ----
  lin <- readLines(ruta("tasas_mercado.csv"), warn = FALSE)
  lin <- lin[grepl("^[^#]", lin) & nzchar(trimws(lin))]
  tm <- fread(text = lin, colClasses = "character", strip.white = TRUE, showProgress = FALSE,
              sep = if (grepl(";", lin[1], fixed = TRUE)) ";" else ",")
  setnames(tm, gsub("[^a-z0-9_]", "", tolower(names(tm))))
  tm[, `:=`(plazo = num(plazo), tasa = num(tasa), version = num(version))]
  FILAS_TASAS <- nrow(tm)
  es_ok <- tolower(trimws(tm$estado)) == "ok"
  FILAS_STALE <- sum(!es_ok)
  tv <- tm[es_ok]
  vmax <- ave(tv$version, tv$instrumento, FUN = max)
  FILAS_VERSION_ANTIGUA <- sum(tv$version < vmax)
  tv <- tv[tv$version == vmax]
  TASAS_USADAS <- nrow(tv)
  en_pct <- tv$tasa > 0.25                               # fracción (0,04) vs porcentaje (4,0)
  y <- ifelse(en_pct, tv$tasa / 100, tv$tasa)
  unidad <- tolower(trimws(tv$unidad))
  es_dias <- unidad %in% c("dias", "días", "dia", "día")
  es_meses <- unidad %in% c("meses", "mes")
  m <- ifelse(es_dias, tv$plazo / 365, ifelse(es_meses, tv$plazo / 12, tv$plazo))
  conv <- tolower(trimws(tv$convencion))
  z <- ifelse(conv == "continua", y,
       ifelse(conv == "efectiva_anual", log(1 + y),
       ifelse(conv == "nominal_semestral", 2 * log(1 + y / 2), NA)))
  if (anyNA(z) || anyNA(m)) stop("Convención o unidad desconocida en tasas_mercado.csv")
  f1 <- function(mm, tau) (1 - exp(-mm / tau)) / (mm / tau)
  nss_X <- function(mm, t1, t2) cbind(1, f1(mm, t1), f1(mm, t1) - exp(-mm / t1), f1(mm, t2) - exp(-mm / t2))
  best <- list(sse = Inf)
  for (t1 in seq(0.25, 5, by = 0.25)) for (t2 in seq(5.5, 20, by = 0.5)) {
    X <- nss_X(m, t1, t2); b <- qr.coef(qr(X), z); sse <- sum((z - X %*% b)^2)
    if (sse < best$sse) best <- list(sse = sse, t1 = t1, t2 = t2, b = as.numeric(b))
  }
  B <- best$b; TAU1 <- best$t1; TAU2 <- best$t2
  zc <- function(mm, shift = 0) as.numeric(nss_X(mm, TAU1, TAU2) %*% B) + shift
  R_T <- zc(Tt)

  # ---- B. El subyacente: cuota sin dividendos ----
  rc <- D[fecha >= inicio & fecha <= as.IDate(fval)]
  r <- rc$rp - rc$dp; n <- length(r)
  Q_DIV <- log(1 + sum(tail(rc$dp, 252)))
  SIGMA_HIST <- sd(tail(r, v)) * sqrt(252)
  s2 <- g2 <- numeric(n + 1L)
  s2[v + 1L] <- g2[v + 1L] <- var(r[1:v])
  omega <- (1 - a - bb) * s2[v + 1L]
  for (t in (v + 2L):(n + 1L)) {
    s2[t] <- lam * s2[t - 1L] + (1 - lam) * r[t - 1L]^2
    g2[t] <- omega + a * r[t - 1L]^2 + bb * g2[t - 1L]
  }
  SIGMA_EWMA <- sqrt(s2[n + 1L] * 252)
  hk <- numeric(H); hk[1] <- g2[n + 1L]
  for (k in 2:H) hk[k] <- omega + (a + bb) * hk[k - 1]
  SIGMA_GARCH_T <- sqrt(mean(hk) * 252)

  # ---- C. Opciones ----
  q <- Q_DIV; rr <- R_T
  bs <- function(S, K, T, r, q, s) {
    d1 <- (log(S / K) + (r - q + s^2 / 2) * T) / (s * sqrt(T)); d2 <- d1 - s * sqrt(T)
    list(put  = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1),
         call = S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2), d1 = d1, d2 = d2)
  }
  sig <- SIGMA_GARCH_T
  o <- bs(S0, K, Tt, rr, q, sig)
  BS_PUT <- o$put; BS_CALL <- o$call
  PARIDAD <- BS_CALL - BS_PUT - (S0 * exp(-q * Tt) - K * exp(-rr * Tt))
  dt <- Tt / N; u <- exp(sig * sqrt(dt)); d <- 1 / u; p <- (exp((rr - q) * dt) - d) / (u - d)
  j <- 0:N
  BIN_PUT <- exp(-rr * Tt) * sum(dbinom(j, N, p) * pmax(K - S0 * u^j * d^(N - j), 0))
  set.seed(semilla); nm <- n_mc / 2; Z <- rnorm(nm)
  pay <- function(zz) pmax(K - S0 * exp((rr - q - sig^2 / 2) * Tt + sig * sqrt(Tt) * zz), 0)
  pm <- (pay(Z) + pay(-Z)) / 2
  MC_PUT <- exp(-rr * Tt) * mean(pm); MC_SE <- exp(-rr * Tt) * sd(pm) / sqrt(nm)
  PUT_DELTA <- -exp(-q * Tt) * pnorm(-o$d1)
  PUT_GAMMA <- exp(-q * Tt) * dnorm(o$d1) / (S0 * sig * sqrt(Tt))
  PUT_VEGA  <- S0 * exp(-q * Tt) * dnorm(o$d1) * sqrt(Tt) / 100
  PROB_EJERCICIO <- pnorm(-o$d2)
  BS_PUT_SIGMA_HIST <- bs(S0, K, Tt, rr, q, SIGMA_HIST)$put
  BS_PUT_SIGMA_EWMA <- bs(S0, K, Tt, rr, q, SIGMA_EWMA)$put
  PERDIDA_MAX_CUBIERTA <- (S0 - K + BS_PUT * exp(rr * Tt)) / S0
  COLLAR_K_CALL <- tryCatch(uniroot(function(Kc) bs(S0, Kc, Tt, rr, q, sig)$call - BS_PUT,
                                    c(S0, S0 * 10), tol = 1e-12)$root, error = function(e) NA_real_)

  # ---- D. Bonos ----
  bf <- leer_chico(ruta("bonos_fondo.csv"))
  bf[, `:=`(nominal_usd_mm = num(nominal_usd_mm), cupon_anual_pct = num(cupon_anual_pct),
            frecuencia = as.integer(num(frecuencia)), vencimiento = as.Date(parse_fecha(vencimiento)))]
  BONOS_VENCIDOS <- sum(!(bf$vencimiento > fval))
  bv <- bf[bf$vencimiento > fval]
  N_BONOS_VIGENTES <- nrow(bv)
  add_meses <- function(dd, k) {                         # dd + k meses, ajustando fin de mes
    lt <- as.POSIXlt(dd); tot <- lt$year * 12 + lt$mon + k
    yy <- tot %/% 12; mo <- tot %% 12
    prim <- as.Date(sprintf("%04d-%02d-01", yy + 1900, mo + 1))
    ult <- as.numeric(format(seq(prim, by = "month", length.out = 2)[2] - 1, "%d"))
    prim + (min(lt$mday, ult) - 1)
  }
  flujos <- do.call(rbind, lapply(seq_len(nrow(bv)), function(i) {
    paso <- 12 / bv$frecuencia[i]; fechas <- as.Date(character(0)); k <- 0
    repeat {
      dd <- add_meses(bv$vencimiento[i], -paso * k)
      if (dd <= fval) break
      fechas <- c(fechas, dd); k <- k + 1
    }
    cf <- bv$nominal_usd_mm[i] * bv$cupon_anual_pct[i] / 100 / bv$frecuencia[i]
    data.frame(t = as.numeric(fechas - fval) / 365,
               cf = cf + ifelse(fechas == bv$vencimiento[i], bv$nominal_usd_mm[i], 0))
  }))
  Vb <- function(shift = 0) sum(flujos$cf * exp(-zc(flujos$t, shift) * flujos$t))
  h1 <- 1e-4; V0 <- Vb(0); Vp <- Vb(h1); Vm <- Vb(-h1)
  DURACION_MOD <- (Vm - Vp) / (2 * V0 * h1)
  CONVEXIDAD <- (Vp + Vm - 2 * V0) / (V0 * h1^2)
  DV01 <- (Vm - Vp) / 2
  dy <- shock_pb / 1e4
  CAMBIO_SHOCK_REAL <- Vb(dy) / V0 - 1
  CAMBIO_SHOCK_DURACION <- -DURACION_MOD * dy
  CAMBIO_SHOCK_DUR_CONV <- -DURACION_MOD * dy + 0.5 * CONVEXIDAD * dy^2

  res <- c(NSS_B0 = B[1], NSS_B1 = B[2], NSS_B2 = B[3], NSS_B3 = B[4], NSS_TAU1 = TAU1, NSS_TAU2 = TAU2,
    NSS_RMSE_PB = sqrt(best$sse / length(z)) * 1e4, R_T = R_T, N_DIAS_HIST = n, Q_DIVIDENDOS = Q_DIV,
    SIGMA_HIST = SIGMA_HIST, SIGMA_EWMA = SIGMA_EWMA, SIGMA_GARCH_T = SIGMA_GARCH_T,
    BS_PUT = BS_PUT, BS_CALL = BS_CALL, PARIDAD = PARIDAD, BIN_PUT = BIN_PUT, MC_PUT = MC_PUT, MC_SE = MC_SE,
    PUT_DELTA = PUT_DELTA, PUT_GAMMA = PUT_GAMMA, PUT_VEGA = PUT_VEGA, PROB_EJERCICIO = PROB_EJERCICIO,
    BS_PUT_SIGMA_HIST = BS_PUT_SIGMA_HIST, BS_PUT_SIGMA_EWMA = BS_PUT_SIGMA_EWMA,
    PERDIDA_MAX_CUBIERTA = PERDIDA_MAX_CUBIERTA, COLLAR_K_CALL = COLLAR_K_CALL,
    N_BONOS_VIGENTES = N_BONOS_VIGENTES, VALOR_BONOS = V0, DURACION_MOD = DURACION_MOD,
    CONVEXIDAD = CONVEXIDAD, DV01 = DV01, CAMBIO_SHOCK_REAL = CAMBIO_SHOCK_REAL,
    CAMBIO_SHOCK_DURACION = CAMBIO_SHOCK_DURACION, CAMBIO_SHOCK_DUR_CONV = CAMBIO_SHOCK_DUR_CONV)
  cal <- c(FILAS_TASAS = FILAS_TASAS, FILAS_VERSION_ANTIGUA = FILAS_VERSION_ANTIGUA, FILAS_STALE = FILAS_STALE,
    TASAS_USADAS = TASAS_USADAS, TASAS_EN_PORCENTAJE = sum(en_pct), PLAZOS_EN_DIAS = sum(es_dias),
    PLAZOS_EN_MESES = sum(es_meses), TASAS_CONTINUAS = sum(conv == "continua"),
    TASAS_EFECTIVAS = sum(conv == "efectiva_anual"), TASAS_NOMINAL_SEMESTRAL = sum(conv == "nominal_semestral"),
    BONOS_VENCIDOS = BONOS_VENCIDOS)
  escribe("resultados_D5.csv", res, c("metrica", "valor"))
  escribe("calidad_tasas.csv", cal, c("indicador", "valor"))
  res
}

# =============================================================================
# 4. Pieza D6: habilidad o suerte (Newey-West) y modelos de volatilidad
# =============================================================================
pieza_D6 <- function(D) {
  pr <- leer_chico(ruta("parametros_D6.csv"))
  inicio <- parse_fecha(pr$inicio[1]); fin_est <- parse_fecha(pr$fin_estimacion[1])
  alfa <- num_p(pr, "alfa"); v <- as.integer(num_p(pr, "ventana")); lam <- num_p(pr, "lambda")
  ga4 <- num_p(pr, "garch_alfa_d4"); gb4 <- num_p(pr, "garch_beta_d4")
  PAN <- D[fecha >= inicio]
  fechas <- PAN$fecha; r <- PAN$rp; rmk <- PAN$rm; N <- length(r)
  IS <- fechas <= fin_est; n <- sum(IS); OOS <- which(!IS)

  # ---- B. Tasa libre de riesgo ----
  lin <- readLines(ruta("tbill_3m.csv"), warn = FALSE)
  lin <- lin[grepl("^[^#]", lin) & nzchar(trimws(lin))]
  tb <- fread(text = lin, colClasses = "character", strip.white = TRUE, showProgress = FALSE,
              sep = if (grepl(";", lin[1], fixed = TRUE)) ";" else ",")
  setnames(tb, gsub("[^a-z0-9_]", "", tolower(names(tb))))
  if (!all(c("date", "dtb3") %in% names(tb))) setnames(tb, 1:2, c("date", "dtb3"))
  FILAS_TBILL <- nrow(tb)
  tok <- trimws(tb$dtb3); tok[tok %in% c("", ".", "NA", "N/A", "NaN", "nan", "null", "NULL", "-")] <- NA
  tb$val <- suppressWarnings(num(tok))
  TBILL_FALTANTES <- sum(is.na(tb$val))
  tb$f <- fecha_tbill(tb$date)
  tv <- tb[!is.na(val) & !is.na(f), .(f, val)]
  tv <- tv[order(f)]; tv <- tv[!duplicated(f, fromLast = TRUE)]
  DIAS_FONDO_SIN_TBILL <- sum(!(fechas %in% tv$f))
  ix <- findInterval(fechas, tv$f); ix[ix == 0L] <- 1L
  rf_pct <- tv$val[ix]; rf <- rf_pct / 100 / 252
  RF_PROMEDIO_PCT <- mean(rf_pct[IS])
  e <- (r - rf)[IS]; em <- (rmk - rf)[IS]

  # ---- C. Habilidad o suerte ----
  ebar <- mean(e); s <- sd(e)
  T_CLASICO <- ebar / (s / sqrt(n))
  L <- floor(4 * (n / 100)^(2 / 9))
  gam <- function(x, j) sum((x[(j + 1):n] - mean(x)) * (x[1:(n - j)] - mean(x))) / n
  Vnw <- gam(e, 0)
  for (j in seq_len(L)) Vnw <- Vnw + 2 * (1 - j / (L + 1)) * gam(e, j)
  T_NW <- ebar / sqrt(Vnw / n)
  X <- cbind(1, em); XtXi <- solve(crossprod(X))
  cf <- as.numeric(XtXi %*% crossprod(X, e)); u <- as.numeric(e - X %*% cf)
  V_cl <- (sum(u^2) / (n - 2)) * XtXi
  S <- crossprod(X * u)
  for (j in seq_len(L)) {
    Gj <- crossprod(X[(j + 1):n, , drop = FALSE] * u[(j + 1):n], X[1:(n - j), , drop = FALSE] * u[1:(n - j)])
    S <- S + (1 - j / (L + 1)) * (Gj + t(Gj))
  }
  V_nw <- XtXi %*% S %*% XtXi

  # ---- D. GARCH por grilla y RiskMetrics ----
  rI <- r[IS]; r2I <- rI^2; s0 <- var(rI)
  ll_h <- function(h) -0.5 * sum(log(2 * pi) + log(h) + r2I / h)
  h_garch <- function(a, b, rr, s0) {
    nn <- length(rr); h <- numeric(nn + 1); h[1] <- s0; om <- (1 - a - b) * s0; r2 <- rr^2
    for (t in 2:(nn + 1)) h[t] <- om + a * r2[t - 1] + b * h[t - 1]
    h
  }
  h_rm <- function(l, rr, s0) {
    nn <- length(rr); h <- numeric(nn + 1); h[1] <- s0; r2 <- rr^2
    for (t in 2:(nn + 1)) h[t] <- l * h[t - 1] + (1 - l) * r2[t - 1]
    h
  }
  G <- expand.grid(ib = 50:98, ia = 1:30)
  G$a <- G$ia / 100; G$b <- G$ib / 100
  G <- G[round(G$a + G$b, 10) < 0.995, ]
  G$ll <- mapply(function(a, b) ll_h(h_garch(a, b, rI, s0)[1:n]), G$a, G$b)
  k <- which.max(G$ll)
  GA <- G$a[k]; GB <- G$b[k]
  # ---- E. Validación fuera de muestra ----
  hg <- h_garch(GA, GB, r, s0); hr <- h_rm(lam, r, s0)
  N_OOS <- length(OOS)
  QH <- QE <- QG <- MEJOR <- INC <- KUP <- NA_real_
  if (N_OOS > 0) {
    hh <- vapply(OOS, function(t) var(r[max(1, t - v):(t - 1)]), 0)
    qk <- function(h) mean(log(h) + r[OOS]^2 / h)
    QH <- qk(hh); QE <- qk(hr[OOS]); QG <- qk(hg[OOS])
    MEJOR <- which.min(c(QH, QE, QG))
    ic <- as.integer(-r[OOS] > qnorm(alfa) * sqrt(hg[OOS]))
    INC <- sum(ic); KUP <- pchisq(kupiec_lr(ic, 1 - alfa), 1, lower.tail = FALSE)
  }
  res <- c(N_IS = n, MEDIA_EXCESO = ebar, T_CLASICO = T_CLASICO, NW_LAGS = L, T_NW = T_NW,
    ALFA_ANUAL = 252 * cf[1], BETA = cf[2], T_ALFA_CLASICO = cf[1] / sqrt(V_cl[1, 1]),
    T_ALFA_NW = cf[1] / sqrt(V_nw[1, 1]), T_BETA_NW = cf[2] / sqrt(V_nw[2, 2]),
    GARCH_ALFA = GA, GARCH_BETA = GB, GARCH_PERSISTENCIA = GA + GB,
    GARCH_VIDA_MEDIA = log(0.5) / log(GA + GB), GARCH_LOGVER = G$ll[k],
    LOGVER_D4 = ll_h(h_garch(ga4, gb4, rI, s0)[1:n]), LOGVER_RM = ll_h(h_rm(lam, rI, s0)[1:n]),
    N_OOS = N_OOS, QLIKE_HIST = QH, QLIKE_EWMA = QE, QLIKE_GARCH = QG, MEJOR_MODELO = MEJOR,
    INCUMPL_GARCH_OOS = INC, KUPIEC_PVALOR_GARCH_OOS = KUP, VOL_GARCH_SIGUIENTE = sqrt(252 * hg[N + 1]))
  cal <- c(FILAS_TBILL = FILAS_TBILL, TBILL_FALTANTES = TBILL_FALTANTES,
           DIAS_FONDO_SIN_TBILL = DIAS_FONDO_SIN_TBILL, RF_PROMEDIO_PCT = RF_PROMEDIO_PCT)
  escribe("resultados_D6.csv", res, c("metrica", "valor"))
  escribe("calidad_D6.csv", cal, c("indicador", "valor"))
  res
}

# =============================================================================
# 5. Programa principal
# =============================================================================
main <- function() {
  t0 <- Sys.time()
  D <- cargar_panel()
  m4 <- pieza_D4(D); msg("D4 listo")
  m5 <- pieza_D5(D); msg("D5 listo")
  m6 <- pieza_D6(D); msg("D6 listo")
  todas <- c(m4, m5, m6)
  orden <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST",
             "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO",
             "R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL",
             "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL",
             "T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA",
             "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")
  # N_DIAS y T_CLASICO... se toman de la pieza que corresponde (D4, D5, D6) y no se pisan
  pick <- c(m4[orden[1:10]], m5[c("R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL",
            "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL")], m6[orden[21:30]])
  names(pick) <- orden
  escribe("resultados_E3.csv", pick, c("metrica", "valor"))
  msg("Listo. resultados_E3.csv en ", OUT, ". Tiempo total: ",
      round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
  invisible(pick)
}
main()
