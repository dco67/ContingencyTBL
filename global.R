library(shiny)
library(rhandsontable)
library(ggplot2)
library(BayesFactor)

# -------------------------------------------------------------------------
# Analyse de tableaux de contingence — 2026
# Daniel Coulombe, Ph.D.
# Inférence sur la relation entre deux variables qualitatives : khi-deux,
# rapport de vraisemblance, test exact de Fisher, rapport de cotes,
# mesures d'association, facteur de Bayes et simulation.
# -------------------------------------------------------------------------

pal <- list(bleu = "#2C7FB8", vert = "#238B45", rouge = "#D7301F",
            gris = "#666666", violet = "#756BB1", clair = "#BDBDBD")
pal_cat <- c("#2C7FB8", "#D95F02", "#1B9E77", "#7570B3", "#E7298A", "#66A61E")

theme_pedago <- function(base = 18) {
  theme_minimal(base_size = base) +
    theme(
      plot.title = element_text(size = base + 2, face = "bold"),
      plot.subtitle = element_text(size = base - 2),
      axis.title = element_text(size = base, face = "bold"),
      axis.text = element_text(size = base - 3),
      legend.title = element_text(size = base - 3, face = "bold"),
      legend.text = element_text(size = base - 3),
      panel.grid.minor = element_blank()
    )
}

# Virgule décimale pendant le dessin seulement (une option globale
# dérègle les curseurs et les champs numériques de Shiny).
renderPlot <- function(expr, ..., env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  expr <- bquote({
    .op <- options(OutDec = ",")
    tryCatch({
      .res <- .(expr)
      if (inherits(.res, "ggplot")) print(.res)
      invisible(NULL)
    }, finally = options(.op))
  })
  shiny::renderPlot(expr, ..., env = env, quoted = TRUE)
}

# ---- Mise en forme des nombres ------------------------------------------
fmt <- function(x, d = 3) {
  x <- round(as.numeric(x), d)
  x[!is.na(x) & x == 0] <- 0
  out <- formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = " ")
  out[is.na(x)] <- "—"
  out[is.infinite(x)] <- ifelse(x[is.infinite(x)] > 0, "∞", "−∞")
  sub("^-", "−", out)
}
fmj <- function(x, d = 3) {
  x <- round(as.numeric(x), d)
  x[!is.na(x) & x == 0] <- 0
  out <- formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = " ")
  out <- gsub(",", "{,}", out, fixed = TRUE)
  out <- gsub(" ", "\\,", out, fixed = TRUE)
  out[is.na(x)] <- "\\text{indéterminé}"
  out[is.infinite(x)] <- ifelse(x[is.infinite(x)] > 0, "\\infty", "-\\infty")
  out
}
ent <- function(x) formatC(round(x), format = "d", big.mark = " ")
entj <- function(x) gsub(" ", "\\,", formatC(round(x), format = "d", big.mark = " "), fixed = TRUE)
pct <- function(x, d = 1) paste0(fmt(100 * x, d), " %")
# Valeur p : « < 0,001 » plutôt que 0,000.
fmp <- function(p, d = 3) {
  if (is.na(p)) return("—")
  if (p < 10^-d) paste0("< ", fmt(10^-d, d)) else fmt(p, d)
}
fmpj <- function(p, d = 3) {
  if (is.na(p)) return("\\text{indéterminé}")
  if (p < 10^-d) paste0("< ", fmj(10^-d, d)) else fmj(p, d)
}

carte <- function(titre, valeur, cible = FALSE, note = NULL) {
  div(class = paste("metric-box", if (cible) "metric-target" else ""),
      div(class = "metric-label", titre),
      div(class = "metric-value", valeur),
      if (!is.null(note)) div(class = "metric-note", note))
}

# =========================================================================
# 1. Exemples
# =========================================================================

exemples <- list(
  the = list(
    nom = "La dégustation de thé de Fisher (2 × 2, petit effectif)",
    tab = matrix(c(3, 1, 1, 3), 2, byrow = TRUE),
    nom_A = "Versé en premier", cat_A = c("Lait", "Thé"),
    nom_B = "Réponse de la dame", cat_B = c("Lait", "Thé"),
    type_A = "Nominale", type_B = "Nominale",
    note = "Huit tasses, dont quatre où le lait a été versé en premier (Fisher, 1935). Les effectifs attendus valent 2 : le test exact s'impose."
  ),
  titanic_sexe = list(
    nom = "Titanic : sexe et survie (2 × 2)",
    tab = matrix(c(367, 1364, 344, 126), 2, byrow = TRUE),
    nom_A = "Sexe", cat_A = c("Homme", "Femme"),
    nom_B = "Survie", cat_B = c("Oui", "Non"),
    type_A = "Nominale", type_B = "Nominale",
    note = "Les 2 201 personnes à bord dont on connaît le sort (passagers et équipage)."
  ),
  titanic_classe = list(
    nom = "Titanic : classe et survie (4 × 2)",
    tab = matrix(c(203, 122, 118, 167, 178, 528, 212, 673), 4, byrow = TRUE),
    nom_A = "Classe", cat_A = c("Première", "Deuxième", "Troisième", "Équipage"),
    nom_B = "Survie", cat_B = c("Oui", "Non"),
    type_A = "Nominale", type_B = "Nominale",
    note = "L'équipage n'est pas une « classe » au sens ordinal : la variable est traitée comme nominale."
  ),
  cheveux = list(
    nom = "Couleur des cheveux et des yeux (4 × 4)",
    tab = matrix(c(68, 20, 15, 5, 119, 84, 54, 29, 26, 17, 14, 14, 7, 94, 10, 16), 4, byrow = TRUE),
    nom_A = "Cheveux", cat_A = c("Noirs", "Bruns", "Roux", "Blonds"),
    nom_B = "Yeux", cat_B = c("Bruns", "Bleus", "Noisette", "Verts"),
    type_A = "Nominale", type_B = "Nominale",
    note = "592 étudiants d'une université américaine (Snee, 1974)."
  ),
  scolarite = list(
    nom = "Scolarité et participation (3 × 3, deux ordinales)",
    tab = matrix(c(30, 10, 5, 15, 25, 10, 5, 15, 35), 3, byrow = TRUE),
    nom_A = "Scolarité", cat_A = c("Secondaire", "Collégial", "Universitaire"),
    nom_B = "Participation", cat_B = c("Faible", "Modérée", "Forte"),
    type_A = "Ordinale", type_B = "Ordinale",
    note = "Données fictives de 150 personnes. La participation décrit la fréquence des interventions lors d'une activité de groupe."
  ),
  satisfaction = list(
    nom = "Mode de participation et satisfaction (nominale × ordinale)",
    tab = matrix(c(4, 24, 12, 10, 24, 6, 16, 22, 2), 3, byrow = TRUE),
    nom_A = "Mode de participation", cat_A = c("En présence", "Hybride", "À distance"),
    nom_B = "Satisfaction", cat_B = c("Faible", "Moyenne", "Élevée"),
    type_A = "Nominale", type_B = "Ordinale",
    note = "Données fictives de 120 personnes inscrites à une activité de formation."
  ),
  petit = list(
    nom = "Petits effectifs attendus (3 × 3)",
    tab = matrix(c(6, 1, 0, 2, 5, 1, 1, 2, 4), 3, byrow = TRUE),
    nom_A = "Traitement", cat_A = c("T1", "T2", "T3"),
    nom_B = "Réponse", cat_B = c("R1", "R2", "R3"),
    type_A = "Nominale", type_B = "Nominale",
    note = "22 observations seulement : plusieurs effectifs attendus sont inférieurs à 5. Comparez la valeur p asymptotique et la valeur p exacte."
  )
)

# Noms de catégories : texte séparé par des points-virgules, complété au besoin.
noms_cat <- function(txt, k, prefixe) {
  v <- trimws(strsplit(if (is.null(txt)) "" else txt, ";", fixed = TRUE)[[1]])
  v <- v[nzchar(v)]
  defaut <- paste0(prefixe, seq_len(k))
  if (length(v) < k) v <- c(v, defaut[(length(v) + 1):k])
  v <- v[seq_len(k)]
  make.unique(v, sep = " ")
}

# Vérifie le tableau saisi ; les cases vides valent 0.
valider_tableau <- function(m) {
  if (is.null(m) || length(m) == 0) return(list(ok = FALSE, msg = "Le tableau est vide."))
  raw <- as.matrix(m)
  num <- suppressWarnings(matrix(as.numeric(raw), nrow(raw), ncol(raw)))
  vide <- is.na(raw) | trimws(as.character(raw)) == ""
  if (any(!vide & is.na(num)))
    return(list(ok = FALSE, msg = "Chaque case doit contenir un effectif entier ou rester vide."))
  num[is.na(num)] <- 0
  if (any(num < 0)) return(list(ok = FALSE, msg = "Les effectifs ne peuvent pas être négatifs."))
  if (any(abs(num - round(num)) > 1e-8))
    return(list(ok = FALSE, msg = "Les effectifs d'un tableau de contingence sont des nombres entiers."))
  if (sum(num) == 0) return(list(ok = FALSE, msg = "Inscrivez les effectifs dans le tableau."))
  if (any(rowSums(num) == 0) || any(colSums(num) == 0))
    return(list(ok = FALSE, msg = "Chaque ligne et chaque colonne doit contenir au moins une observation."))
  list(ok = TRUE, tab = round(num))
}

# =========================================================================
# 2. Khi-deux, rapport de vraisemblance, résidus
# =========================================================================

analyse_khi2 <- function(t) {
  n <- sum(t); rs <- rowSums(t); cs <- colSums(t)
  r <- nrow(t); k <- ncol(t)
  E <- outer(rs, cs) / n
  contrib <- (t - E)^2 / E
  chi2 <- sum(contrib)
  g_terme <- ifelse(t > 0, 2 * t * log(t / E), 0)
  G2 <- sum(g_terme)
  dl <- (r - 1) * (k - 1)
  out <- list(
    n = n, r = r, k = k, rs = rs, cs = cs, E = E, dl = dl,
    chi2 = chi2, p = pchisq(chi2, dl, lower.tail = FALSE),
    G2 = G2, p_G2 = pchisq(G2, dl, lower.tail = FALSE),
    contrib = contrib, g_terme = g_terme,
    res_brut = t - E,
    res_pearson = (t - E) / sqrt(E),
    res_ajuste = (t - E) / sqrt(E * outer(1 - rs / n, 1 - cs / n)),
    n_petits = sum(E < 5), min_E = min(E)
  )
  if (r == 2 && k == 2) {
    a <- t[1, 1]; b <- t[1, 2]; c <- t[2, 1]; d <- t[2, 2]
    corr <- min(n / 2, abs(a * d - b * c))      # même règle que chisq.test()
    out$yates <- n * (abs(a * d - b * c) - corr)^2 / prod(rs) / prod(cs)
    out$p_yates <- pchisq(out$yates, 1, lower.tail = FALSE)
    out$yates_plafond <- abs(a * d - b * c) < n / 2
  }
  out
}

# Conditions usuelles (Cochran) : aucun attendu < 1 et au plus 20 % < 5.
conditions_khi2 <- function(E) {
  prop <- mean(E < 5)
  list(ok = min(E) >= 1 && prop <= 0.20, min_E = min(E), n_petits = sum(E < 5),
       prop = prop, n_cases = length(E))
}

# Valeur p par permutation : tableaux tirés avec les mêmes marges (r2dtable).
p_monte_carlo <- function(t, B = 9999, graine = 2026, stat = "chi2") {
  set.seed(graine)
  obs <- stat_tab(t, stat)
  sims <- vapply(r2dtable(B, rowSums(t), colSums(t)), stat_tab, numeric(1), nom = stat)
  list(p = (1 + sum(sims >= obs - 1e-9)) / (B + 1), B = B, sims = sims, obs = obs)
}

# =========================================================================
# 3. Test exact de Fisher
# =========================================================================

# Distribution hypergéométrique de a (case 1,1) pour un tableau 2 × 2.
fisher_2x2 <- function(t) {
  a <- t[1, 1]; r1 <- sum(t[1, ]); r2 <- sum(t[2, ]); c1 <- sum(t[, 1])
  amin <- max(0, c1 - r2); amax <- min(r1, c1)
  vals <- amin:amax
  prob <- dhyper(vals, r1, r2, c1)
  p_obs <- dhyper(a, r1, r2, c1)
  extreme <- prob <= p_obs * (1 + 1e-7)
  list(vals = vals, prob = prob, a = a, p_obs = p_obs, extreme = extreme,
       p = min(1, sum(prob[extreme])),
       p_gauche = sum(prob[vals <= a]), p_droite = sum(prob[vals >= a]))
}

# Fisher-Freeman-Halton pour un tableau R × C (exact si possible, sinon simulé).
fisher_rc <- function(t, graine = 2026) {
  res <- tryCatch(fisher.test(t, workspace = 2e7), error = function(e) NULL)
  if (!is.null(res)) return(list(p = res$p.value, exact = TRUE))
  set.seed(graine)
  res <- fisher.test(t, simulate.p.value = TRUE, B = 1e5)
  list(p = res$p.value, exact = FALSE, B = 1e5)
}

# =========================================================================
# 4. Tableau 2 × 2 : risques, cotes, rapport de cotes
# =========================================================================

mesures_2x2 <- function(t, conf = 0.95) {
  z <- qnorm(1 - (1 - conf) / 2)
  corrige <- any(t == 0)
  u <- if (corrige) t + 0.5 else t          # correction de Haldane-Anscombe
  a <- u[1, 1]; b <- u[1, 2]; c <- u[2, 1]; d <- u[2, 2]
  p1 <- a / (a + b); p2 <- c / (c + d)
  RR <- p1 / p2
  se_lRR <- sqrt(b / (a * (a + b)) + d / (c * (c + d)))
  OR <- (a * d) / (b * c)
  se_lOR <- sqrt(1 / a + 1 / b + 1 / c + 1 / d)
  ft <- fisher.test(t, conf.level = conf)
  list(corrige = corrige, u = u, z = z, conf = conf,
       p1 = p1, p2 = p2, diff = p1 - p2,
       se_diff = sqrt(p1 * (1 - p1) / (a + b) + p2 * (1 - p2) / (c + d)),
       RR = RR, se_lRR = se_lRR, RR_ic = exp(log(RR) + c(-1, 1) * z * se_lRR),
       cote1 = a / b, cote2 = c / d,
       OR = OR, lOR = log(OR), se_lOR = se_lOR,
       lOR_ic = log(OR) + c(-1, 1) * z * se_lOR,
       OR_ic = exp(log(OR) + c(-1, 1) * z * se_lOR),
       OR_cond = unname(ft$estimate), OR_cond_ic = as.numeric(ft$conf.int))
}

# =========================================================================
# 5. Mesures d'association
# =========================================================================

entropie <- function(p) { p <- p[p > 0]; -sum(p * log2(p)) }

indices_nom <- function(t) {
  n <- sum(t); r <- nrow(t); k <- ncol(t); rs <- rowSums(t); cs <- colSums(t)
  E <- outer(rs, cs) / n
  chi2 <- sum((t - E)^2 / E)
  m <- min(r, k)
  C <- sqrt(chi2 / (chi2 + n)); Cmax <- sqrt((m - 1) / m)
  # Lambda : réduction proportionnelle de l'erreur de prédiction (mode).
  maxA <- max(rs); maxB <- max(cs)
  sA <- sum(apply(t, 2, max)); sB <- sum(apply(t, 1, max))
  # Tau de Goodman et Kruskal : erreur de prédiction proportionnelle.
  errB <- 1 - sum(cs^2) / n^2; errA <- 1 - sum(rs^2) / n^2
  tauB <- (sum(t^2 / rs) / n - sum(cs^2) / n^2) / errB
  tauA <- (sum(t(t(t)^2 / cs)) / n - sum(rs^2) / n^2) / errA
  # Information mutuelle (bits) et coefficients d'incertitude.
  p <- t / n
  HA <- entropie(rs / n); HB <- entropie(cs / n); HAB <- entropie(as.vector(p))
  MI <- HA + HB - HAB
  out <- list(
    chi2 = chi2, n = n, m = m,
    phi = sqrt(chi2 / n),
    V = sqrt(chi2 / (n * (m - 1))),
    T = sqrt(chi2 / (n * sqrt((r - 1) * (k - 1)))),
    C = C, Cmax = Cmax, C_corr = C / Cmax,
    lambda_BA = if (n > maxB) (sB - maxB) / (n - maxB) else NA,   # B prédite par A
    lambda_AB = if (n > maxA) (sA - maxA) / (n - maxA) else NA,   # A prédite par B
    lambda_sym = (sA + sB - maxA - maxB) / (2 * n - maxA - maxB),
    tau_BA = tauB, tau_AB = tauA,
    HA = HA, HB = HB, HAB = HAB, MI = MI,
    U_BA = MI / HB, U_AB = MI / HA, U_sym = 2 * MI / (HA + HB),
    MI_norm = MI / sqrt(HA * HB)
  )
  if (r == 2 && k == 2) {
    a <- t[1, 1]; b <- t[1, 2]; c <- t[2, 1]; d <- t[2, 2]
    out$phi_signe <- (a * d - b * c) / sqrt(prod(rs) * prod(cs))
    out$Q <- if (a * d + b * c > 0) (a * d - b * c) / (a * d + b * c) else NA
    out$Y <- if (a * d + b * c > 0) (sqrt(a * d) - sqrt(b * c)) / (sqrt(a * d) + sqrt(b * c)) else NA
  }
  out
}

# Paires concordantes (P) et discordantes (Q), égalités.
paires_tab <- function(t) {
  r <- nrow(t); k <- ncol(t); P <- 0; Q <- 0
  for (i in seq_len(r)) for (j in seq_len(k)) {
    if (i < r && j < k) P <- P + t[i, j] * sum(t[(i + 1):r, (j + 1):k])
    if (i < r && j > 1) Q <- Q + t[i, j] * sum(t[(i + 1):r, 1:(j - 1)])
  }
  n <- sum(t)
  list(P = P, Q = Q, N0 = n * (n - 1) / 2,
       TA = sum(rowSums(t) * (rowSums(t) - 1) / 2),
       TB = sum(colSums(t) * (colSums(t) - 1) / 2))
}

indices_ord <- function(t) {
  n <- sum(t); m <- min(dim(t)); pr <- paires_tab(t)
  # Association linéaire par linéaire : M² = (n − 1) r², scores 1, 2, 3...
  u <- seq_len(nrow(t)); v <- seq_len(ncol(t))
  mu <- sum(rowSums(t) * u) / n; mv <- sum(colSums(t) * v) / n
  sxy <- sum(t * outer(u - mu, v - mv))
  sxx <- sum(rowSums(t) * (u - mu)^2); syy <- sum(colSums(t) * (v - mv)^2)
  r_sc <- sxy / sqrt(sxx * syy)
  M2 <- (n - 1) * r_sc^2
  list(P = pr$P, Q = pr$Q, N0 = pr$N0, TA = pr$TA, TB = pr$TB,
       gamma = if (pr$P + pr$Q > 0) (pr$P - pr$Q) / (pr$P + pr$Q) else NA,
       tau_b = (pr$P - pr$Q) / sqrt((pr$N0 - pr$TA) * (pr$N0 - pr$TB)),
       tau_c = 2 * m * (pr$P - pr$Q) / (n^2 * (m - 1)),
       d_BA = (pr$P - pr$Q) / (pr$N0 - pr$TA),   # B dépendante (égalités sur A exclues)
       d_AB = (pr$P - pr$Q) / (pr$N0 - pr$TB),   # A dépendante
       r_scores = r_sc, M2 = M2, p_M2 = pchisq(M2, 1, lower.tail = FALSE))
}

# Nominale × ordinale : Kruskal-Wallis sur les rangs moyens de la variable
# ordinale, les groupes étant les catégories de la variable nominale.
# ord = "B" : la variable ordinale est en colonnes ; ord = "A" : en lignes.
kruskal_tab <- function(t, ord = "B") {
  if (ord == "A") t <- t(t)
  n <- sum(t); cs <- colSums(t); rs <- rowSums(t); g <- nrow(t)
  bornes <- cumsum(cs)
  rang_moy <- bornes - (cs - 1) / 2              # rang moyen de chaque catégorie ordinale
  R_grp <- as.vector(t %*% rang_moy)              # somme des rangs par groupe
  Rbar <- R_grp / rs
  H0 <- 12 / (n * (n + 1)) * sum(R_grp^2 / rs) - 3 * (n + 1)
  corr <- 1 - sum(cs^3 - cs) / (n^3 - n)          # correction pour les égalités
  H <- H0 / corr
  list(H = H, dl = g - 1, p = pchisq(H, g - 1, lower.tail = FALSE),
       eps2 = H / (n - 1), rang_moy = rang_moy, Rbar = Rbar, corr = corr, groupes = rownames(t))
}

# Repères de Cohen (1988) pour w = √(χ²/n), ramenés à l'échelle de V.
reperes_V <- function(m) c(petit = 0.1, moyen = 0.3, grand = 0.5) / sqrt(m - 1)
lecture_V <- function(V, m) {
  rp <- reperes_V(m)
  if (V < rp[1]) "négligeable" else if (V < rp[2]) "faible" else if (V < rp[3]) "moyenne" else "forte"
}

# =========================================================================
# 6. Statistiques pour la simulation
# =========================================================================

choix_stat <- function(r, k, ordinal) {
  ch <- c("Khi-deux de Pearson" = "chi2", "Rapport de vraisemblance G²" = "G2",
          "V de Cramér" = "V")
  if (r == 2 && k == 2) ch <- c(ch, "Phi (avec son signe)" = "phi", "Q de Yule" = "Q")
  ch <- c(ch, "Lambda symétrique" = "lambda", "Information mutuelle" = "MI")
  if (ordinal) ch <- c(ch, "Gamma de Goodman et Kruskal" = "gamma", "Tau-b de Kendall" = "tau_b")
  ch
}

# Calcule une statistique ; les lignes ou colonnes vides sont retirées.
stat_tab <- function(t, nom) {
  t <- t[rowSums(t) > 0, colSums(t) > 0, drop = FALSE]
  if (nrow(t) < 2 || ncol(t) < 2) return(NA_real_)
  if (nom %in% c("chi2", "G2")) {
    n <- sum(t); E <- outer(rowSums(t), colSums(t)) / n
    if (nom == "chi2") return(sum((t - E)^2 / E))
    return(sum(ifelse(t > 0, 2 * t * log(t / E), 0)))
  }
  if (nom %in% c("gamma", "tau_b")) return(indices_ord(t)[[nom]])
  if (nom == "phi") { if (!all(dim(t) == 2)) return(NA_real_); return(indices_nom(t)$phi_signe) }
  if (nom == "Q") { if (!all(dim(t) == 2)) return(NA_real_); return(indices_nom(t)$Q) }
  ind <- indices_nom(t)
  switch(nom, V = ind$V, lambda = ind$lambda_sym, MI = ind$MI, NA_real_)
}

# mode = "H0" : tableaux aux mêmes marges, sous l'indépendance.
# mode = "boot" : rééchantillonnage des n observations (marges libres).
simuler_stat <- function(t, nom, B, mode, graine) {
  set.seed(graine)
  if (mode == "H0") {
    tabs <- r2dtable(B, rowSums(t), colSums(t))
  } else {
    n <- sum(t)
    cnt <- rmultinom(B, n, as.vector(t) / n)
    tabs <- lapply(seq_len(B), function(i) matrix(cnt[, i], nrow(t), ncol(t)))
  }
  vals <- vapply(tabs, function(x) suppressWarnings(stat_tab(x, nom)), numeric(1))
  vals[is.finite(vals)]
}

# =========================================================================
# 7. Facteur de Bayes
# =========================================================================

plans_bf <- c("Effectif total fixé (multinomial conjoint)" = "jointMulti",
              "Totaux des lignes fixés (multinomiaux indépendants)" = "lignes",
              "Totaux des colonnes fixés (multinomiaux indépendants)" = "colonnes",
              "Aucun total fixé (Poisson)" = "poisson")

facteur_bayes <- function(t, plan) {
  res <- tryCatch({
    bf <- switch(plan,
      jointMulti = contingencyTableBF(t, sampleType = "jointMulti"),
      lignes = contingencyTableBF(t, sampleType = "indepMulti", fixedMargin = "rows"),
      colonnes = contingencyTableBF(t, sampleType = "indepMulti", fixedMargin = "cols"),
      poisson = contingencyTableBF(t, sampleType = "poisson"))
    e <- extractBF(bf, logbf = TRUE)
    list(bf = exp(e$bf), logbf = e$bf, err = e$error)
  }, error = function(e) NULL)
  res
}

# Échelle de Jeffreys, adaptée par Lee et Wagenmakers (2013).
lecture_bf <- function(bf) {
  if (is.na(bf)) return("indéterminée")
  if (bf >= 1) {
    niv <- cut(bf, c(1, 3, 10, 30, 100, Inf), right = FALSE,
               labels = c("anecdotique", "modérée", "forte", "très forte", "extrême"))
    paste0("une preuve ", niv, " en faveur d'une association (H₁)")
  } else {
    inv <- 1 / bf
    niv <- cut(inv, c(1, 3, 10, 30, 100, Inf), right = FALSE,
               labels = c("anecdotique", "modérée", "forte", "très forte", "extrême"))
    paste0("une preuve ", niv, " en faveur de l'indépendance (H₀)")
  }
}

# =========================================================================
# 8. Tableaux HTML
# =========================================================================

# mode : eff, att, lig, col, tot, brut, pearson, ajuste, contrib
tableau_html <- function(t, mode, ak = NULL, nom_A = "A", nom_B = "B", d = 3) {
  n <- sum(t); rs <- rowSums(t); cs <- colSums(t)
  if (is.null(ak)) ak <- analyse_khi2(t)
  res_mode <- mode %in% c("pearson", "ajuste")
  if (res_mode) {
    z <- if (mode == "pearson") ak$res_pearson else ak$res_ajuste
    lim <- max(4, abs(z))
    coul <- grDevices::colorRamp(c("#4575B4", "#FFFFFF", "#D73027"))
    teinte <- function(x) {
      v <- coul((x + lim) / (2 * lim))
      grDevices::rgb(v[1], v[2], v[3], maxColorValue = 255, alpha = 170)
    }
  }
  cell <- function(i, j) {
    switch(mode,
      eff = ent(t[i, j]),
      att = fmt(ak$E[i, j], d),
      lig = pct(t[i, j] / rs[i]),
      col = pct(t[i, j] / cs[j]),
      tot = pct(t[i, j] / n),
      brut = fmt(ak$res_brut[i, j], d),
      contrib = fmt(ak$contrib[i, j], d),
      pearson = , ajuste = span(style = paste0("display:block; padding:0.1em 0.3em; background:",
                                               teinte(z[i, j])), fmt(z[i, j], 2)))
  }
  avec_marges <- mode %in% c("eff", "att", "lig", "col", "tot")
  marge_l <- function(i) switch(mode, eff = , att = ent(rs[i]), lig = pct(1),
                                col = pct(rs[i] / n), tot = pct(rs[i] / n))
  marge_c <- function(j) switch(mode, eff = , att = ent(cs[j]), lig = pct(cs[j] / n),
                                col = pct(1), tot = pct(cs[j] / n))
  total <- switch(mode, eff = , att = ent(n), pct(1))
  if (mode == "contrib") total <- fmt(ak$chi2, d)
  tags$table(class = "ctab",
    tags$thead(
      tags$tr(tags$th(class = "coin", paste(nom_A, "\\", nom_B)),
              lapply(colnames(t), tags$th),
              if (avec_marges) tags$th(class = "marge", "Total"))),
    tags$tbody(
      lapply(seq_len(nrow(t)), function(i)
        tags$tr(tags$th(rownames(t)[i]),
                lapply(seq_len(ncol(t)), function(j) tags$td(cell(i, j))),
                if (avec_marges) tags$td(class = "marge", marge_l(i)))),
      if (avec_marges)
        tags$tr(class = "marge", tags$th("Total"),
                lapply(seq_len(ncol(t)), function(j) tags$td(marge_c(j))),
                tags$td(total)),
      if (mode == "contrib")
        tags$tr(class = "marge", tags$th("Somme : χ²"),
                tags$td(colspan = ncol(t), total))
    ))
}
