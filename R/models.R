## Statistical models ##
#
# Two families of models are fitted for every question:
#
# 1. "November models": the simple models reported in the 12 November update
#    (one GLM or linear model, every survey night or anole independent).
#    Kept for continuity, so collaborators can compare like with like.
#
# 2. "Site-aware models": the same question, fixing two problems that the
#    simple models have:
#    - Non-independence. Nights (and anoles) from the same site share the
#      habitat, the observers and the local population. A random intercept per
#      site, (1 | site), lets each site have its own baseline.
#    - Overdispersion. Anole counts vary far more than a Poisson model allows
#      (the Pearson dispersion of the November count models was ~15). The
#      negative binomial adds a parameter for that extra variation; without it
#      p-values are far too small.
#
# Every function returns the fitted models; `effect_table()` turns them into
# one tidy row per model for the pages.

# Pearson dispersion: ~1 means the variance assumption holds; >> 1 overdispersed
dispersion <- function(m) sum(stats::residuals(m, type = "pearson")^2) / stats::df.residual(m)

# One row per model: the coefficient of `term`, its SE, p-value and the effect
# on the response scale (odds ratio, rate ratio or cm), scaled by `per` units
effect_row <- function(model, term, label, per = 1, unit = "") {
  n_obs <- nrow(stats::model.frame(model))
  cf <- summary(model)$coefficients
  est <- cf[term, 1]; se <- cf[term, 2]
  p <- if (ncol(cf) >= 4) cf[term, 4] else 2 * stats::pnorm(-abs(est / se))
  fam <- tryCatch(stats::family(model)$family, error = function(e) "gaussian")
  link <- tryCatch(stats::family(model)$link, error = function(e) "identity")
  effect <- if (link == "identity") est * per else exp(est * per)
  lo <- if (link == "identity") (est - 1.96 * se) * per else exp((est - 1.96 * se) * per)
  hi <- if (link == "identity") (est + 1.96 * se) * per else exp((est + 1.96 * se) * per)
  tibble::tibble(
    model = label,
    family = sub("Negative Binomial.*", "negative binomial", fam),
    n = n_obs,
    estimate = est, se = se, p = p,
    effect = effect, effect_lo = lo, effect_hi = hi,
    effect_scale = dplyr::case_when(
      link == "logit" ~ paste("odds ratio per", per, unit),
      link == "log" ~ paste("rate ratio per", per, unit),
      TRUE ~ paste("change per", per, unit)
    )
  )
}

# ---- Seasonal change: are anoles getting harder to find as the season goes on?
# The November models used `day` (days since the first night); the site-aware
# models use `week` (= day / 7), which is the same slope on a scale the
# fitting algorithm handles better. Both are reported per week.
fit_season_models <- function(nights) {
  list(
    # November models
    presence_glm = stats::glm(present_num ~ day, family = binomial, data = nights),
    count_poisson = stats::glm(anoles ~ day, family = poisson, data = nights),
    # Site-aware models
    presence_site = lme4::glmer(present_num ~ week + (1 | site), family = binomial, data = nights),
    count_nb_site = lme4::glmer.nb(anoles ~ week + (1 | site), data = nights)
  )
}

season_table <- function(m) {
  dplyr::bind_rows(
    effect_row(m$presence_glm, "day", "Presence ~ day (Nov model)", 7, "week"),
    effect_row(m$presence_site, "week", "Presence ~ week + (1 | site)", 1, "week"),
    effect_row(m$count_poisson, "day", "Count ~ day, Poisson (Nov model)", 7, "week"),
    effect_row(m$count_nb_site, "week", "Count ~ week + (1 | site), neg. binomial", 1, "week")
  )
}

# ---- Temperature: do warmer nights have more sleeping anoles?
# Night temperature is the air temperature at the end of the survey.
# Warm nights are mostly southern nights, so the site-aware models also include
# latitude: the temperature effect is then the effect of a warmer night at a
# given latitude.
# In the site-aware models latitude and temperature enter centred (lat_c =
# latitude - 32 °N, temp_c = temperature - 20 °C; see load-data.R). This only
# helps the fitting algorithm: the slopes are identical.
fit_temperature_models <- function(nights) {
  temp <- dplyr::filter(nights, !is.na(end_temp))
  list(
    data = temp,
    presence_glm = stats::glm(present_num ~ end_temp, family = binomial, data = temp),
    count_poisson = stats::glm(anoles ~ end_temp, family = poisson, data = temp),
    # pooled negative binomial: used only to draw the curve in the figure
    count_nb = MASS::glm.nb(anoles ~ end_temp, data = temp),
    presence_site = lme4::glmer(present_num ~ temp_c + lat_c + (1 | site), family = binomial, data = temp),
    count_nb_site = lme4::glmer.nb(anoles ~ temp_c + lat_c + (1 | site), data = temp)
  )
}

temperature_table <- function(m) {
  dplyr::bind_rows(
    effect_row(m$presence_glm, "end_temp", "Presence ~ temp (Nov model)", 1, "°C"),
    effect_row(m$presence_site, "temp_c", "Presence ~ temp + latitude + (1 | site)", 1, "°C"),
    effect_row(m$count_poisson, "end_temp", "Count ~ temp, Poisson (Nov model)", 1, "°C"),
    effect_row(m$count_nb_site, "temp_c", "Count ~ temp + latitude + (1 | site), neg. binomial", 1, "°C")
  )
}

# ---- Perch height: do anoles sleep lower further north, or on colder nights?
fit_perch_models <- function(anoles) {
  anoles_t <- dplyr::filter(anoles, !is.na(end_temp), night_linkable)
  list(
    data_temp = anoles_t,
    lat_lm = stats::lm(height_cm ~ lat, data = anoles),
    temp_lm = stats::lm(height_cm ~ end_temp, data = anoles_t),
    lat_site = lme4::lmer(height_cm ~ lat_c + (1 | site), data = anoles),
    temp_site = lme4::lmer(height_cm ~ temp_c + (1 | site), data = anoles_t)
  )
}

perch_table <- function(m) {
  dplyr::bind_rows(
    effect_row(m$lat_lm, "lat", "Height ~ latitude (Nov model)", 1, "°N"),
    effect_row(m$lat_site, "lat_c", "Height ~ latitude + (1 | site)", 1, "°N"),
    effect_row(m$temp_lm, "end_temp", "Height ~ temp (Nov model)", 1, "°C"),
    effect_row(m$temp_site, "temp_c", "Height ~ temp + (1 | site)", 1, "°C")
  )
}

# Fitted curve with a 95% confidence band (fixed effects only), computed on
# the link scale and back-transformed, for plotting
fitted_curve <- function(model, newdata) {
  if (inherits(model, "merMod")) {
    X <- stats::model.matrix(stats::delete.response(stats::terms(model)), newdata)
    fit <- as.vector(X %*% lme4::fixef(model))
    se <- sqrt(diag(X %*% as.matrix(stats::vcov(model)) %*% t(X)))
    inv <- stats::family(model)$linkinv
  } else {
    pr <- stats::predict(model, newdata, type = "link", se.fit = TRUE)
    fit <- pr$fit; se <- pr$se.fit
    inv <- if (inherits(model, "glm")) stats::family(model)$linkinv else identity
  }
  # compute all three before adding them: inside mutate(), `fit` would already
  # refer to the back-transformed column
  lo <- inv(fit - 1.96 * se); hi <- inv(fit + 1.96 * se); fit <- inv(fit)
  dplyr::mutate(newdata, fit = fit, lo = lo, hi = hi)
}

# Model table for the pages
show_effects <- function(tbl) {
  tbl |>
    dplyr::transmute(
      # "|" is turned into an HTML code by knitr's table maker; the look-alike
      # character U+2223 prints as is
      Model = gsub("|", "\u2223", model, fixed = TRUE),
      n = n,
      Effect = sprintf("%.2f (%.2f to %.2f)", effect, effect_lo, effect_hi),
      Scale = effect_scale,
      p = sub("<", "&lt;", fmt_p(p), fixed = TRUE)
    ) |>
    knitr::kable(align = "lrrll", escape = FALSE) |>
    kableExtra::kable_styling(bootstrap_options = c("hover", "condensed"), full_width = TRUE)
}
