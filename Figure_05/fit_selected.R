# DS and ADS abundance across five environments: panels A and D only.
# R >= 4.2. Once, in R: install.packages(c("lme4", "lmerTest"))

if (.Platform$OS.type == "windows" && !interactive()) {
  invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
  invisible(Sys.setlocale("LC_COLLATE", "English_United States.utf8"))
}

script_directory <- function() {
  for (frame in rev(sys.frames())) {
    if (!is.null(frame$ofile) && file.exists(frame$ofile))
      return(dirname(normalizePath(frame$ofile)))
  }
  arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(arg)) return(dirname(normalizePath(sub("^--file=", "", arg[1]))))
  getwd()
}
base_dir <- script_directory()
args <- if (interactive()) character() else commandArgs(TRUE)
if (length(args) > 2L) stop("Usage: Rscript fit_selected.R [input.csv] [output_dir]")
input_file <- if (length(args)) args[1] else file.path(base_dir, "time_scale2.csv")
out_dir <- if (length(args) > 1L) args[2] else file.path(base_dir, "..", "Data")
if (!file.exists(input_file)) stop("Input not found: ", input_file)
if (!requireNamespace("lme4", quietly = TRUE) || !requireNamespace("lmerTest", quietly = TRUE))
  stop('Run install.packages(c("lme4", "lmerTest")) in R first.')
suppressPackageStartupMessages(library(lmerTest))
if (!dir.exists(out_dir) && !dir.create(out_dir, recursive = TRUE))
  stop("Cannot create output directory: ", out_dir)
csv <- function(x, name) {
  write.csv(x, file.path(out_dir, paste0(name, ".csv")),
            row.names = FALSE, na = "NA", fileEncoding = "UTF-8")
}
rowbind <- function(tables) {
  result <- do.call(rbind, tables)
  rownames(result) <- NULL
  result
}

# 1. Validate the source. Missing values are never interpreted as zeros.
raw <- read.csv(input_file, colClasses = "character", fileEncoding = "UTF-8-BOM",
                check.names = FALSE)
cols <- c("Environment", "Time", "DS", "DS_TPM", "ADS", "ADS_TPM", "Sample_ID")
if (!all(cols %in% names(raw))) stop("Missing columns: ", paste(setdiff(cols, names(raw)), collapse = ", "))
r <- as.data.frame(lapply(raw[cols], trimws), stringsAsFactors = FALSE)
if (!nrow(r) || anyNA(r) || any(!nzchar(unlist(r)))) stop("Missing fields in input.")
for (k in c("DS_TPM", "ADS_TPM")) {
  r[[k]] <- as.numeric(r[[k]])
  if (any(!is.finite(r[[k]]) | r[[k]] < 0)) stop("Invalid TPM in ", k)
}
pair_map <- c(CBASS = "Anti_CBASS", Cas = "Anti_CRISPR", Dnd = "Anti_Dnd",
              Gabija = "Anti_Gabija", Pycsar = "Anti_Pycsar", RM = "Anti_RM",
              Retron = "Anti_Retron", Thoeris = "Anti_Thoeris")
if (any(!r$DS %in% names(pair_map)) || any(!r$ADS %in% unname(pair_map)))
  stop("Unexpected system name. Check the input and pair_map.")
env <- c("AS", "sewage", "reservoir", "marine", "spring")
if (!setequal(unique(r$Environment), env)) stop("Expected the five project environments.")

# Month-only records are anchored at the first day of that month.
s <- sub("[ T][0-9]{1,2}:[0-9]{2}.*$", "", r$Time)
s <- gsub("/", "-", s)
s <- sub("^([0-9]{4})([0-9]{2})([0-9]{2})$", "\\1-\\2-\\3", s)
s <- sub("^([0-9]{4})([0-9]{2})$", "\\1-\\2", s)
monthly <- grepl("^[0-9]{4}-[0-9]{1,2}$", s)
s[monthly] <- paste0(s[monthly], "-01")
serial <- grepl("^[0-9]{5}(\\.0+)?$", s)
if (any(serial)) s[serial] <- as.character(as.Date(as.numeric(s[serial]), origin = "1899-12-30"))
if (!all(grepl("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$", s))) stop("Invalid or ambiguous dates.")
r$date <- as.Date(s, format = "%Y-%m-%d")
if (anyNA(r$date)) stop("Invalid calendar date in Time.")
r$precision <- ifelse(monthly, "month", "day")
if (any(tapply(r$precision, r$Environment, function(x) length(unique(x))) > 1))
  stop("Mixed time precision within environment.")

# 2. Average raw TPM before transformation, pooling any replicate observations
# of a system/date/environment. Join on the specified DS-ADS correspondence.
r$mapped <- names(pair_map)[match(r$ADS, pair_map)]
ds <- aggregate(DS_TPM ~ Environment + date + DS, r, mean)
ads <- aggregate(ADS_TPM ~ Environment + date + mapped, r, mean)
names(ds)[3:4] <- c("type", "DS_val")
names(ads)[3:4] <- c("type", "ADS_val")
key <- c("Environment", "date", "type")
d <- merge(ds, ads, by = key, all = TRUE)
if (anyNA(d)) stop("Unmatched environment, date and system keys. Check DS and ADS inputs.")
paste_unique <- function(x) paste(sort(unique(x)), collapse = " / ")
meta <- aggregate(r[c("Sample_ID", "Time", "precision")],
                  by = r[c("Environment", "date")], FUN = paste_unique)
d <- merge(d, meta, by = c("Environment", "date"), all.x = TRUE)
d <- d[order(d$Environment, d$date, d$type), ]
rownames(d) <- NULL
d$ADS <- unname(pair_map[d$type])
d$occasion <- paste(d$Environment, d$date, sep = "_")
elapsed <- function(z) z - min(z)
d$Day <- ave(as.numeric(d$date), d$Environment, FUN = elapsed)

# Retain the original data schema. Day_end, legacy_index, x_mean and x_within
# are auxiliary columns only. None enters the models in this figure.
eom <- d$date
ii <- d$precision == "month"
eom[ii] <- as.Date(format(d$date[ii] + 32, "%Y-%m-01")) - 1
d$Day_end <- ave(as.numeric(eom), d$Environment, FUN = elapsed)
d$legacy_index <- d$Day
if (any(ii)) d$legacy_index[ii] <- ave(as.numeric(format(d$date[ii], "%Y%m")),
                                      d$Environment[ii], FUN = elapsed)
d$log_DS <- log1p(d$DS_val)
d$log_ADS <- log1p(d$ADS_val)
d$x_mean <- ave(d$log_DS, d$Environment, d$type, FUN = mean)
d$x_within <- d$log_DS - d$x_mean
stopifnot(nrow(d) == nrow(ds), nrow(d) == nrow(ads), !anyNA(d), !anyDuplicated(d[key]))
byenv <- rowbind(lapply(env, function(e) {
  a <- d[d$Environment == e, ]
  data.frame(Environment = e, dates = length(unique(a$date)), pairs = length(unique(a$type)),
             rows = nrow(a), first = min(a$date), last = max(a$date), span = max(a$Day),
             precision = a$precision[1], zero_DS = sum(a$DS_val == 0), zero_ADS = sum(a$ADS_val == 0),
             both_zero = sum(a$DS_val == 0 & a$ADS_val == 0),
             both_positive = sum(a$DS_val > 0 & a$ADS_val > 0))
}))

# 3. Random intercepts for environments and for system pairs within environments.
# Day 0 is the first sampling date of each environment. Fit in 100-day units
# for numerical conditioning and return coefficients in units of one day.
fit_case <- function(label, a) {
  message("Fitting ", label)
  a$x <- a$log_DS
  a$y <- a$log_ADS
  a$t100 <- a$Day / 100
  f <- y ~ x * t100 + (1 | Environment) + (1 | Environment:type)
  starts <- list(NULL, c(.4, 0), c(.32, .5), c(.1, 1.2))
  models <- list()
  tries <- list()
  for (opt in c("nloptwrap", "bobyqa")) for (j in seq_along(starts)) {
    notes <- character()
    controls <- if (opt == "bobyqa") list(maxfun = 100000, rhoend = 1e-9) else
      list(xtol_abs = 1e-9, ftol_abs = 1e-10, maxeval = 100000)
    ctrl <- lmerControl(optimizer = opt, optCtrl = controls)
    m <- tryCatch(withCallingHandlers(
      lmerTest::lmer(f, data = a, REML = TRUE, start = starts[[j]], control = ctrl),
      warning = function(w) {
        notes <<- c(notes, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(w) {
        notes <<- c(notes, conditionMessage(w))
        invokeRestart("muffleMessage")
      }), error = function(e) {
        notes <<- c(notes, conditionMessage(e))
        NULL
      })
    k <- length(tries) + 1L
    models[k] <- list(m)
    ok <- !is.null(m)
    tries[[k]] <- data.frame(
      model = label, optimizer = opt, start = if (j == 1) "default" else paste(starts[[j]], collapse = "/"),
      code = if (ok) m@optinfo$conv$opt else -1,
      REML_logLik = if (ok) as.numeric(logLik(m)) else NA_real_,
      slope = if (ok) unname(fixef(m)["x"]) else NA_real_,
      singular = if (ok) isSingular(m) else NA,
      warning = paste(gsub("[\r\n]+", " ", unique(notes)), collapse = " / "))
  }
  # Only compare optimizer solutions for this exact dataset and formula.
  # A zero variance estimate is reported even if the optimizer converged.
  aud <- rowbind(tries)
  good <- which(aud$code == 0 & is.finite(aud$REML_logLik))
  if (!length(good)) stop("No converged fit for ", label, ". ", paste(unique(aud$warning), collapse = " / "))
  best <- good[which.max(aud$REML_logLik[good])]
  aud$selected <- seq_len(nrow(aud)) == best
  m <- models[[best]]
  b <- coef(summary(m, ddf = "Satterthwaite"))
  fac <- ifelse(grepl("t100", rownames(b)), .01, 1)
  est <- b[, 1] * fac
  se <- b[, 2] * fac
  half <- qt(.975, b[, 3]) * se
  fe <- data.frame(model = label, term = gsub("t100", "Day", rownames(b)), estimate = est,
                   SE = se, df = b[, 3], t = b[, 4], p = b[, 5], lo = est - half,
                   hi = est + half, row.names = NULL)
  v <- as.data.frame(VarCorr(m))
  re <- data.frame(model = label, group = v$grp, SD = v$sdcor, variance = v$sdcor^2)
  ix <- match("x", fe$term)
  it <- match("x:Day", fe$term)
  stopifnot(!is.na(ix), !is.na(it), nobs(m) == nrow(a))
  fe$term <- sub("^x", "log_DS", fe$term)
  result <- data.frame(
    model = label, transform = "log1p", time = "Day", structure = "nested", n = nobs(m),
    slope_day0 = fe$estimate[ix], lo = fe$lo[ix], hi = fe$hi[ix], p_day0 = fe$p[ix],
    interaction = fe$estimate[it], interaction_lo = fe$lo[it], interaction_hi = fe$hi[it],
    p_interaction = fe$p[it], singular = isSingular(m), singular_trials = sum(aud$singular, na.rm = TRUE),
    successful_trials = length(good), max_abs_resid_over_sigma = max(abs(resid(m))) / sigma(m),
    optimizer = aud$optimizer[best])
  list(fit = m, summary = result, fe = fe, re = re, audit = aud)
}

# 4. The largest absolute conditional residual is identified in the full fit.
# Each deletion is separate. Environment omissions start from all observations.
fits <- list(log1p_primary = fit_case("log1p_primary", d))
primary <- fits$log1p_primary
idx <- which.max(abs(resid(primary$fit)))
message("Single record omitted in one sensitivity fit only: ",
        paste(d$Environment[idx], d$date[idx], d$type[idx], d$Sample_ID[idx]))
fits$omit_max_residual <- fit_case("omit_max_residual", d[-idx, ])
for (e in env) {
  label <- paste0("omit_", e)
  fits[[label]] <- fit_case(label, d[d$Environment != e, ])
}
comparison <- rowbind(lapply(fits, function(z) z$summary))
audit <- rowbind(lapply(fits, function(z) z$audit))
stopifnot(nrow(comparison) == 7L, nrow(audit) == 56L, sum(audit$selected) == 7L)
csv(byenv, "01_design")
csv(d, "02_model_input")
csv(primary$fe, "03_primary_fixed")
csv(primary$re, "03_primary_random")
csv(comparison, "04_comparison")
csv(audit, "04_optimizer_audit")
message("Singular selected fits: ", sum(comparison$singular), "/", nrow(comparison),
        ". See 03_primary_random.csv and 04_optimizer_audit.csv.")
message("Wrote six tables to ", normalizePath(out_dir))
