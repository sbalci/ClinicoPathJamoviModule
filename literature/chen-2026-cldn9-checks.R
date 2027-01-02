# Independent checks for Chen et al. 2026 (CLDN9 in colon adenocarcinoma), doi:10.3892/ol.2026.16010
# Run: Rscript --vanilla literature/chen-2026-cldn9-checks.R [cache_dir]
# Uses public data only: cBioPortal (coad_tcga_gdc, coadread_tcga, PanCancer Atlas) and GEO GSE39582.
# GSE39582 is a 172 MB download the first time; files are kept in cache_dir.
suppressPackageStartupMessages({library(survival); library(jsonlite); library(timeROC)})
cache <- commandArgs(TRUE)[1]
if (is.na(cache)) cache <- file.path(tempdir(), "cldn9")
dir.create(cache, showWarnings = FALSE, recursive = TRUE)
options(timeout = 900, width = 150)
api <- "https://www.cbioportal.org/api"
say <- function(...) cat("\n##", ..., "\n")
hr <- function(fit, i = 1) {
    s <- summary(fit)
    sprintf("HR %.2f (%.2f-%.2f) p=%.3f  n=%d events=%d", s$conf.int[i, 1], s$conf.int[i, 3],
            s$conf.int[i, 4], s$coefficients[i, 5], s$n, s$nevent)
}
lrp <- function(f, d) { x <- survdiff(f, d); pchisq(x$chisq, length(x$n) - 1, lower.tail = FALSE) }

# ---- 1. Arithmetic on the reported numbers ----------------------------------------------------
say("1. Reported HR / CI / p consistency (p recomputed from the CI)")
rep <- read.csv(text = "what,hr,lo,hi,p
TCGA univariable,1.568,1.058,2.323,0.025
TCGA multivariable,2.941,1.215,7.118,0.017
Fig2E adenocarcinoma,1.52,0.98,2.35,0.062
Fig2E mucinous,1.47,0.56,3.87,0.437
Fig2F no lymphatic invasion,2.46,1.28,4.74,0.007
Fig2F lymphatic invasion,0.98,0.56,1.73,0.948
KM Plotter,1.41,1.15,1.74,0.0012
GSE39582 univariable,1.25,0.83,1.90,0.287
GSE39582 adjusted,1.09,0.72,1.64,0.696")
rep$se <- log(rep$hi / rep$lo) / (2 * qnorm(.975))
rep$p_from_ci <- 2 * pnorm(-abs(log(rep$hr) / rep$se))
rep$min_events <- 4 / rep$se^2   # events implied if the two groups share events equally
print(format(rep, digits = 3))
stopifnot(all(abs(rep$p - rep$p_from_ci) < 0.02))
z <- (log(2.46) - log(.98)) / sqrt(sum(rep$se[5:6]^2))
cat(sprintf("CLDN9 x lymphatic invasion, from the two reported HRs: ratio %.2f, p=%.3f\n", 2.46 / .98, 2 * pnorm(-abs(z))))

say("1b. Table SI chi-square p-values from the published counts")
tab <- list(T = c(52, 155, 31, 42, 168, 29), N = c(154, 51, 34, 130, 57, 52), M = c(181, 26, 168, 40),
            histology = c(183, 54, 220, 16), lymphatic = c(156, 64, 110, 104))
print(signif(vapply(tab, function(v) chisq.test(matrix(v, ncol = 2), correct = FALSE)$p.value, 0), 3))

# ---- 2. TCGA-COAD -----------------------------------------------------------------------------
get_json <- function(file, url, body = NULL) {
    f <- file.path(cache, file)
    if (!file.exists(f)) {
        if (is.null(body)) download.file(url, f, quiet = TRUE)
        else {
            h <- curl::new_handle(postfields = body)
            curl::handle_setheaders(h, "Content-Type" = "application/json")
            curl::curl_download(url, f, handle = h)
        }
    }
    fromJSON(f)
}
clin <- function(study, type = "PATIENT", pre = "clin_") {
    d <- get_json(paste0(pre, study, ".json"), sprintf(
        "%s/studies/%s/clinical-data?clinicalDataType=%s&projection=SUMMARY&pageSize=1000000", api, study, type))
    d <- unique(d[, c("patientId", "clinicalAttributeId", "value")])
    d <- d[!duplicated(d[, 1:2]), ]
    w <- reshape(d, idvar = "patientId", timevar = "clinicalAttributeId", direction = "wide")
    names(w) <- sub("^value\\.", "", names(w)); w
}
tpm <- get_json("tpm.json", paste0(api, "/molecular-profiles/coad_tcga_gdc_mrna_seq_tpm/molecular-data/fetch?projection=SUMMARY"),
                '{"entrezGeneIds":[9080],"sampleListId":"coad_tcga_gdc_all"}')
tpm <- tpm[grepl("-01$", tpm$sampleId), c("patientId", "value")]   # primary tumours only
tpm <- tpm[!duplicated(tpm$patientId), ]
g <- clin("coad_tcga_gdc"); l <- clin("coadread_tcga")
m <- clin("coadread_tcga_pan_can_atlas_2018", "SAMPLE", "samp_")
d <- merge(tpm, g, by = "patientId")
d <- merge(d, l[, c("patientId", "PERINEURAL_INVASION", "HISTOLOGICAL_DIAGNOSIS", "LYMPHOVASCULAR_INVASION_INDICATOR")], all.x = TRUE)
d <- merge(d, m[, c("patientId", "MSI_SCORE_MANTIS")], all.x = TRUE)
d <- within(d, {
    time <- as.numeric(OS_MONTHS); ev <- as.integer(grepl("^1", OS_STATUS)); age <- as.numeric(AGE)
    hi <- as.integer(value > median(value)); lx <- log2(value + 1)
    Tn <- as.integer(sub("^T([1-4]).*", "\\1", ifelse(grepl("^T[1-4]", PATH_T_STAGE), PATH_T_STAGE, NA)))
    T3 <- cut(Tn, c(0, 2, 3, 4), c("T1-2", "T3", "T4"))
    N <- factor(sub("^(N[0-2]).*", "\\1", ifelse(grepl("^N[0-2]", PATH_N_STAGE), PATH_N_STAGE, NA)))
    M <- factor(sub("^(M[01]).*", "\\1", ifelse(grepl("^M[01]", PATH_M_STAGE), PATH_M_STAGE, NA)))
    PNI <- factor(PERINEURAL_INVASION); LVI <- factor(LYMPHOVASCULAR_INVASION_INDICATOR)
    muc <- as.integer(grepl("Mucinous", HISTOLOGICAL_DIAGNOSIS)); muc[is.na(HISTOLOGICAL_DIAGNOSIS)] <- NA
    msi <- as.integer(as.numeric(MSI_SCORE_MANTIS) > 0.4)
    stage <- as.integer(factor(sub("^Stage (IV|I{1,3}).*", "\\1", PATH_STAGE), c("I", "II", "III", "IV")))
})
d <- d[!is.na(d$time) & !is.na(d$OS_STATUS) & d$time > 0, ]
say("2. TCGA-COAD reproduction: n", nrow(d), " deaths", sum(d$ev))
cat("median split, univariable   ", hr(coxph(Surv(time, ev) ~ hi, d)), " log-rank p=", round(lrp(Surv(time, ev) ~ hi, d), 3), "\n")
cat("continuous, per log2 unit   ", hr(coxph(Surv(time, ev) ~ lx, d)), "\n")

say("2b. The published model is a complete-case analysis on perineural invasion")
cc <- d[complete.cases(d[, c("T3", "N", "M", "PNI")]), ]
f_pub <- coxph(Surv(time, ev) ~ hi + T3 + N + M + PNI, cc)
cat("published model (T,N,M,PNI) ", hr(f_pub), " params=", length(coef(f_pub)),
    " events/param=", round(f_pub$nevent / length(coef(f_pub)), 1), "\n")
cat("same patients, unadjusted   ", hr(coxph(Surv(time, ev) ~ hi, cc)), "\n")
tnm <- d[complete.cases(d[, c("T3", "N", "M", "age", "SEX")]), ]
cat("drop PNI: T,N,M             ", hr(coxph(Surv(time, ev) ~ hi + T3 + N + M, tnm)), "\n")
cat("drop PNI: T,N,M,age,sex     ", hr(coxph(Surv(time, ev) ~ hi + T3 + N + M + age + SEX, tnm)), "\n")
cat("same, continuous CLDN9      ", hr(coxph(Surv(time, ev) ~ lx + T3 + N + M + age + SEX, tnm)), "\n")
ms <- tnm[!is.na(tnm$msi) & !is.na(tnm$muc), ]
cat("  + MSI-high, mucinous      ", hr(coxph(Surv(time, ev) ~ hi + T3 + N + M + age + SEX + msi + muc, ms)), "\n")
cat("PH test, T,N,M,age,sex model: CLDN9 p=", round(cox.zph(coxph(Surv(time, ev) ~ hi + T3 + N + M + age + SEX, tnm))$table["hi", "p"], 3), "\n")

say("2c. Is the published AUC (0.582/0.591/0.537) the nomogram or CLDN9 alone?")
auc <- function(x, dd) round(timeROC(dd$time, dd$ev, x, cause = 1, times = c(12, 36, 60), iid = FALSE)$AUC, 3)
cat("CLDN9 alone, whole cohort   ", auc(d$value, d), "\n")
cat("T+N+M without CLDN9         ", auc(predict(coxph(Surv(time, ev) ~ T3 + N + M, tnm)), tnm), "\n")
cat("T+N+M+CLDN9                 ", auc(predict(coxph(Surv(time, ev) ~ T3 + N + M + hi, tnm)), tnm), "\n")
cat("published predictors, cc    ", auc(predict(f_pub), cc), "\n")
cat("C-index T+N+M vs +CLDN9     ", round(concordance(coxph(Surv(time, ev) ~ T3 + N + M, tnm))$concordance, 3),
    round(concordance(coxph(Surv(time, ev) ~ T3 + N + M + hi, tnm))$concordance, 3), "\n")

say("2d. Lymphatic invasion and histology subgroups; association with stage among tumours")
for (v in levels(d$LVI)) cat("LVI", v, hr(coxph(Surv(time, ev) ~ hi, d[which(d$LVI == v), ])), "\n")
cat("LVI x CLDN9 interaction p=", round(summary(coxph(Surv(time, ev) ~ hi * LVI, d))$coefficients[3, 5], 3), "\n")
for (v in c("stage", "Tn")) { k <- suppressWarnings(cor.test(d$value, d[[v]], method = "spearman")); cat("Spearman CLDN9 vs", v, round(k$estimate, 3), "p=", signif(k$p.value, 2), "\n") }
cat("M1 vs M0 Wilcoxon p=", signif(wilcox.test(value ~ M, d)$p.value, 2), "; N trend rho=",
    round(cor(d$value, as.integer(d$N), method = "spearman", use = "complete"), 3), "\n")
cat("MSI-high vs not, median TPM: ", round(tapply(d$value, d$msi, median), 2), " p=", signif(wilcox.test(value ~ msi, d)$p.value, 2), "\n")

# ---- 3. GSE39582 ------------------------------------------------------------------------------
f <- file.path(cache, "gse39582.gz")
if (!file.exists(f)) download.file("https://ftp.ncbi.nlm.nih.gov/geo/series/GSE39nnn/GSE39582/matrix/GSE39582_series_matrix.txt.gz", f, mode = "wb")
con <- gzfile(f, "r"); keep <- character()
while (length(x <- readLines(con, 5000))) keep <- c(keep, grep('^!Sample_characteristics|^"214635_at"', x, value = TRUE))
close(con)
sp <- lapply(strsplit(keep, "\t"), function(v) gsub('"', "", v[-1]))
pick <- function(k) { i <- which(vapply(sp, function(v) any(startsWith(v, k)), NA)); sub(".*: ", "", sp[[i[1]]]) }
num <- function(v) suppressWarnings(as.numeric(v))
e <- data.frame(x = num(sp[[length(sp)]]), time = num(pick("os.delay")), ev = num(pick("os.event")),
                age = num(pick("age.at")), sex = pick("Sex"), stage = pick("tnm.stage"))
e <- e[complete.cases(e[, c("x", "time", "ev")]) & e$time > 0, ]
e$stage[e$stage %in% c("N/A", "0")] <- NA
e$hi <- as.integer(e$x > median(e$x))
say("3. GSE39582: n", nrow(e), " deaths", sum(e$ev))
cat("median split                ", hr(coxph(Surv(time, ev) ~ hi, e)), " log-rank p=", round(lrp(Surv(time, ev) ~ hi, e), 3), "\n")
cat("continuous, per unit        ", hr(coxph(Surv(time, ev) ~ x, e)), "\n")
cat("continuous + age, sex, stage", hr(coxph(Surv(time, ev) ~ x + age + sex + stage, e)), "\n")
cat("median + age, sex, stage    ", hr(coxph(Surv(time, ev) ~ hi + age + sex + stage, e)), "\n")

say("3b. Best-cutoff search (the KM Plotter / MethSurv style) under the null, GSE39582 survival times")
set.seed(20270102)
best <- function(marker, dd) {   # write the permuted marker INTO the data: a formula finds dd$x before a local x
    min(vapply(quantile(marker, seq(.25, .75, .05)), function(k) {
        dd$g <- marker > k
        lrp(Surv(time, ev) ~ g, dd)
    }, 0))
}
nul <- replicate(500, best(sample(e$x), e))
stopifnot(length(unique(nul)) > 100)   # the null must vary, otherwise the permutation did nothing
cat("best p on the real marker", signif(best(e$x, e), 3), "; permutation-corrected p",
    round(mean(nul <= best(e$x, e)), 3), "; false-positive rate of 'best p < 0.05' under the null", mean(nul < .05), "\n")

# ---- 4. Correlations and single-gene enrichment -------------------------------------------------
say("4. 'r2' values in the text are Spearman rho: variance explained")
r <- c(Th2 = -.309, Thelper = -.226, Tcells = -.167, macrophage = -.141, Tcm = -.142, NK = .205, TIGIT = -.303, TNFRSF25 = .345, PVR = .243)
print(round(rbind(rho = r, rho_squared = r^2), 3))
tt <- function(r, n) 2 * pt(-abs(r) * sqrt((n - 2) / (1 - r^2)), n - 2)
cat("p at n=459 for TIGIT, TNFRSF25, PVR:", signif(tt(r[7:9], 459), 3), " (reported 4.39e-11, 4.11e-14, 1.58e-7)\n")
say("4b. Enrichment of a ONE-gene query: p equals set size / background, whatever the biology")
K <- 2000; B <- 20000
stopifnot(isTRUE(all.equal(phyper(0, K, B - K, 1, lower.tail = FALSE), K / B)))
cat("p =", K / B, "for a 2000-gene set; the odds ratio is infinite, so the reported ORs of 1.6-1.7 need a gene list\n")
cat("\nAll checks completed.\n")
