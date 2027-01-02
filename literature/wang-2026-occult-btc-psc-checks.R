# Independent checks for Wang et al. 2026 (occult biliary tract carcinoma in PSC), doi:10.1016/j.humpath.2026.106341
# Run: Rscript --vanilla literature/wang-2026-occult-btc-psc-checks.R
# Inputs are the published tables plus Figure 3 digitised from the embedded 300-ppi image.
# Site labels A-E are ours. Which case belongs to which site is INFERRED (section 3), not published.
options(width = 150); set.seed(20270102)
say <- function(...) cat("\n##", ..., "\n")
fp  <- function(a, n1, b, n2) fisher.test(matrix(c(a, n1 - a, b, n2 - b), 2))
ci  <- function(x, n) sprintf("%d/%d = %.1f%% (%.1f-%.1f)", x, n, 100 * x / n,
                              100 * binom.test(x, n)$conf.int[1], 100 * binom.test(x, n)$conf.int[2])

say("1. Reported Fisher tests")
tests <- list(
  "occult BTC, multi-site 14/274 v 12/3629 (<0.001)" = c(14, 274, 12, 3629),
  "occult BTC, Utah 3/39 v 0/293 (0.001)"            = c(3, 39, 0, 293),
  "same, denominator 38 (45 - 6 BTC - 1 HCC)"        = c(3, 38, 0, 293),
  "occult HCC 1/45 v 22/384 (0.5)"                   = c(1, 45, 22, 384),
  "occult HCC without known HCC 1/44 v 22/293"       = c(1, 44, 22, 293),
  "male 36/45 v 248/384 (0.045)"                     = c(36, 45, 248, 384),
  "pre-tx BTC 6/45 v 0/384 (<0.001)"                 = c(6, 45, 0, 384),
  "pre-tx HCC 1/45 v 91/384 (<0.001)"                = c(1, 45, 91, 384),
  "bile lakes 2/14 v 4/119 (0.12)"                   = c(2, 14, 4, 119))
for (n in names(tests)) { f <- do.call(fp, as.list(tests[[n]]))
  cat(sprintf("%-52s p = %.4g  OR %.2f (%.2f-%.2f)\n", n, f$p.value, f$estimate, f$conf.int[1], f$conf.int[2])) }
cat("PSC", ci(14, 274), "| controls", sprintf("%.2f%% (%.2f-%.2f)", 100 * 12 / 3629,
    100 * binom.test(12, 3629)$conf.int[1], 100 * binom.test(12, 3629)$conf.int[2]), "\n")
cat("Box volume from Table 3 medians:", 23.1 * 17.5 * 11.5, "mL (reported 4221); mass/volume =", 1911 / 4221, "g/mL\n")

say("2. Table 4 and Table 5 recount")
d <- data.frame(case = 1:14,
  type  = c("LN","pCCA","GA","iCCA","GA","pCCA","pCCA","pSCC","pCCA","iCCA","dCCA","GA","GA+dCCA","dCCA"),
  hilum = c(8, 6, 9, 8, 4, 8, 10, 10, 4, 2, 2, 3, 19, 18),
  mass  = c(0, 0, 0, 1, 1, 0, 1, 0, 1, 0, 0, 1, 1, 0),
  adj   = c(1, 1, 0, 1, 1, 1, 0, 1, 1, 1, 1, NA, 1, 1),
  month = c(20, 28, 197, 12, 168, 68, 57, 24, 19, 30, 62, 12, 24, 36),   # case 12 is "<12"
  dead  = c(1, 0, 0, 1, 1, 1, 0, 1, 1, 1, 0, 1, 1, 0))
cat("deaths", sum(d$dead), "| survived > 60 mo", sum(d$month > 60), "| treated", sum(d$adj, na.rm = TRUE), "| mass", sum(d$mass),
    "| mean hilar sections", round(mean(d$hilum), 2), "range", range(d$hilum), "\n")
library(survival)
print(survfit(Surv(month, dead) ~ 1, d, conf.type = "log-log"))
print(summary(survfit(Surv(month, dead) ~ 1, d, conf.type = "log-log"), times = c(12, 24, 60))[c("time", "n.risk", "surv", "lower", "upper")])
cat("Utah cases 1-3: months", d$month[1:3], "mean", mean(d$month[1:3]) / 12, "y\n")

say("3. Figure 3 digitised (pixels -> values), then matched to cases and denominators")
px <- data.frame(x = c(219.89, 273.92, 380.92, 431.08, 746.02), y = c(658.93, 424, 378, 183, 159.52))
px$sections <- (px$x - 191.5) / 30; px$rate <- (659 - px$y) / 6000
site <- data.frame(site = c("E","C","A","B","D"), cases = c(0, 4, 3, 5, 2), n = c(21, 102, 64, 63, 24))
site$case_ids <- c("-", "9-12", "1-3", "4-8", "13-14")
mem <- c(rep("A", 3), rep("B", 5), rep("C", 4), rep("D", 2)); d$site <- mem
site$table5_mean <- c(NA, tapply(d$hilum, d$site, mean)[c("C","A","B","D")])
print(cbind(site, fig_sections = round(px$sections, 2), fig_rate = round(px$rate, 4), calc_rate = round(site$cases / site$n, 4)))
cat("sum of n:", sum(site$n), " sum of cases:", sum(site$cases), "\n")
cat("other n giving the same rate to +/-0.0003 :\n")
for (i in 2:5) { k <- site$cases[i]; cand <- 5:200; cat(" ", site$site[i], cand[abs(k / cand - px$rate[i]) < 3e-4], "\n") }
cat("Site A mean: figure ~6.33 = 19/3; Table 5 = 23/3. Abstract mean 7.6: with 19,", (19 + 40 + 11 + 37) / 14, "; with 23,", mean(d$hilum), "\n")

say("4. Is there evidence that detection differs between sites, or rises with sections?")
S <- c(1, 2.75, 19 / 3, 8, 18.5); k <- site$cases; n <- site$n
print(cor.test(S, k / n, method = "spearman", exact = TRUE)[c("estimate", "p.value")])
for (i in 1:5) cat(site$site[i], ci(k[i], n[i]), "\n")
cat("Fisher 5 x 2 p =", fisher.test(cbind(k, n - k))$p.value, "\n")
cat("Fisher, excluding zero site, p =", fisher.test(cbind(k, n - k)[-1, ])$p.value, "\n")
trend <- function(x, k, n) { g <- glm(cbind(k, n - k) ~ x, family = binomial); g0 <- update(g, . ~ 1)
  c(OR = unname(exp(coef(g)[2])), exp(suppressMessages(confint(g))[2, ]), LRT_p = anova(g0, g, test = "LRT")[2, 5]) }
# randomisation trend test: site sizes and the 14 cases fixed, cases allocated at random
perm <- function(x, k, n, B = 2e5) { t0 <- sum(x * k)
  mean(vapply(r2dtable(B, n, c(sum(k), sum(n - k))), function(m) sum(x * m[, 1]), 0) >= t0 - 1e-9) }
cat("per extra mean section:", round(trend(S, k, n), 3), "\n"); cat("per doubling:", round(trend(log2(S), k, n), 3), "\n")
cat("one-sided randomisation trend p: linear", perm(S, k, n), " log2", perm(log2(S), k, n), "\n")
cat("Without zero site, per doubling:", round(trend(log2(S[-1]), k[-1], n[-1]), 3), "\n")

say("5. How fragile is rho = 1?")
rho <- function(s, r) suppressWarnings(cor(s, r, method = "spearman"))
for (i in 2:5) { kk <- k; kk[i] <- kk[i] - 1; r1 <- rho(S, kk / n); kk[i] <- kk[i] + 2
  cat("site", site$site[i], ": one case fewer rho =", round(r1, 2), "; one case more rho =", round(rho(S, kk / n), 2), "\n") }
B <- 2e4
same <- replicate(B, rho(S, rbinom(5, n, 14 / 274) / n)); obs <- replicate(B, rho(S, rbinom(5, n, k / n) / n))
cat("If all sites shared a 5.1% rate: P(rho = 1) =", mean(same > 0.999, na.rm = TRUE), " P(rho >= 0.9) =", mean(same >= 0.9 - 1e-9, na.rm = TRUE), "\n")
cat("If Fig 3 rates were the truth: P(rho = 1) on repeat =", mean(obs > 0.999, na.rm = TRUE), " median rho =", median(obs, na.rm = TRUE), "\n")

say("6. The two sensitivity analyses, rebuilt from the inferred site membership")
redo <- function(keep, lab) { q <- d[keep, ]; f <- factor(q$site, c("C","A","B","D")); kk <- c(0, table(f)); ss <- c(1, tapply(q$hilum, f, mean))
  cat(lab, "\n"); print(data.frame(site = site$site, cases = as.vector(kk), n = n, rate = round(as.vector(kk) / n, 4), sections = as.vector(round(ss, 2))))
  cat("rho =", round(rho(ss, kk / n), 2), " Fisher p =", round(fisher.test(cbind(kk, n - kk))$p.value, 2), "\n") }
redo(!(d$mass == 1 | d$type == "LN"), "No gross mass or enlarged node")
redo(d$type != "GA", "Gallbladder-only cancers removed")
say("7. Cancers that hilar sections can find: perihilar only")
kk <- c(0, table(factor(d$site[d$type %in% c("pCCA", "pSCC")], c("C","A","B","D"))))
print(data.frame(site = site$site, perihilar = as.vector(kk), n = n, sections = round(S, 2))); cat("rho =", round(rho(S, kk / n), 2), " exact permutation p =",
  { P <- as.matrix(expand.grid(rep(list(1:5), 5))); P <- P[apply(P, 1, function(z) length(unique(z)) == 5), ]
    r <- apply(P, 1, function(z) rho(S, (kk / n)[z])); round(mean(abs(r) >= abs(rho(S, kk / n)) - 1e-9), 2) }, "\n")
cat("Perihilar without a gross mass:", sum(d$type %in% c("pCCA", "pSCC") & d$mass == 0), "of 14\n")

say("8. Context")
cat("Lewis 2010: extra cancers found by 10 extra cassettes in 70 explants:", ci(0, 70), "\n")
cat("PSC without site A:", ci(11, 210), " v controls without Utah 2006-2023 (approx.) 12/3245: p =", fp(11, 210, 12, 3245)$p.value, "\n")
# PSC v control if controls' detection were lower only because they were sampled less: ratio needed to erase the difference
cat("Risk ratio", (14 / 274) / (12 / 3629), "\n")
# sites needed for a real test: patient-level power for the observed log2 gradient, equal-sized spread of 1..16 sections
b <- coef(glm(cbind(k, n - k) ~ log2(S), family = binomial)); pw <- function(N) mean(replicate(1000, { x <- sample(log2(c(1, 2, 4, 8, 16)), N, TRUE)
  y <- rbinom(N, 1, plogis(b[1] + b[2] * x)); summary(glm(y ~ x, family = binomial))$coefficients[2, 4] < .05 }))
for (N in c(274, 500, 1000, 1500)) cat("patient-level power, N =", N, ":", pw(N), "\n")
