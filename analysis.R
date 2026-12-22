# Compares the two feeding programs, and relates white striping to woody breast.
# Run from this folder: Rscript analysis.R
suppressPackageStartupMessages({library(nlme); library(lme4)})
w <- read.csv("data/weights.csv"); d <- read.csv("data/day42.csv")
stopifnot(!anyDuplicated(d$bird), nrow(w) == 7 * nrow(d), !anyNA(d), !anyNA(w),
          all(tapply(d$program, d$pen, function(x) length(unique(x))) == 1),
          all(w$weight_g[w$day == 42] == d$body_g[match(w$bird[w$day == 42], d$bird)]))

# Measures. Ratios are worked out for each bird, then averaged.
d$breast_pct <- 100 * d$breast_g / d$body_g; d$thigh_pct <- 100 * d$thigh_g / d$body_g
d$tibia_pct  <- 100 * d$tibia_g / d$body_g;  d$femur_pct <- 100 * d$femur_g / d$body_g
d$muscle_to_bone <- (d$breast_g + d$thigh_g) / (d$tibia_g + d$femur_g)
for (o in c("heart", "liver", "gizzard")) d[[paste0(o, "_per_100g")]] <- 100 * d[[paste0(o, "_g")]] / d$breast_g
write.csv(d, "results/measures.csv", row.names = FALSE)

# Mixed model: program and sex, with a random effect for pen because the program
# was given to whole pens. Returns each program's mean (averaged over sex) and the difference.
compare <- function(x, y) {
  x$y <- y; x$program <- factor(x$program, c("Limited early feed", "Full feed")); x$male <- (x$sex == "Male") - .5
  m <- lme(y ~ program + male, random = ~ 1 | pen, x, control = lmeControl(opt = "optim"))
  b <- fixef(m); V <- vcov(m); t <- qt(.975, length(unique(x$pen)) - 2)
  L <- rbind(c(1, 0, 0), c(1, 1, 0), c(0, 1, 0)); e <- drop(L %*% b); s <- sqrt(diag(L %*% V %*% t(L)))
  data.frame(what = c("Limited early feed", "Full feed", "Difference"), est = e, lo = e - t * s, hi = e + t * s,
             p = c(NA, NA, 2 * pt(-abs(e[3] / s[3]), length(unique(x$pen)) - 2)))
}
vars <- c("body_g", "breast_g", "thigh_g", "breast_pct", "thigh_pct", "tibia_pct", "femur_pct", "muscle_to_bone",
          "heart_per_100g", "liver_per_100g", "gizzard_per_100g")
r <- do.call(rbind, lapply(vars, function(v) cbind(measure = v, compare(d, d[[v]]))))
r$p_holm <- NA; i <- r$what == "Difference"; r$p_holm[i] <- p.adjust(r$p[i], "holm")
write.csv(r, "results/day42_comparison.csv", row.names = FALSE)

# Body weight each week, and daily gain between weighings
g <- do.call(rbind, lapply(seq(0, 42, 7), function(k) { x <- w[w$day == k, ]
  cbind(kind = "weight", day = k, compare(x, x$weight_g)) }))
a <- do.call(rbind, lapply(seq(7, 42, 7), function(k) { x <- w[w$day == k, ]; y <- w[w$day == k - 7, ]
  stopifnot(all(x$bird == y$bird)); cbind(kind = "daily gain", day = k, compare(x, (x$weight_g - y$weight_g) / 7)) }))
write.csv(rbind(g, a), "results/growth.csv", row.names = FALSE)

# Odds ratios, from logistic models with a random effect for pen
or <- function(outcome, x, label) {
  f <- data.frame(y = d[[outcome]], x = as.numeric(x), pen = d$pen)
  m <- suppressMessages(glmer(y ~ x + (1 | pen), f, family = binomial, nAGQ = 15))
  s <- coef(summary(m))["x", ]
  data.frame(outcome = outcome, factor = label, or = exp(s[1]), lo = exp(s[1] - 1.96 * s[2]), hi = exp(s[1] + 1.96 * s[2]), p = s[4])
}
o <- or("woody_breast", d$white_striping, "White striping present")
for (y in c("white_striping", "woody_breast")) o <- rbind(o,
  or(y, d$program == "Full feed", "Full feed vs limited"), or(y, d$sex == "Male", "Male vs female"),
  or(y, scale(d$breast_g, scale = 50), "Breast 50 g heavier"), or(y, scale(d$body_g, scale = 250), "Body 250 g heavier"),
  or(y, scale(d$breast_pct, scale = 1), "Breast share 1 point higher"))
write.csv(o, "results/odds_ratios.csv", row.names = FALSE)
print(table(WS = d$white_striping, WB = d$woody_breast)); print(aggregate(cbind(white_striping, woody_breast) ~ program, d, mean))
print(r, digits = 3); print(rbind(g, a), digits = 3); print(o, digits = 3)
