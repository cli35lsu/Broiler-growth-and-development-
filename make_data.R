# SIMULATED broiler study. No real birds: every number comes from this script.
# 240 birds in 20 pens of 12. Each PEN gets one feeding program, so the pen,
# not the bird, is the unit that was assigned to a treatment.
# Run from this folder: Rscript make_data.R
set.seed(42)
pens <- data.frame(pen = 1:20, program = sample(rep(c("Full feed", "Limited early feed"), 10)))
b <- pens[rep(1:20, each = 12), ]
b$bird <- sprintf("B%03d", 1:240)
b$sex <- rep(c("Female", "Male"), 120)
full <- b$program == "Full feed"; male <- b$sex == "Male"

# Body weight (g) each week. Limited birds are held back from day 7 to day 21.
day <- seq(0, 42, 7)
target <- rbind(c(42, 180, 480, 950, 1560, 2250, 2930),
                c(42, 180, 415, 770, 1340, 2030, 2730))
size <- rnorm(20, 0, .015)[b$pen] + rnorm(240, 0, .065) + ifelse(male, .065, -.065)
w <- t(sapply(1:240, function(i) target[2 - full[i], ] * exp(size[i] * c(.4, .6, .8, 1, 1, 1, 1) + rnorm(7, 0, .018))))
long <- data.frame(bird = rep(b$bird, each = 7), pen = rep(b$pen, each = 7), program = rep(b$program, each = 7),
                   sex = rep(b$sex, each = 7), day = rep(day, 240), weight_g = round(c(t(w))))

# Day 42 parts (g), each as a share of body weight with pen and bird variation
bw <- long$weight_g[long$day == 42]
part <- function(pct_full, pct_limited, cv, slope = 0) bw * ifelse(full, pct_full, pct_limited) / 100 *
  exp(rnorm(20, 0, cv / 4)[b$pen] + rnorm(240, 0, cv) + slope * log(bw / mean(bw)))
b$body_g    <- bw
b$breast_g  <- round(part(23.6, 22.3, .07, .15), 1)
b$thigh_g   <- round(part(11.4, 11.6, .07), 1)
b$tibia_g   <- round(part(.74, .79, .08, -.1), 2)
b$femur_g   <- round(part(.50, .53, .08, -.1), 2)
b$heart_g   <- round(part(.44, .47, .10), 2)
b$liver_g   <- round(part(1.85, 1.90, .10), 2)
b$gizzard_g <- round(part(1.00, 1.08, .11), 2)

# Moderate or severe breast conditions become likelier as the breast gets heavier.
# A shared bird effect makes the two conditions tend to occur together.
z <- (b$breast_g - 650) / 90; shared <- rnorm(240, 0, 1.3)
b$white_striping <- rbinom(240, 1, plogis(-.35 + .8 * z + shared))
b$woody_breast   <- rbinom(240, 1, plogis(-1.5 + 1.0 * z + shared))

write.csv(long, "data/weights.csv", row.names = FALSE)
write.csv(b[c("bird", setdiff(names(b), "bird"))], "data/day42.csv", row.names = FALSE)
