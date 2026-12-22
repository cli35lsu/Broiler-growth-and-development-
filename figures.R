# Draws the seven figures from results/. Run from this folder, after analysis.R (macOS).
suppressPackageStartupMessages({library(ggplot2); library(dplyr); library(patchwork)})
d <- read.csv("results/measures.csv"); r <- read.csv("results/day42_comparison.csv")
g <- read.csv("results/growth.csv"); o <- read.csv("results/odds_ratios.csv")
ink <- "#06222e"; ice <- "#dff1f7"; pink <- "#ff2e7e"; mid <- "#4f7583"; grid <- "#c3dde6"; soft <- "#2b4a57"
cols <- c("Full feed" = pink, "Limited early feed" = mid); programs <- names(cols)
th <- theme_minimal(base_size = 19, base_family = "Helvetica") + theme(
  plot.background = element_rect(fill = ice, colour = NA), text = element_text(colour = ink),
  axis.text = element_text(colour = ink), panel.grid.minor = element_blank(),
  panel.grid.major = element_line(colour = grid, linewidth = .4), strip.clip = "off",
  plot.title = element_text(face = "bold", size = 31, lineheight = 1.05, margin = margin(b = 8)),
  plot.subtitle = element_text(size = 18, colour = soft, lineheight = 1.2, margin = margin(b = 22)),
  plot.caption = element_text(size = 14, colour = soft, hjust = 0, lineheight = 1.25, margin = margin(t = 20)),
  plot.title.position = "plot", plot.caption.position = "plot",
  strip.text = element_text(face = "bold", hjust = 0, size = 19, colour = ink), plot.margin = margin(44, 52, 34, 44))
note <- "SIMULATED data: 240 birds in 20 pens. Sample project, not results from real chickens."
save <- function(p, f) ggsave(file.path("../../images", f), p, width = 12.8, height = 9.6, dpi = 125, type = "quartz")
get <- function(m, w, col = "est") r[[col]][r$measure == m & r$what == w]
# "+87 g (60 to 114)" for the difference between programs
diff_text <- function(m, digits, unit = "") { f <- function(x) formatC(x, format = "f", digits = digits)
  e <- get(m, "Difference"); sprintf("%s%s%s\n(95%% CI %s to %s)", ifelse(e > 0, "+", ""), f(e), unit, f(get(m, "Difference", "lo")), f(get(m, "Difference", "hi"))) }

# One panel per measure: every bird, with each program's mean and 95% interval
panels <- function(ms, digits, units, title, subtitle, ylab, file) {
  long <- do.call(rbind, lapply(names(ms), function(m) data.frame(m = ms[[m]], program = d$program, y = d[[m]])))
  long$m <- factor(long$m, unlist(ms)); long$program <- factor(long$program, rev(programs))
  s <- r |> filter(measure %in% names(ms), what != "Difference") |>
    mutate(m = factor(unlist(ms)[measure], unlist(ms)), program = factor(what, rev(programs)),
           lab = sprintf("%.*f", as.integer(digits[match(measure, names(ms))]), est))
  dif <- data.frame(m = factor(unlist(ms), unlist(ms)),
    lab = mapply(function(m, k, u) diff_text(m, k, u), names(ms), digits, units))
  save(ggplot(long, aes(program, y)) +
    geom_point(aes(colour = program), position = position_jitter(width = .15, height = 0, seed = 1), alpha = .35, size = 2.2) +
    geom_pointrange(data = s, aes(y = est, ymin = lo, ymax = hi), position = position_nudge(x = .26), size = .9, linewidth = 1.2, colour = ink) +
    geom_text(data = s, aes(y = est, label = lab), position = position_nudge(x = .37), hjust = 0, size = 5.6, fontface = "bold", colour = ink) +
    geom_text(data = dif, aes(x = -Inf, y = Inf, label = lab), hjust = 0, vjust = -.25, size = 5.2, lineheight = 1.1, colour = ink) +
    facet_wrap(~m, scales = "free_y") + scale_colour_manual(values = cols, guide = "none") +
    scale_x_discrete(labels = c("Limited\nearly feed", "Full\nfeed"), expand = expansion(add = c(.5, .85))) +
    scale_y_continuous(expand = expansion(.04)) + coord_cartesian(clip = "off") + th +
    theme(panel.spacing = unit(26, "pt"), panel.grid.major.x = element_blank(), strip.text = element_text(margin = margin(4, 0, 52, 0))) +
    labs(title = title, subtitle = subtitle, x = NULL, y = ylab,
      caption = paste0("Under each heading: full feed minus limited feed, from a mixed model with pen and sex. Black: mean and 95% interval.\n", note)), file)
}

# 1. Body weight and daily gain ----------------------------------------------
gg <- g |> filter(what != "Difference") |> mutate(what = factor(what, programs))
dl <- function(k) g$est[g$kind == "daily gain" & g$day == k & g$what == "Difference"]
shade <- annotate("rect", xmin = 7, xmax = 21, ymin = -Inf, ymax = Inf, fill = "white", alpha = .5)
inner <- theme(plot.margin = margin(0, 6, 0, 0), plot.title = element_text(size = 19), axis.title.y = element_blank())
p1 <- ggplot(filter(gg, kind == "weight"), aes(day, est, colour = what)) + shade + geom_line(linewidth = 1.3) + geom_point(size = 3) +
  annotate("text", 14, 2750, label = "Feed limited", size = 5.4, colour = ink) +
  geom_text(data = filter(gg, kind == "weight", day == 42), aes(label = paste0(what, "\n", format(round(est), big.mark = ","), " g"),
    y = est + ifelse(what == "Full feed", 130, -170)), hjust = 0, nudge_x = 1, size = 5.3, lineheight = 1, fontface = "bold", colour = ink) +
  scale_colour_manual(values = cols, guide = "none") + scale_x_continuous(breaks = seq(0, 42, 7), limits = c(0, 62), expand = c(0, 0)) +
  scale_y_continuous(labels = scales::comma, limits = c(0, 3250), expand = c(0, 0)) + coord_cartesian(clip = "off") + th + inner + labs(title = "Body weight (g)", x = "Day")
p2 <- ggplot(filter(gg, kind == "daily gain"), aes(day - 3.5, est, colour = what)) + shade + geom_line(linewidth = 1.3) +
  geom_pointrange(aes(ymin = lo, ymax = hi), size = .6, linewidth = 1) + scale_colour_manual(values = cols, guide = "none") +
  annotate("text", 14, 112, label = "Feed limited", size = 5.4, colour = ink) +
  scale_x_continuous(breaks = seq(0, 42, 7), limits = c(0, 43), expand = c(0, 0)) + scale_y_continuous(limits = c(0, 120), expand = c(0, 0)) +
  th + inner + labs(title = "Weight gained per day (g)", x = "Day")
save(p1 + p2 + plot_layout(widths = c(1.45, 1)) + plot_annotation(
  title = "Limiting early feed slowed growth,\nand birds caught up only partly",
  subtitle = sprintf("In week 3, full-fed birds gained %.0f g a day more. By week 5 the two groups gained at the same rate,\nbut full-fed birds were still %.0f g heavier at day 42.", dl(21), get("body_g", "Difference")),
  caption = paste0("Means from mixed models with pen and sex. Bars on the right show 95% intervals.\n", note), theme = th), "17-body-weight-gain.png")

# 2 to 5. Muscle, muscle share, bone, organs ---------------------------------
panels(list(breast_g = "Breast muscle (g)", thigh_g = "Thigh muscle (g)"), c(0, 0), c(" g", " g"),
  "Full-fed birds had heavier muscles,\nespecially the breast", sprintf("Muscle weight at day 42. Breast was %.0f%% heavier and thigh %.0f%% heavier with full feed.",
    100 * get("breast_g", "Difference") / get("breast_g", "Limited early feed"), 100 * get("thigh_g", "Difference") / get("thigh_g", "Limited early feed")),
  NULL, "17b-muscle-weight.png")
panels(list(breast_pct = "Breast (% of body weight)", thigh_pct = "Thigh (% of body weight)"), c(1, 1), c(" points", " points"),
  "Breast took a larger share of the body\nwith full feed. Thigh did not", "Muscle weight as a percentage of body weight at day 42. Each dot is one bird.", NULL, "17c-muscle-to-body.png")
panels(list(tibia_pct = "Tibia (% of body)", femur_pct = "Femur (% of body)", muscle_to_bone = "Muscle per g of bone (g)"), c(2, 2, 1), c("", "", " g"),
  "Full-fed birds carried more muscle\non relatively lighter leg bones", "Day 42. Left and middle: bone as a percentage of body weight. Right: breast plus thigh muscle\nfor each gram of tibia plus femur.", NULL, "17d-bone-ratio.png")
panels(list(heart_per_100g = "Heart", liver_per_100g = "Liver", gizzard_per_100g = "Gizzard"), c(2, 2, 2), rep(" g", 3),
  "Organs were smaller relative to\nbreast muscle with full feed", "Grams of organ for every 100 g of breast muscle at day 42. Each panel has its own scale.", "g per 100 g of breast muscle", "17e-organ-to-muscle.png")

# 6. White striping and woody breast together --------------------------------
t2 <- d |> group_by(ws = white_striping) |> summarise(n = n(), wb = sum(woody_breast)) |> mutate(pct = 100 * wb / n,
  lab = ifelse(ws == 1, "White striping", "No white striping"))
a <- o[o$factor == "White striping present", ]
dots <- do.call(rbind, lapply(1:2, function(i) { n <- t2$n[i]; k <- seq_len(n) - 1
  data.frame(lab = t2$lab[i], x = k %/% 10, y = k %% 10, wb = seq_len(n) <= t2$wb[i]) }))
dots$lab <- factor(dots$lab, rev(t2$lab))
hd <- t2 |> mutate(lab = factor(lab, levels(dots$lab)), txt = sprintf("%.0f%% had woody breast", pct), sub = sprintf("%d of %d birds", wb, n))
save(ggplot(dots, aes(x, -y)) + geom_point(aes(colour = wb), size = 7.4) +
  geom_text(data = hd, aes(-.45, 2.5, label = txt), hjust = 0, size = 8.4, fontface = "bold", colour = ink) +
  geom_text(data = hd, aes(-.45, 1.3, label = sub), hjust = 0, size = 6, colour = ink) +
  facet_grid(~lab, scales = "free_x", space = "free_x") + scale_colour_manual(values = c(`TRUE` = pink, `FALSE` = "#9fc3d0"), guide = "none") +
  scale_x_continuous(expand = expansion(add = c(.6, 2.6))) + scale_y_continuous(limits = c(-9.6, 3.1), expand = c(0, 0)) + th +
  theme(axis.text = element_blank(), panel.grid.major = element_blank(), panel.spacing = unit(10, "pt")) +
  labs(title = "Woody breast was more common\nin birds with white striping",
    subtitle = sprintf("Odds ratio %.1f (95%% CI %.1f to %.1f). Each dot is one bird. Pink: moderate or severe woody breast.", a$or, a$lo, a$hi),
    x = NULL, y = NULL, caption = paste0("Odds ratio from a logistic model that allows for birds sharing a pen. It shows a link, not a cause.\n", note)), "17f-white-striping-woody-breast.png")

# 7. What goes with each condition -------------------------------------------
f <- o[o$factor != "White striping present", ]
f$factor <- factor(f$factor, rev(unique(f$factor)))
f$outcome <- factor(ifelse(f$outcome == "white_striping", "White striping", "Woody breast"), c("White striping", "Woody breast"))
save(ggplot(f, aes(or, factor)) + geom_vline(xintercept = 1, colour = ink, linewidth = .7, linetype = 2) +
  geom_pointrange(aes(xmin = lo, xmax = hi), colour = pink, size = 1.1, linewidth = 1.4) +
  geom_text(aes(x = lo, label = sprintf("%.2f (%.2f to %.2f)", or, lo, hi)), hjust = 0, vjust = -1.15, size = 5.2, colour = ink) +
  facet_wrap(~outcome) + scale_x_log10(breaks = c(1, 2, 4), limits = c(.75, 7)) + th +
  theme(panel.spacing = unit(26, "pt"), panel.grid.major.y = element_blank()) +
  labs(title = "Heavier birds and heavier breasts\nhad higher odds of both conditions",
    subtitle = "Odds ratio with 95% interval. Right of the dashed line means higher odds.",
    x = "Odds ratio (log scale)", y = NULL,
    caption = paste0("Each factor was tested in its own logistic model with pen. The factors overlap, so don't multiply or add them.\n", note)), "17g-odds-ratios.png")
