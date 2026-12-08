# =============================================================================
# #TidyTuesday 2026-11-17 · Cholesterol in US Adults, 1999-2018
# Q: How did Americans' cholesterol change in 20 years, and who changed most?
#   Part A - "America's 20-year lab report": what changed
#   Part B - "Out of every 100 adults": who changed most
# Arun Koundinya
# =============================================================================
# =============================================================================
# #TidyTuesday 2026-11-17 · Part A as a gt table
# "America's 20-year cholesterol lab report"
# Arun Koundinya
#
# Needs: gt, dplyr, tidyr, purrr, ggplot2, readr
#        webshot2 (only for the PNG export; the HTML needs nothing extra)
# =============================================================================

# Did along with CoPilot & Claude.

library(dplyr)
library(tidyr)
library(purrr)
library(ggplot2)
library(gt)
library(survey)

chol <- readr::read_csv(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-11-17/cholesterol_mortality.csv",
  show_col_types = FALSE
)


font_txt <- "Inter"
font_num <- "DejaVu Sans Mono"
paper    <- "#fbf9f4"
ink      <- "#1d1d1b"
ink_2    <- "#6b6a66"
rule     <- "#d9d5cb"
accent   <- "#f47230"

cycles <- sort(unique(chol$cycle))

w_mean   <- function(x, w) sum(x * w, na.rm = TRUE) / sum(w[!is.na(x)])
w_median <- function(x, w) {
  ok <- !is.na(x); x <- x[ok]; w <- w[ok]
  o <- order(x); x <- x[o]; w <- cumsum(w[o]) / sum(w)
  x[which(w >= 0.5)[1]]
}

# -----------------------------------------------------------------------------
# 1. Numbers: one survey cycle at a time, each cycle's own weights
#    LDL and triglycerides come from the fasting half of the sample; the dataset
#    has no fasting weights, so those two use the exam weight (close estimate).
# -----------------------------------------------------------------------------
by_cycle <- chol |>
  group_by(cycle) |>
  summarise(total_chol    = w_mean(total_chol, survey_weight),
            ldl           = w_mean(ldl, survey_weight),
            hdl           = w_mean(hdl, survey_weight),
            triglycerides = w_median(triglycerides, survey_weight),
            .groups = "drop") |>
  pivot_longer(-cycle, names_to = "key", values_to = "value") |>
  group_by(key) |>
  mutate(i = match(cycle, cycles), pct = (value / first(value) - 1) * 100) |>
  ungroup()

tests <- tribble(
  ~key,            ~test,                        ~unit,             ~desirable,   ~want,
  "total_chol",    "Total cholesterol",          "mean, mg/dL",     "under 200",  "lower",
  "ldl",           "LDL (“bad”)",      "mean, mg/dL",     "under 100",  "lower",
  "hdl",           "HDL (“good”)",     "mean, mg/dL",     "40 or more", "higher",
  "triglycerides", "Triglycerides",              "median, mg/dL",   "under 150",  "lower"
)

# -----------------------------------------------------------------------------
# 2. Trend lines: one small ggplot per test, ALL on the same % scale,
#    so a steeper line really means a bigger change
# -----------------------------------------------------------------------------
y_lim <- range(by_cycle$pct) + c(-3, 3)

spark <- function(k) {
  d <- filter(by_cycle, key == k)
  ggplot(d, aes(i, pct)) +
    geom_hline(yintercept = 0, colour = rule, linewidth = 1.2) +
    geom_line(colour = ink, linewidth = 1.6) +
    geom_point(data = slice(d, 1),      colour = ink,    size = 3.5) +
    geom_point(data = slice(d, n()),    colour = accent, size = 6) +
    scale_y_continuous(limits = y_lim) +
    scale_x_continuous(expand = expansion(mult = 0.04)) +
    theme_void() +
    theme(plot.background  = element_rect(fill = paper, colour = NA),
          panel.background = element_rect(fill = paper, colour = NA))
}

# -----------------------------------------------------------------------------
# 3. The table data, one row per test
# -----------------------------------------------------------------------------
ends <- by_cycle |>
  group_by(key) |>
  summarise(start = first(value), end = last(value), pct = last(pct), .groups = "drop")

tbl_data <- tests |>
  left_join(ends, by = "key") |>                        # rows stay in the order of `tests`
  mutate(improved = (want == "lower" & pct < 0) | (want == "higher" & pct > 0),
         change   = paste0(if_else(pct < 0, "▼ ", "▲ "), round(abs(pct)), "%"),
         flag     = if_else(improved, paste0("✓ ", want, " is better"), ""),
         trend    = key,                                # placeholder; swapped for a picture
         plot     = map(key, spark))

tg_drop <- round(abs(tbl_data$pct[tbl_data$key == "triglycerides"]))

# -----------------------------------------------------------------------------
# 4. The gt table
# -----------------------------------------------------------------------------
mono <- list(google_font("IBM Plex Mono"), default_fonts())
sans <- list(google_font("Inter"), default_fonts())

lab_report <- tbl_data |>
  select(test, unit, desirable, start, trend, end, change, flag) |>
  gt() |>
  
  # header -------------------------------------------------------------------
tab_header(
  title = "America’s 20-year cholesterol lab report",
  subtitle = html(paste0(
    "Every number moved the healthy way. The biggest mover was triglycerides, down ", tg_drop,
    "%; HDL, the “good” one, is the only number that rose.<br>",
    "Survey-weighted figures for each NHANES cycle. Trend lines share one scale, ",
    "so a steeper line means a bigger change.<br><br>",
    "<span style='font-family:\"IBM Plex Mono\",monospace;font-size:12px;letter-spacing:0.02em;'>",
    "PATIENT: U.S. adults, 18+ &nbsp;&nbsp;&nbsp; SPECIMEN: blood, 10 national surveys ",
    "&nbsp;&nbsp;&nbsp; n = 52,678</span>"))
) |>
  
  # test name in bold with its unit underneath, then drop the unit column ------
text_transform(
  locations = cells_body(columns = test),
  fn = function(x) {
    paste0("<div style='font-weight:700;font-size:17px;'>", x, "</div>",
           "<div style='font-size:11px;color:", ink_2, ";'>", tbl_data$unit, "</div>")
  }
) |>
  cols_hide(unit) |>
  
  # trend pictures ------------------------------------------------------------
text_transform(
  locations = cells_body(columns = trend),
  fn = function(x) map_chr(tbl_data$plot, ggplot_image, height = px(42), aspect_ratio = 5)
) |>
  
  # column labels, alignment, widths -----------------------------------------
cols_label(test = "TEST", desirable = "DESIRABLE", start = "1999–00",
           trend = "TREND, 10 SURVEYS", end = "2017–18", change = "CHANGE", flag = "") |>
  fmt_number(columns = c(start, end), decimals = 0) |>
  cols_align("left",   columns = c(test, desirable, trend, flag)) |>
  cols_align("right",  columns = c(start, end, change)) |>
  cols_width(test ~ px(230), desirable ~ px(120), start ~ px(90), trend ~ px(230),
             end ~ px(90), change ~ px(100), flag ~ px(190)) |>
  
  # cell styles ---------------------------------------------------------------
tab_style(style = cell_text(color = ink_2, size = px(15)),
          locations = cells_body(columns = c(desirable, start))) |>
  tab_style(style = cell_text(color = ink, weight = "bold", size = px(17)),
            locations = cells_body(columns = end)) |>
  tab_style(style = cell_text(color = accent, weight = "bold", size = px(17)),
            locations = cells_body(columns = change)) |>
  tab_style(style = cell_text(color = ink_2, size = px(13)),
            locations = cells_body(columns = flag)) |>
  tab_style(style = cell_text(font = sans, weight = "bold", size = px(30), color = ink),
            locations = cells_title("title")) |>
  tab_style(style = cell_text(font = sans, size = px(15), color = ink_2),
            locations = cells_title("subtitle")) |>
  tab_style(style = cell_text(font = sans, size = px(11), color = ink_2),
            locations = cells_source_notes()) |>
  
  # footer ---------------------------------------------------------------------
tab_source_note(paste0(
  "LDL and triglycerides come from the fasting half of the sample, using exam weights (close estimates). ",
  "Desirable ranges are the usual lab-report cut-offs.")) |>
  tab_source_note(
    "Data: NHANES 1999–2018 via #TidyTuesday 2026-11-17, curated by Tony Galvan · Graphic: Arun Koundinya") |>
  
  # the lab-report look --------------------------------------------------------
opt_table_font(font = mono) |>
  tab_options(
    table.background.color            = paper,
    table.font.color                  = ink,
    heading.align                     = "left",
    heading.padding                   = px(6),
    heading.border.bottom.color       = paper,
    table.border.top.color            = paper,
    column_labels.font.weight         = "bold",
    column_labels.font.size           = px(12),
    column_labels.border.top.color    = ink,
    column_labels.border.top.width    = px(3),
    column_labels.border.bottom.color = ink,
    column_labels.border.bottom.width = px(1.5),
    table_body.hlines.color           = rule,
    table_body.hlines.style           = "dotted",
    table_body.border.bottom.color    = ink,
    table_body.border.bottom.width    = px(3),
    table.border.bottom.color         = paper,
    data_row.padding                  = px(14),
    source_notes.padding              = px(3)
  )

lab_report

# HTML for the Quarto / GitHub Pages post (stays sharp, text stays selectable)
gtsave(lab_report, "partA_lab_report_gt.html")

# PNG for the TidyTuesday post (needs webshot2, which drives a headless Chrome)
gtsave(lab_report, "partA_lab_report_gt.png", expand = 30, zoom = 2, vwidth = 1500)   # wide enough for the whole table

# =============================================================================
# PART B · Out of every 100 adults: who has high total cholesterol (240+)?
# Pools two cycles at each end for steadier numbers: 1999-2002 vs 2015-2018.
# Each group gets a 10 x 10 grid:
#   filled dot  = still high in 2015-18
#   hollow ring = was high in 1999-02, the drop since then
#   small dot   = not high
# =============================================================================
early <- c("1999-2000", "2001-2002")
late  <- c("2015-2016", "2017-2018")

b_dat <- chol |>
  filter(cycle %in% c(early, late), !is.na(total_chol)) |>
  mutate(era   = if_else(cycle %in% early, "then", "now"),
         age_g = cut(age, c(17, 39, 59, Inf), labels = c("Ages 18–39", "Ages 40–59", "Ages 60+")),
         sex   = recode(sex, Female = "Women", Male = "Men"),
         high  = as.numeric(total_chol >= 240),
         wt    = survey_weight / 2)                   # two cycles pooled per era

des <- svydesign(ids = ~psu, strata = ~strata, weights = ~wt, nest = TRUE, data = b_dat)

shares <- svyby(~high, ~sex + age_g + era, des, svymean) |>
  as_tibble() |>
  select(sex, age_g, era, p = high, se) |>
  pivot_wider(names_from = era, values_from = c(p, se)) |>
  mutate(then = round(100 * p_then), now = round(100 * p_now),
         drop_pts = 100 * (p_then - p_now),
         drop_lo  = drop_pts - 1.96 * 100 * sqrt(se_then^2 + se_now^2),
         drop_hi  = drop_pts + 1.96 * 100 * sqrt(se_then^2 + se_now^2),
         sex = factor(sex, c("Women", "Men")))

# national figures for the subtitle
nat <- svyby(~high, ~era, des, svymean) |> as_tibble()
nat_then <- round(100 * nat$high[nat$era == "then"])
nat_now  <- round(100 * nat$high[nat$era == "now"])

grid <- shares |>
  crossing(cell = 1:100) |>
  mutate(col = (cell - 1) %% 10, row = 9 - (cell - 1) %/% 10,
         status = case_when(cell <= now  ~ "still",
                            cell <= then ~ "dropped",
                            TRUE         ~ "never"))

panel_lab <- shares |>
  mutate(lab = paste0(then, " → ", now, " in 100"))

# call out the group that barely moved (smallest drop among 40+), from the data
laggard <- shares |>
  filter(age_g != "Ages 18–39") |>
  slice_min(drop_pts, n = 1)

p_b <- ggplot(grid, aes(col, row)) +
  geom_point(data = filter(grid, status == "never"),   colour = rule,   size = 1.6) +
  geom_point(data = filter(grid, status == "dropped"), colour = accent, size = 3.4,
             shape = 21, stroke = 0.9, fill = paper) +
  geom_point(data = filter(grid, status == "still"),   colour = accent, size = 3.6) +
  geom_text(data = panel_lab, aes(x = 4.5, y = 10.6, label = lab),
            family = font_num, fontface = "bold", size = 4.2, colour = ink, inherit.aes = FALSE) +
  geom_rect(data = laggard, aes(xmin = -0.8, xmax = 9.8, ymin = -0.8, ymax = 11.4),
            fill = NA, colour = ink, linewidth = 0.5, linetype = "22", inherit.aes = FALSE) +
  facet_grid(sex ~ age_g, switch = "y") +
  coord_equal(clip = "off") +
  labs(
    title    = "High cholesterol fell for most Americans, but barely for women in midlife",
    subtitle = paste0(
      "Out of every 100 adults, how many had high total cholesterol (240+ mg/dL)? ",
      "Nationally it fell from ", nat_then, " to ", nat_now, ".\n",
      "Filled dot: still high in 2015–18.   Hollow ring: high in 1999–2002 but no longer — the improvement.\n",
      "Adults 60+ improved most. ", laggard$sex, " ", tolower(sub("Ages ", "aged ", laggard$age_g)),
      " (dashed box) barely moved, a change small enough to be chance, in the years when menopause raises cholesterol."),
    caption = paste0(
      "Survey-weighted shares; two survey cycles pooled at each end. ",
      "Same age groups compared, not the same people.\n",
      "Data: NHANES 1999–2018 via #TidyTuesday 2026-11-17, curated by Tony Galvan  ·  Graphic: Arun Koundinya")
  ) +
  theme_void(base_family = font_txt) +
  theme(plot.background  = element_rect(fill = paper, colour = NA),
        strip.text.x     = element_text(face = "bold", size = 13, colour = ink, margin = margin(b = 6)),
        strip.text.y.left = element_text(face = "bold", size = 14, colour = ink, angle = 0,
                                         hjust = 1, margin = margin(r = 14)),
        strip.placement  = "outside",
        panel.spacing.x  = unit(34, "pt"),
        panel.spacing.y  = unit(22, "pt"),
        plot.title    = element_text(face = "bold", size = 19, colour = ink, margin = margin(b = 6)),
        plot.subtitle = element_text(size = 10.5, colour = ink_2, lineheight = 1.45, margin = margin(b = 16)),
        plot.caption  = element_text(size = 8.5, colour = ink_2, hjust = 0, lineheight = 1.3, margin = margin(t = 14)),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.margin = margin(26, 28, 16, 28))

ggsave("partB_out_of_100.png", p_b, width = 12.5, height = 9.6, dpi = 300,
       device = ragg::agg_png, bg = paper)