library(readr)
library(dplyr)
library(stringr)
library(ggplot2)
library(rdrobust)

data_dir <- "data"
out_dir <- "output"
dir.create(out_dir, showWarnings = FALSE)

cutoff <- 60
windows <- c(5, 10, 15)


assignment <- read_csv(file.path(data_dir, "2025 Campus Accountability Summary.csv"), show_col_types = FALSE)
math <- read_csv(file.path(data_dir, "2026 Campus STAAR Performance Mathematics.csv"), show_col_types = FALSE)
ela <- read_csv(file.path(data_dir, "2026 Campus STAAR Performance All Subjects and ELA_Reading.csv"), show_col_types = FALSE)
growth <- read_csv(file.path(data_dir, "2026 Campus Academic Growth.csv"), show_col_types = FALSE)

#Select and rename columns
a <- assignment %>%
  transmute(
    campus_id = str_extract(as.character(`9 Digit Campus Number`), "[0-9]{9}"),
    score = parse_number(as.character(`2025 Campus Overall - Scale Score`)),
    grade = str_trim(as.character(`2025 Campus Overall Grade`)),
    aea = as.character(`Campus Rated Under AEA Procedures Flag`),
    paired = as.character(`Campus 2025 Flag - Campus Paired with Their District (Y/N)`)
  )

math_y <- math %>%
  transmute(
    campus_id = str_extract(as.character(`Campus #`), "[0-9]{9}"),
    math_pct = parse_number(as.character(`STAAR Performance, Mathematics, SY 2025-26, All Students, % At Meets GL Standard or Above`))
  )

ela_y <- ela %>%
  transmute(
    campus_id = str_extract(as.character(`Campus #`), "[0-9]{9}"),
    ela_pct = parse_number(as.character(`STAAR Performance, Reading/Language Arts, SY 2025-26, All Students, % At Meets GL Standard or Above`))
  )

growth_y <- growth %>%
  transmute(
    campus_id = str_extract(as.character(`Campus #`), "[0-9]{9}"),
    math_growth = parse_number(as.character(`Academic Growth, Mathematics, SY 2025-26, All Students, Score`)),
    ela_growth = parse_number(as.character(`Academic Growth, Reading/Language Arts, SY 2025-26, All Students, Score`))
  )

#merge
data <- a %>%
  left_join(math_y, by = "campus_id") %>%
  left_join(ela_y, by = "campus_id") %>%
  left_join(growth_y, by = "campus_id") %>%
  mutate(
    running = score - cutoff,
    f_by_score = score < cutoff,
    f_by_grade = grade == "F"
  )

check <- data %>%
  filter(!is.na(score)) %>%
  summarise(n = n(), mismatches = sum(f_by_score != f_by_grade, na.rm = TRUE))
print(check)
write_csv(check, file.path(out_dir, "rule_check.csv"))


base <- data %>%
  filter(aea %in% c("N", "NO", "0"),
         paired %in% c("N", "NO", "0"),
         !is.na(score))

write_csv(base, file.path(out_dir, "analysis_data.csv"))
cat("Campuses in analysis:", nrow(base), "\n")

#Plot by score
p <- ggplot(data %>% filter(!is.na(score)), aes(score, f_by_grade)) +
  geom_jitter(height = 0.04, width = 0.15, alpha = 0.25) +
  geom_vline(xintercept = cutoff, linetype = "dashed", color = "red") +
  theme_minimal() +
  labs(title = "2025 overall scaled score and F rating",
       x = "2025 overall scaled score", y = "F rating")
ggsave(file.path(out_dir, "f_rating_plot.png"), p, width = 8, height = 5)

#RD function
run_rd <- function(outcome) {
  z <- base %>% filter(!is.na(.data[[outcome]]))
  main <- rdrobust(y = z[[outcome]], x = z$score, c = cutoff, p = 1)
  capture.output(summary(main), file = file.path(out_dir, paste0(outcome, "_main.txt")))

  #Different bw
  for (h in windows) {
    zh <- z %>% filter(abs(running) <= h)
    fit <- rdrobust(y = zh[[outcome]], x = zh$score, c = cutoff, p = 1)
    capture.output(summary(fit), file = file.path(out_dir, paste0(outcome, "_window_", h, ".txt")))
  }

  #Donut
  zd <- z %>% filter(abs(running) > 1)
  donut <- rdrobust(y = zd[[outcome]], x = zd$score, c = cutoff, p = 1)
  capture.output(summary(donut), file = file.path(out_dir, paste0(outcome, "_donut.txt")))

  # RD plot
  png(file.path(out_dir, paste0(outcome, "_rdplot.png")), width = 1200, height = 800, res = 150)
  rdplot(y = z[[outcome]], x = z$score, c = cutoff, p = 1,
         x.label = "2025 overall scaled score", y.label = outcome,
         title = paste("RD plot:", outcome))
  dev.off()
}


for (y in c("math_pct", "ela_pct", "math_growth", "ela_growth")) {
  run_rd(y)
}
