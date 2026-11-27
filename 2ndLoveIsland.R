
library(tidyverse)
library(ggplot2)
library(ompr)
library(ompr.roi)
library(ROI.plugin.glpk)

# import CSV Dataset
csv_path <- "C:/Users/rmcar/Projects/SMTI/LoveIslandUSAbios.csv"
contestants_usa <- read_csv(csv_path)


# separate Men (column stacks) & Women (row bands)
men <- contestants_usa %>% filter(gender == "M")
women <- contestants_usa %>% filter(gender == "F")

# compute mutual compatibility utility matrix U(Man_i, Woman_j)
grid_usa <- expand_grid(man_id = men$id, woman_id = women$id) %>%
  left_join(men, by = c("man_id" = "id")) %>%
  left_join(women, by = c("woman_id" = "id"), suffix = c("_m", "_w")) %>%
  mutate(
    age_diff = abs(age_m - age_w),
    same_region = (hometown_region_m == hometown_region_w),
    
    # utility function formula
    utility_score = 10 - (1.1 * age_diff) + (1.5 * as.numeric(same_region)) - (0.8 * abs(entry_day_m - entry_day_w)),
    
    # apply SMTI sudoku rules
    # low compatibility (<5.0) becomes "Blackout" cells
    cell_type = case_when(
      utility_score < 5.0 ~ "Blackout (Dumped)",
      utility_score >= 8.0 ~ "Couple Goals",
      TRUE ~ "Acceptable"
    )
  )

# SMTI ILP Solver Setup using ompr (Eyupoglu et al., 2021)
n_men <- nrow(men)
n_women <- nrow(women)

utility_mat <- matrix(0, nrow = n_men, ncol = n_women)
acc_mat <- matrix(0, nrow = n_men, ncol = n_women)

for (i in 1:n_men) {
  for (j in 1:n_women) {
    m_id <- men$id[i]
    w_id <- women$id[j]
    row_data <- grid_usa %>% filter(man_id == m_id, woman_id == w_id)
    
    utility_mat[i, j] <- row_data$utility_score
    acc_mat[i, j] <- ifelse(row_data$cell_type != "Blackout (Dumped)", 1, 0)
  }
}

# formulate ILP
model <- MIPModel() %>%
  add_variable(x[i, j], i = 1:n_men, j = 1:n_women, type = "binary") %>%
  set_objective(sum_expr(utility_mat[i, j] * x[i, j], i = 1:n_men, j = 1:n_women), sense = "max") %>%
  add_constraint(sum_expr(x[i, j], j = 1:n_women) <= 1, i = 1:n_men) %>%
  add_constraint(sum_expr(x[i, j], i = 1:n_men) <= 1, j = 1:n_women) %>%
  add_constraint(x[i, j] == 0, i = 1:n_men, j = 1:n_women, acc_mat[i, j] == 0)

# enforce weak stability constraints
for (i in 1:n_men) {
  for (j in 1:n_women) {
    if (acc_mat[i, j] == 1) {
      better_w_for_m <- which(utility_mat[i, ] > utility_mat[i, j] & acc_mat[i, ] == 1)
      better_m_for_w <- which(utility_mat[, j] > utility_mat[i, j] & acc_mat[, j] == 1)
      
      if (length(better_w_for_m) > 0 && length(better_m_for_w) > 0) {
        model <- model %>%
          add_constraint(x[i, j] + sum_expr(x[i, q], q = better_w_for_m) + sum_expr(x[p, j], p = better_m_for_w) >= 1)
      } else if (length(better_w_for_m) > 0) {
        model <- model %>%
          add_constraint(x[i, j] + sum_expr(x[i, q], q = better_w_for_m) >= 1)
      } else if (length(better_m_for_w) > 0) {
        model <- model %>%
          add_constraint(x[i, j] + sum_expr(x[p, j], p = better_m_for_w) >= 1)
      }
    }
  }
}

# execute Solver & Match Extraction
result <- solve_model(model, with_ROI(solver = "glpk"))

matches <- get_solution(result, x[i, j]) %>%
  filter(value == 1) %>%
  mutate(
    man_id = men$id[i],
    woman_id = women$id[j],
    is_matched = TRUE
  )

grid_usa <- grid_usa %>%
  left_join(matches %>% select(man_id, woman_id, is_matched), by = c("man_id", "woman_id")) %>%
  mutate(is_matched = ifelse(is.na(is_matched), FALSE, is_matched))

# Print Matched Winning Couples to Console
cat("\n=== PREDICTED LOYAL WINNING COUPLES ===\n")
grid_usa %>% 
  filter(is_matched == TRUE) %>% 
  select(Man = name_m, Woman = name_w, Score = utility_score) %>% 
  print()

# 6. Render Partial Sudoku Grid with Gold Match Stars
ggplot(grid_usa, aes(x = name_m, y = name_w, fill = cell_type)) +
  geom_tile(color = "black", linewidth = 1) +
  geom_text(aes(label = round(utility_score, 1)), color = "black", fontface = "bold", size = 5, vjust = -0.4) +
  geom_point(data = filter(grid_usa, is_matched == TRUE), shape = 8, size = 6, color = "gold", stroke = 2) +
  scale_fill_manual(values = c(
    "Blackout (Dumped)" = "black",
    "Acceptable" = "white",
    "Couple Goals" = "#ff69b4"
  )) +
  theme_minimal() +
  labs(
    title = "Love Island USA: Partial Sudoku SMTI Grid",
    subtitle = "Gold Stars (✳) = ILP Solved Matches",
    x = "Men",
    y = "Women",
    fill = "Grid Status"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text = element_text(size = 11, face = "bold")
  )
