# install.packages("readxl")
# install.packages("dplyr")
# install.packages("deaR")
# install.packages("stringr")
# install.packages("tidyr")
# install.packages("ggplot2")
#install.packages("scales")
#install.packages("ggrepel")
#install.packages("forcats")



library(readxl)
library(dplyr)
library(deaR)
library(stringr)
library(tidyr)
library(ggplot2)
library(scales)
library(forcats)
library(ggrepel)


df <- read_excel(file.choose())

df_poundremoved <- df %>%
  mutate(
    `Input 1` = (gsub("[£,]", "", `Input 1`)),
    `Output 1` = (`Output 1`),
    `Output 2` = (`Output 2`),
    `Output 3` = (`Output 3`)
  )

df_NAremoved <- df_poundremoved %>%  
  filter(
    !str_to_upper(`Output 1`) %in% c("NA"),
    !str_to_upper(`Output 2`) %in% c("NA"),
    !str_to_upper(`Output 3`) %in% c("NA")
  )


df_numeric <- df_NAremoved %>%
  mutate(
    `Input 1` = as.numeric(`Input 1`),
    `Output 1` = as.numeric(`Output 1`),
    `Output 2` = as.numeric(`Output 2`),
    `Output 3` = as.numeric(`Output 3`) 
  )


df_zeroinputrowsremoved <- df_numeric %>%  
  filter(`Input 1` != 0)    

drop_sports <- c("Karate", "Breaking")

df_included2028       <- df_zeroinputrowsremoved %>% filter(!Sport %in% drop_sports)


fix_zeros <- function(x) {
  mp <- suppressWarnings(min(x[x > 0], na.rm = TRUE))
  if (!is.finite(mp)) mp <- 1e-6        
  eps <- mp / 10
  ifelse(x > 0, x, eps)
}

df_scaled <- df_included2028 %>%
  mutate(
    `Input 1` = (`Input 1`)/1000000,
    `Output 1` = fix_zeros(`Output 1`),
    `Output 2` = fix_zeros(`Output 2`),
    `Output 3` = fix_zeros(`Output 3`)
  )


########### Slack based DEA ##############


#Set weight constraints
weight_restrictions <- matrix(c(
  1, -1,  0,    # Gold ≥ Silver
  0,  1, -1     # Silver ≥ Bronze
), byrow = TRUE, nrow = 2)

all_results <- list()

years <- sort(unique(df_scaled$Year))

for (yr in years) {
  df_year <- df_scaled %>% filter(Year == yr)
  
  data_filtered <- make_deadata(
    datadea = df_year,
    dmu = "Sport",
    ni = 1,
    no = 3,
    inputs = "Input 1",
    outputs = c("Output 1", "Output 2", "Output 3")
  )

  
  model <- model_sbmeff(
    data_filtered,
    orientation = "oo",  
    rts = "vrs",
    ud_constraints = weight_restrictions
  )
  
  eff <- efficiencies(model)
  slacks <- slacks(model)
  
  
  year_results <- data.frame(
    Sport = df_year$Sport,
    Year = df_year$Year,
    Efficiency = eff,
    Slack_Input = slacks$slack_input[, 1],
    Slack_Gold = slacks$slack_output[, 1],
    Slack_Silver = slacks$slack_output[, 2],
    Slack_Bronze = slacks$slack_output[, 3]
  )
  
  all_results[[as.character(yr)]] <- year_results
}


final_df <- bind_rows(all_results)



# SB efficiency by year heatmap
eff <- final_df %>%
  transmute(
    Sport,
    Year,
    Efficiency = ifelse(is.finite(Efficiency),
                        pmin(pmax(Efficiency, 0), 1),
                        NA_real_)
  )

latest <- eff %>%
  group_by(Sport) %>%
  filter(Year == max(Year, na.rm = TRUE)) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  arrange(desc(Efficiency)) %>%
  pull(Sport)

all_years <- sort(unique(eff$Year))

avg_eff <- eff %>%
  group_by(Year) %>%
  summarise(Efficiency = mean(Efficiency, na.rm = TRUE), .groups = "drop") %>%
  mutate(Sport = "All Sports (Average)")

eff_hm <- bind_rows(eff, avg_eff) %>%
  complete(Sport, Year = all_years) %>%
  mutate(Sport = factor(Sport, levels = c(latest, "All Sports (Average)")))

p_heat <- ggplot(eff_hm, aes(x = factor(Year), y = Sport, fill = Efficiency)) +
  geom_tile(colour = "white", linewidth = 0.2) +
  scale_fill_gradient2(
    low = "red", mid = "yellow", high = "darkgreen",
    midpoint = 0.5,  # center point of the scale
    limits = c(0, 1),
    labels = percent_format(accuracy = 1),
    na.value = "grey70"  # grey for missing sport-years
  ) +
  labs(
    title = "SBM Efficiency heatmap by sport and year",
    subtitle = "Green = high efficiency, Red = low efficiency, Grey = sport not present that year",
    x = "Olympic Year", y = NULL, fill = "Efficiency"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.y = element_text(size = 8),
    panel.grid = element_blank()
  )

p_heat


# Input slack values 2024 Graph (Appendix)

yr_select <- max(final_df$Year, na.rm = TRUE)

p_in_slack <- final_df %>%
  filter(Year == yr_select) %>%
  mutate(Sport = fct_reorder(Sport, Slack_Input, .desc = TRUE)) %>%
  ggplot(aes(x = Slack_Input, y = Sport)) +
  geom_col(fill = "#2b8cbe", alpha = 0.8) +
  scale_x_continuous(labels = label_number(scale_cut = cut_si("m"))) +
  labs(
    title = paste("Input Slack by Sport —", yr_select),
    x = "Input Slack (funding units)", y = NULL
  ) +
  theme_minimal(base_size = 12)
p_in_slack


# Percentage Input Slack 2024 Graph
plot_in <- final_df %>%
  filter(Year == yr_select) %>%
  left_join(df_scaled %>% filter(Year == yr_select) %>%
              select(Sport, Year, `Input 1`),
            by = c("Sport","Year")) %>%
  mutate(rel_input_slack = ifelse(`Input 1` > 0, Slack_Input / `Input 1`, NA_real_),
         Sport = fct_reorder(Sport, rel_input_slack, .desc = TRUE))

ggplot(plot_in, aes(x = rel_input_slack, y = Sport)) +
  geom_col(fill = "#e34a33", alpha = 0.8) +
  scale_x_continuous(labels = percent_format(accuracy = 1))+
  labs(
    title = paste("Input Slack Percentges by Sport —", yr_select),
    x = "Input slack (% of actual funding)", y = NULL
  ) +
  theme_minimal(base_size = 12)


# Stacked barchart of output slacks 2024

p_slacks <- final_df %>%
  filter(Year == yr_select) %>%
  mutate(Sport = fct_reorder(Sport, Slack_Gold + Slack_Silver + Slack_Bronze, .desc = TRUE)) %>%
  select(Sport, Year, Slack_Gold, Slack_Silver, Slack_Bronze) %>%
  pivot_longer(cols = starts_with("Slack_"),
               names_to = "SlackType", values_to = "SlackValue") %>%
  mutate(
    SlackType = factor(recode(SlackType,
                              "Slack_Gold" = "Gold",
                              "Slack_Silver" = "Silver",
                              "Slack_Bronze" = "Bronze"),
                       levels = c("Bronze", "Silver", "Gold"))  
  ) %>%
  
  ggplot(aes(x = Sport, y = SlackValue, fill = SlackType)) +
  geom_col(position = position_stack(reverse = TRUE)) +
  coord_flip() +
  labs(
    title = paste("Output Slacks by Sport —", yr_select),
    x = NULL,
    y = "Slack (units of outputs)",
    fill = "Medal Type"  # Legend title
  ) +
  scale_fill_manual(
    name = "Medal Type",
    values = c(
      "Gold" = "#FFD700",    # Gold
      "Silver" = "#C0C0C0",  # Silver
      "Bronze" = "#CD7F32"   # Bronze
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    legend.title = element_text(face = "bold"),
    legend.text = element_text(size = 10)
  )
p_slacks


# Weighted Average SB DEA Efficiency

t_half_cycles_vec <- c(1, 1.5, 2)

compute_weighted_avg <- function(df, t_half_cycles) {
  df %>%
    group_by(Sport) %>%
    mutate(
      age_cycles = (max(Year, na.rm = TRUE) - Year) / 4,
      weight     = 0.5 ^ (age_cycles / t_half_cycles)
    ) %>%
    summarise(
      weighted_avg_efficiency =
        sum(Efficiency * weight, na.rm = TRUE) / sum(weight, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(t_half_cycles = t_half_cycles)
}

final_df_weighted_multi <- bind_rows(
  lapply(t_half_cycles_vec, function(th) compute_weighted_avg(final_df, th))
)

final_df_weighted_wide <- final_df_weighted_multi %>%
  pivot_wider(
    id_cols = Sport,
    names_from = t_half_cycles,
    values_from = weighted_avg_efficiency,
    names_prefix = "tHalf_"
  )

latest_vals <- final_df %>%
  group_by(Sport) %>%
  filter(Year == max(Year, na.rm = TRUE)) %>%
  summarise(Latest = Efficiency, .groups = "drop")

final_df_weighted_wide <- final_df_weighted_wide %>%
  left_join(latest_vals, by = "Sport") %>%
  relocate(Latest, .after = Sport)

final_dea_df_weighted_avg <- final_df_weighted_wide %>%
  select(Sport, tHalf_1.5) %>%
  rename(SB_efficiency = tHalf_1.5)

df_1to2 <- final_df_weighted_wide %>%
  select(Sport, Latest, tHalf_1, tHalf_1.5, tHalf_2)

df_1to2_long <- df_1to2 %>%
  pivot_longer(cols = starts_with("tHalf_"),
               names_to = "half_life",
               values_to = "efficiency")

spread_1to2 <- df_1to2 %>%
  rowwise() %>%
  mutate(
    spread_range = max(c_across(starts_with("tHalf_")), na.rm = TRUE) -
      min(c_across(starts_with("tHalf_")), na.rm = TRUE),
    spread_sd    = sd(c_across(starts_with("tHalf_")), na.rm = TRUE)
  ) %>%
  ungroup() %>%
  arrange(desc(spread_range)) %>%
  mutate(
    sensitivity = case_when(
      spread_range >= 0.10 ~ "High",
      spread_range >= 0.05 ~ "Medium",
      TRUE                 ~ "Low"
    )
  )

#Graph of spread of weighted SB efficiency across varying half lives

ggplot(df_1to2_long, aes(x = efficiency, y = reorder(Sport, efficiency), color = half_life)) +
  geom_point(size = 2) +
  geom_line(aes(group = Sport), linewidth = 0.5, alpha = 0.5) +
  scale_color_manual(
    name = "Half Lives in Olympic Cycles",  
    values = c(
      "tHalf_1"   = "#1f77b4",
      "tHalf_1.5" = "#2ca02c",
      "tHalf_2"   = "#ff7f0e"
    ),
    labels = c("1", "1.5", "2") 
  ) +
  labs(
    title = "Spread of Weighted SB Efficiency Across Varying Half Lives",
    x = "Weighted efficiency", y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = c(0.25, 1),           
    legend.justification = c(0, 1),          
    legend.title = element_text(face = "bold", size = 12),
    legend.text = element_text(size = 10)
  )




##########Cross efficiency ############



# Build composite medal output
w <- c(gold = 11, silver = 5, bronze = 2)  # <— from mean-value method (Sitarz)
df_ce <- df_scaled %>%
  mutate(
    Output_comp = w["gold"]   * `Output 1` +
      w["silver"] * `Output 2` +
      w["bronze"] * `Output 3`
  )

years <- sort(unique(df_ce$Year))
cea_list <- vector("list", length(years)); names(cea_list) <- years

for (i in seq_along(years)) {
  yr <- years[i]
  df_year <- df_ce %>% filter(Year == yr)
  
  dd <- make_deadata(
    datadea = df_year,
    dmus    = "Sport",
    inputs  = "Input 1",
    outputs = "Output_comp",
    ni = 1, no = 1
  )
  
  # Silence warnings as older deaR tries aggressive variants
  cr <- suppressWarnings(
    cross_efficiency(
      datadea     = dd,
      orientation = "oo",
      rts         = "vrs",
      selfapp     = TRUE,
      M2 = TRUE, M3 = FALSE
    )
  )
  
  ce_mat <- cr$M2_ben$cross_eff                
  cea     <- rowMeans(ce_mat)                   
  
  cea_list[[i]] <- tibble(
    Sport = rownames(ce_mat),
    Year  = yr,
    CEA   = as.numeric(cea)
  )
}

cea_all <- bind_rows(cea_list)


# CEA efficiency by year heatmap

avg_label <- "All Sports (Average)"

avg_cea_raw <- cea_all %>%
  group_by(Year) %>%
  summarise(CEA = mean(CEA, na.rm = TRUE), .groups = "drop") %>%
  mutate(Sport = avg_label)

plot_df_norm <- bind_rows(cea_all, avg_cea_raw) %>%
  group_by(Year) %>%
  mutate(
    .min = min(CEA, na.rm = TRUE),
    .max = max(CEA, na.rm = TRUE),
    .rng = .max - .min,
    CEA  = ifelse(.rng > 0, (CEA - .min) / .rng, 1) 
  ) %>%
  ungroup() %>%
  select(-.min, -.max, -.rng)

all_years   <- sort(unique(plot_df_norm$Year))
latest_year <- max(all_years, na.rm = TRUE)

latest_order <- plot_df_norm %>%
  filter(Year == latest_year, Sport != avg_label) %>%
  arrange(desc(CEA)) %>%
  pull(Sport) %>%
  unique()

all_sports <- plot_df_norm %>% pull(Sport) %>% unique()
remaining  <- setdiff(all_sports, c(latest_order, avg_label))
level_order <- c(latest_order, remaining, avg_label)

plot_df_norm <- plot_df_norm %>%
  complete(Sport, Year = all_years) %>%
  mutate(Sport = factor(Sport, levels = level_order))

p_cea_heat <- ggplot(plot_df_norm, aes(x = factor(Year), y = Sport, fill = CEA)) +
  geom_tile(colour = "white", linewidth = 0.2) +
  scale_fill_gradient2(
    low = "red", mid = "yellow", high = "darkgreen",
    midpoint = 0.5, limits = c(0, 1),
    labels = percent_format(accuracy = 1)
  ) +
  labs(
    title = "Cross-Efficiency (CEA) heatmap by sport and year",
    subtitle = "Composite medals 11–5–2; values min–max normalised within each year",
    x = "Olympic Year", y = NULL, fill = "CEA (0–1)"
  ) +
  theme_minimal(base_size = 12) +
  theme(axis.text.y = element_text(size = 8),
        panel.grid = element_blank())

p_cea_heat


cea_latest <- cea_all %>%
  group_by(Sport) %>%
  filter(Year == max(Year, na.rm = TRUE)) %>%
  summarise(CEA_latest = CEA, .groups = "drop")

# Weighted Average Cross Efficiency

t_half_vec <- c(1, 1.5, 2)

compute_cea_weighted <- function(df, th) {
  df %>%
    group_by(Sport) %>%
    mutate(age_cycles = (max(Year, na.rm = TRUE) - Year) / 4,
           w = 0.5 ^ (age_cycles / th)) %>%
    summarise(val = sum(CEA * w, na.rm = TRUE) / sum(w, na.rm = TRUE),
              .groups = "drop") %>%
    rename(!!paste0("tHalf_", th) := val)
}

cea_wide <- Reduce(
  function(x, y) left_join(x, y, by = "Sport"),
  lapply(t_half_vec, function(th) compute_cea_weighted(cea_all, th))
) %>%
  left_join(cea_latest, by = "Sport") %>%      
  relocate(CEA_latest, .after = Sport)

cea_norm <- cea_wide %>%
  mutate(across(c(CEA_latest, tHalf_1, tHalf_1.5, tHalf_2),
                ~ (.x - min(.x, na.rm = TRUE)) /
                  (max(.x, na.rm = TRUE) - min(.x, na.rm = TRUE))))

final_cea_df_weighted_avg <- cea_norm %>%
  select(Sport,tHalf_1.5)%>%
  rename(Cross_efficiency = tHalf_1.5)

cea_spread <- cea_norm %>%
  rowwise() %>%
  mutate(
    spread_range = max(c_across(starts_with("tHalf_")), na.rm = TRUE) -
      min(c_across(starts_with("tHalf_")), na.rm = TRUE),
    spread_sd = sd(c_across(starts_with("tHalf_")), na.rm = TRUE)
  ) %>%
  ungroup() %>%
  arrange(desc(spread_range))

cea_long <- cea_spread %>%
  select(Sport, starts_with("tHalf_")) %>%
  pivot_longer(cols = starts_with("tHalf_"),
               names_to = "HalfLife",
               values_to = "CEA_weighted")

sport_order <- cea_spread %>%
  arrange(desc(spread_range)) %>%
  pull(Sport)

cea_long$Sport <- factor(cea_long$Sport, levels = sport_order)

# Graph of spread of weighted cross efficiency across varying half lives

ggplot(cea_long, aes(x = CEA_weighted, y = Sport, color = HalfLife)) +
  geom_line(aes(group = Sport), color = "grey70") +
  geom_point(size = 3) +
  scale_color_manual(
    name = "Half Life in Olympic Cycles",
    values = c(
      "tHalf_1"   = "#1f77b4",
      "tHalf_1.5" = "#2ca02c",
      "tHalf_2"   = "#ff7f0e"
    ),
    labels = c("1", "1.5", "2")  
  ) +
  labs(
    title = "Spread of Weighted Cross Efficiency Across Varying Half Lives",
    x = "Half-life Weighted CEA",
    y = "Sport"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    legend.title = element_text(face = "bold", size = 12),
    legend.text = element_text(size = 10)
  )


#CEA bar plot 
ggplot(final_cea_df_weighted_avg %>%
         mutate(Sport = fct_reorder(Sport, Cross_efficiency)),
       aes(x = Cross_efficiency, y = Sport)) +
  geom_col(fill = "#1b9e77", alpha = 0.8) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Cross-Efficiency (CEA) Scores by Sport",
    x = "CEA Score (normalised 0–1)", y = NULL
  ) +
  theme_minimal(base_size = 12)



#SB DEA vs CEA scatterplot


plot_compare <- final_cea_df_weighted_avg %>%
  inner_join(final_dea_df_weighted_avg, by = "Sport")

ggplot(plot_compare, aes(x = SB_efficiency, y = Cross_efficiency)) +
  geom_point(size = 3, alpha = 0.7) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  geom_text_repel(aes(label = Sport), size = 3, max.overlaps = Inf) +
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 1),
    oob = squish
  ) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 1),
    oob = squish
  ) +
  labs(
    title = "SB DEA vs Cross-Efficiency Scores",
    x = "SB DEA Efficiency", y = "CEA Efficiency"
  ) +
  theme_minimal(base_size = 12)




############### Fairness###################

Sport <- c("Archery", "Artistic Swimming", "Athletics", "Badminton", "Baseball", "Basketball", "Boxing", "Breaking", "Canoeing", "Cycling", "Diving", "Equestrian", "Fencing",
"Gymnastics", "Handball", "Hockey", "Judo", "Karate", "Modern Pentathlon", "Rowing", "Sailing", "Shooting", "Skateboarding", "Softball", "Sport Climbing", "Surfing", "Swimming",
"Table Tennis", "Taekwondo", "Triathlon", "Volleyball", "Water Polo", "Weightlifting", "Wrestling")
ethnic_diversity_score <- c(0.2, 0.2, 0.6, 0.2, 0.4, 1, 0.6, 0, 0.2, 0, 0.2, 0.2, 0.2, 0.2, 0.6, 0.6, 0.4, 0, 0, 0, 0, 0.4, 0, 0.4, 0, 0, 0.2, 0.2, 0.8, 0.2, 0.4, 0, 0.4, 0
)
gender_representation_score <- c(1, 0, 0.882352941176471, 0.5, 0.8, 1, 1, 1, 1, 0.941176470588235, 0.833333333333333, 1, 1, 0.857142857142857, 1, 1, 0, 0.8, 1, 0.826086956521739, 1, 1, 0.5, 0.8, 1, 1, 0.736842105263158, 1, 1, 0.666666666666667, 1, 1, 0, 1
)
socioeconomic_inclusion_score <- c(0, 0.5, 0.480783176214648, 0.578231292517007, 0.5, 1, 0.85, 0.653372008701958, 0.56043956043956, 0.611199490932231, 0.479954827780915, 0.571428571428571, 0.5, 0.883116883116883, 0.5, 0, 0, 0, 0.5, 0, 0, 0, 0, 0.5, 0.511278195488722, 0, 0.479954827780915, 0.485714285714286, 0, 0, 0, 0.5, 0.647619047619048, 0
)
immaturity_score <- c(0, 0, 0, 0, 0.428571428571429, 0, 0, 0.857142857142857, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0.142857142857143, 0, 0, 0, 0, 0.285714285714286, 0.428571428571429, 0.714285714285714, 0.714285714285714, 0, 0, 0, 0, 0, 0, 0, 0
)
fairness_df <- data.frame(Sport, ethnic_diversity_score, gender_representation_score, socioeconomic_inclusion_score, immaturity_score)

fairness_df <- fairness_df %>%
  mutate(Fairness = 0.3 * ethnic_diversity_score +
           0.3 * gender_representation_score +
           0.3 * socioeconomic_inclusion_score +
           0.1 * immaturity_score)



fairness_2028 <- fairness_df %>% filter(!Sport %in% drop_sports)

# #Stacked Bar Chart of Fairness Score

fairness_long <- fairness_2028 %>%
  transmute(
    Sport,
    `Ethnic (30%)`        = 0.3 * ethnic_diversity_score,
    `Gender (30%)`        = 0.3 * gender_representation_score,
    `Socioeconomic (30%)` = 0.3 * socioeconomic_inclusion_score,
    `Immaturity (10%)`    = 0.1 * immaturity_score,
    Fairness
  ) %>%
  
  pivot_longer(-c(Sport, Fairness), names_to = "Component", values_to = "Score") %>%
  mutate(
    Component = factor(Component,
                       levels = c("Gender (30%)",
                                  "Ethnic (30%)",
                                  "Socioeconomic (30%)",
                                  "Immaturity (10%)"))
  )

order_sports <- fairness_2028 %>% arrange(desc(Fairness)) %>% pull(Sport)
fairness_long <- fairness_long %>%
  mutate(Sport = factor(Sport, levels = order_sports))

totals <- fairness_df %>%
  transmute(Sport = factor(Sport, levels = order_sports), Fairness)

ggplot(fairness_long, aes(x = Score, y = Sport, fill = Component)) +
  geom_col(position = position_stack(reverse = TRUE)) +  
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  scale_fill_brewer(palette = "Set2", name = "Fairness Component") + 
  labs(
    title = "Fairness Score by Sport (stacked components)",
    x = "Fairness score", y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    legend.title = element_text(face = "bold"),
    legend.text = element_text(size = 10)
  )


########### Composite Score ###################

# Merge
combined_df <- final_dea_df_weighted_avg %>%
  inner_join(final_cea_df_weighted_avg, by = "Sport") %>%
  inner_join(fairness_score, by = "Sport") %>%
  mutate(
    weighted_score = 1/3 * SB_efficiency +
      1/3 * Cross_efficiency +
      1/3 * Fairness
  )


#################### Correlation analysis ##################

ct_spea <- with(combined_df, cor.test(SB_efficiency, Cross_efficiency, method = "spearman"))

ct_spea$estimate; ct_spea$p.value

vars_main <- combined_df %>%
  dplyr::select(SB_efficiency, Cross_efficiency, Fairness)

cor_main_s <- cor(vars_main, method = "spearman", use = "pairwise.complete.obs")
cor_main_s

fair_parts <- fairness_2028 %>%
  dplyr::select(Sport,
                Ethnic = ethnic_diversity_score,
                Gender = gender_representation_score,
                Socio  = socioeconomic_inclusion_score,
                Immaturity = immaturity_score)

corr_df <- combined_df %>%
  dplyr::select(Sport, SB_efficiency, Cross_efficiency, Fairness) %>%
  dplyr::left_join(fair_parts, by = "Sport")

vars <- corr_df %>% dplyr::select(-Sport)
pairs <- t(combn(names(vars), 2))
res <- apply(pairs, 1, function(pr) {
  x <- vars[[pr[1]]]; y <- vars[[pr[2]]]
  ct <- suppressWarnings(cor.test(x, y, method = "spearman", exact = FALSE))
  c(var_x = pr[1], var_y = pr[2],
    rho = unname(ct$estimate),
    p   = unname(ct$p.value))
})
res_tbl <- as.data.frame(t(res))
res_tbl$rho <- as.numeric(res_tbl$rho); res_tbl$p <- as.numeric(res_tbl$p)
res_tbl$p_adj <- p.adjust(res_tbl$p, method = "BH")
res_tbl <- dplyr::arrange(res_tbl, dplyr::desc(abs(rho)))
res_tbl

cmat <- cor(vars, method = "spearman", use = "pairwise.complete.obs")

df_cor <- as.data.frame(as.table(cmat)) %>%
  dplyr::rename(Var1 = Var1, Var2 = Var2, rho = Freq) %>%
  dplyr::mutate(label = sprintf("%.2f", rho))

ggplot(df_cor, aes(Var1, Var2, fill = rho)) +
  geom_tile(color = "white") +
  geom_text(aes(label = label), size = 3) +
  scale_fill_gradient2(limits = c(-1, 1), low = "#b2182b", mid = "white", high = "#2166ac") +
  coord_fixed() +
  labs(title = "Spearman correlation matrixof efficiencis and fairness metrics", x = NULL, y = NULL, fill = "ρ") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


latest_funding <- df_poundremoved %>%
  group_by(Sport) %>%
  filter(Year == max(Year, na.rm = TRUE)) %>%
  ungroup() %>%
  transmute(Sport, baseline_funding = as.numeric(`Input 1`))

combined_df <- combined_df %>%
  left_join(latest_funding, by = "Sport")


combined_df <- combined_df %>%
  mutate(
    Funding_Multiplier = 0.3 * weighted_score + 0.85,
    adjusted_funding   = baseline_funding * Funding_Multiplier
  )

components_long <- combined_df %>%
  select(
    Sport,
    `SB DEA` = SB_efficiency,        
    CEA       = Cross_efficiency,
    Fairness
  ) %>%
  tidyr::pivot_longer(
    cols = -Sport,
    names_to = "Component",
    values_to = "Score"
  ) %>%
  mutate(
    Component = factor(Component, levels = c("SB DEA", "CEA", "Fairness"))
  )

#Boxplot of raw component scores
ggplot(components_long, aes(x = Component, y = Score, fill = Component)) +
  geom_boxplot(alpha = 0.7, outlier.color = "black") +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "Distribution of Raw Component Scores Across Sports",
    x = "Component",
    y = "Score (0–1 scale)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")


# Stacked Bar Chart of Composite Score 

composite_long <- combined_df %>%
  transmute(
    Sport,
    `DEA (33%)`      = 1/3 * SB_efficiency,
    `CEA (33%)`      = 1/3 * Cross_efficiency,
    `Fairness (33%)` = 1/3 * Fairness,
    weighted_score
  ) %>%
  pivot_longer(-c(Sport, weighted_score), names_to = "Component", values_to = "Score")

order_sports <- combined_df %>%
  arrange(desc(weighted_score)) %>%
  pull(Sport)

composite_long <- composite_long %>%
  mutate(Sport = factor(Sport, levels = order_sports))

totals <- combined_df %>%
  transmute(Sport = factor(Sport, levels = order_sports), weighted_score)


ggplot(composite_long %>%
    mutate(Component = factor(Component, levels = c("DEA (33%)", "CEA (33%)", "Fairness (33%)"))),
  aes(x = Score, y = Sport, fill = Component)
) +
  geom_col(position = position_stack(reverse = TRUE)) +  
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "Composite Score by Sport (stacked components)",
    x = "Composite score", y = NULL, fill = "Component"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")

################ 2028 funding ########################

sports_2028 <- c(
  "Archery", "Artistic Swimming", "Athletics", "Badminton", "Baseball", 
  "Basketball", "Boxing", "Canoeing", "Cycling", "Diving", 
  "Equestrian", "Fencing", "Flag Football", "Gymnastics", "Handball", 
  "Hockey", "Judo", "Lacrosse", "Modern Pentathlon", "Rowing", "Sailing", 
  "Shooting", "Skateboarding", "Softball", "Sport Climbing", "Squash", 
  "Surfing", "Swimming", "Table Tennis", "Taekwondo", "Triathlon", 
  "Volleyball", "Water Polo", "Weightlifting", "Wrestling"
)

olympics_2028 <- tibble(Sport = sports_2028) %>%
  mutate(Sport = str_squish(Sport)) %>%
  distinct()

funding_available <- 255731000

funding_2028 <- olympics_2028 %>%
  left_join(
    combined_df %>% select(Sport, Fairness, baseline_funding, adjusted_funding),
    by = "Sport"
  ) %>%
  mutate(
    adjusted_funding = suppressWarnings(as.numeric(adjusted_funding)),
    baseline_funding = suppressWarnings(as.numeric(baseline_funding)),
    funding_2028_raw = coalesce(adjusted_funding, 500000), 
  )

bonus    <- 0.05   
penalty  <- 0.05   

Fbar <- mean(funding_2028$Fairness, na.rm = TRUE)

gap_above <- max(funding_2028$Fairness, na.rm = TRUE) - Fbar
gap_below <- Fbar - min(funding_2028$Fairness, na.rm = TRUE)

thr_high <- Fbar + 0.8 * gap_above
thr_low  <- Fbar - 0.8 * gap_below


funding_2028 <- funding_2028 %>%
  mutate(
    fairness_adjustment = case_when(
      Fairness >= thr_high ~ 1 + bonus,    
      Fairness <= thr_low  ~ 1 - penalty,  
      TRUE                 ~ 1
    ),
    funding_2028_fair = funding_2028_raw * fairness_adjustment
  )

waterfill_allocation <- function(df, total_budget, cap_frac = 0.12) {
  cap <- total_budget * cap_frac
  alloc <- pmin(df$funding_2028_fair, cap)

  leftover <- total_budget - sum(alloc)

  while (leftover > 1e-6) {
    free_sports <- alloc < cap
    weights <- ifelse(free_sports, df$funding_2028_fair, 0)
    weight_sum <- sum(weights)

    if (weight_sum == 0) break

    increment <- leftover * weights / weight_sum
    alloc_new <- pmin(alloc + increment, cap)

    leftover <- total_budget - sum(alloc_new)
    alloc <- alloc_new
  }

  df$funding_final <- alloc
  df
}

funding_2028 <- waterfill_allocation(funding_2028, funding_available, cap_frac = 0.12)

funding_2028 <- funding_2028 %>%
  mutate(pct_change = ifelse(is.na(baseline_funding), NA,
                             (funding_final - baseline_funding) / baseline_funding))


#Absolute value funding graph 
ggplot(funding_2028, 
       aes(x = reorder(Sport, funding_final), 
           y = funding_final)) +
  geom_col(fill = "#2b8cbe") +
  coord_flip() +
  scale_y_continuous(labels = scales::dollar_format(scale = 1e-6, suffix = "M")) +
  labs(
    title = "Modelled Funding Allocation for 2028 Olympics",
    x = NULL,
    y = "Funding (£ Millions)"
  ) +
  theme_minimal(base_size = 12)



#Percentage change from last funding graph
ggplot(filter(funding_2028, !is.na(pct_change)), 
       aes(x = reorder(Sport, pct_change), y = pct_change, 
           fill = ifelse(pct_change > 0, "Increase", "Decrease"))) +
  geom_col() +
  coord_flip() +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("Increase" = "darkgreen", "Decrease" = "firebrick")) +
  labs(
    title = "Percentage Change in Funding (Modelled 2028 vs Last Cycle)",
    x = NULL,
    y = "Change from Baseline (%)",
    fill = "Direction"
  ) +
  theme_minimal(base_size = 12)



#Printing winners and losers 
top_moves <- funding_2028 %>%
  mutate(pct_change = ifelse(is.na(baseline_funding), NA,
                             (funding_final - baseline_funding) / baseline_funding)) %>%
  transmute(Sport,
            Baseline = baseline_funding,
            Final = funding_final,
            Change = Final - Baseline,
            Change_pct = pct_change) %>%
  filter(!is.na(Change_pct))

top5_up   <- top_moves %>% slice_max(Change_pct, n = 5)
top5_down <- top_moves %>% slice_min(Change_pct, n = 5)

top5_up
top5_down



###################### Sensitivity Analysis ##############################

baseline_weights <- c(sbm = 1/3, cea = 1/3, fairness = 1/3)

# Baseline funding allocations
fund_df <- combined_df %>%
  transmute(
    Sport,
    SB_efficiency, Cross_efficiency, Fairness,
    baseline_funding,
    baseline_score      = weighted_score,
    baseline_multiplier = 0.3 * weighted_score + 0.85,
    baseline_weights_allocation = baseline_funding * baseline_multiplier
  )


weights <- expand.grid(
  sbm = seq(0.10, 0.70, 0.025),
  cea = seq(0.10, 0.70, 0.025),
  fairness = seq(0.20, 0.50, 0.025)
) %>%
  mutate(total = sbm + cea + fairness) %>%
  filter(abs(total - 1) < 1e-9) %>%
  select(-total)

funding_results  <- vector("list", nrow(weights))
allocations_long <- vector("list", nrow(weights))

for (i in seq_len(nrow(weights))) {
  w <- weights[i, ]
  
  temp <- fund_df %>%
    mutate(
      score      = w$sbm * SB_efficiency +
        w$cea * Cross_efficiency +
        w$fairness * Fairness,
      multiplier = 0.3 * score + 0.85,
      allocation = baseline_funding * multiplier
    )
  
  cor_val <- cor(temp$allocation, fund_df$baseline_weights_allocation, use = "complete.obs")
  total_abs_change <- sum(abs(temp$allocation - fund_df$baseline_weights_allocation), na.rm = TRUE)
  
  funding_results[[i]] <- data.frame(
    weighting_id       = i,
    sbm = w$sbm, cea = w$cea, fairness = w$fairness,
    cor_with_baseline  = cor_val,
    total_abs_change   = total_abs_change
  )
  
  allocations_long[[i]] <- temp %>%
    select(Sport, allocation, baseline_funding) %>%
    mutate(sbm = w$sbm, cea = w$cea, fairness = w$fairness, weighting_id = i)
}

funding_sensitivity_df <- bind_rows(funding_results)
funding_allocations_df <- bind_rows(allocations_long)

baseline_alloc <- fund_df %>% select(Sport, baseline_weights_allocation)

alloc_with_diff <- funding_allocations_df %>%
  left_join(baseline_alloc, by = "Sport") %>%
  mutate(
    abs_diff = allocation - baseline_weights_allocation,
    pct_diff = ifelse(baseline_weights_allocation > 0,
                      (allocation - baseline_weights_allocation) / baseline_weights_allocation,
                      NA_real_)
  )

scenario_movers <- alloc_with_diff %>%
  group_by(weighting_id, sbm, cea, fairness) %>%
  summarise(
    max_increase_sport = Sport[which.max(abs_diff)],
    max_increase_value = max(abs_diff, na.rm = TRUE),
    max_decrease_sport = Sport[which.min(abs_diff)],
    max_decrease_value = min(abs_diff, na.rm = TRUE),
    .groups = "drop"
  )

# Top 10 movers across all scenarios (by £ and by %) 
global_movers <- alloc_with_diff %>%
  group_by(Sport) %>%
  summarise(
    max_abs_change = max(abs(abs_diff), na.rm = TRUE),
    max_pct_change = max(abs(pct_diff),  na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(max_abs_change)) %>%
  slice_head(n = 10)

summary_stats <- funding_sensitivity_df %>%
  summarise(
    mean_correlation = mean(cor_with_baseline, na.rm = TRUE),
    min_correlation = min(cor_with_baseline, na.rm = TRUE),
    max_correlation = max(cor_with_baseline, na.rm = TRUE)
  )
print(summary_stats)


# Histogram of correlations with baseline weighting allocation

ggplot(funding_sensitivity_df, aes(x = cor_with_baseline)) +
  geom_histogram(
    binwidth = 0.025,
    boundary = 0,
    fill = "skyblue",
    color = "black"
  ) +
  scale_x_continuous(
    limits = c(0, 1.05),
    breaks = seq(0, 1, 0.1),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    expand = c(0, 0),
    breaks = scales::pretty_breaks(n = 10),
    labels = scales::label_number(accuracy = 1)
  ) +
  labs(
    title = "Distribution of Correlations Between Modelled and Baseline Funding Allocations",
    x = "Correlation with Default Funding Allocation",
    y = "Number of Weight Combinations"
  ) +
  theme_minimal() +
  theme(
    axis.line.y = element_line(color = "black"),
    axis.ticks.y = element_line(color = "black")
  )



# Funding volatility graph (absolute £)
funding_volatility <- funding_allocations_df %>%
  group_by(Sport) %>%
  summarise(
    funding_range = max(allocation, na.rm = TRUE) - min(allocation, na.rm = TRUE),
    funding_sd = sd(allocation, na.rm = TRUE)
  ) %>%
  arrange(desc(funding_range))

# Funding volatility graph (% change from baseline)
funding_allocations_df <- funding_allocations_df %>%
  mutate(
    pct_change = 100 * (allocation - baseline_funding) / baseline_funding
  )

funding_volatility_pct <- funding_allocations_df %>%
  group_by(Sport) %>%
  summarise(
    pct_range = max(pct_change, na.rm = TRUE) - min(pct_change, na.rm = TRUE),
    pct_sd = sd(pct_change, na.rm = TRUE)
  ) %>%
  arrange(desc(pct_range))


vol_join <- funding_volatility %>%
  select(Sport, funding_range) %>%
  mutate(abs_range_m = funding_range / 1e6) %>%
  left_join(
    funding_volatility_pct %>% select(Sport, pct_range),
    by = "Sport"
  ) %>%
  filter(!is.na(abs_range_m), !is.na(pct_range))

k <- max(vol_join$abs_range_m, na.rm = TRUE) / max(vol_join$pct_range, na.rm = TRUE)

# Absolute Funding Volitility and Percentage Volatility Graph
ggplot(vol_join, aes(x = reorder(Sport, -abs_range_m))) +
  geom_col(aes(y = abs_range_m), alpha = 0.85) +
  geom_line(aes(y = pct_range * k, group = 1), linewidth = 1) +
  geom_point(aes(y = pct_range * k), size = 2) +
  scale_y_continuous(
    name = "Funding range (£ millions)",
    sec.axis = sec_axis(transform = ~ . / k, name = "Funding range (% from baseline)")
  ) +
  labs(
    title = "Funding Volatility by Sport: Absolute (£m) vs Percentage (%)",
    subtitle = "Bars: absolute range of allocations across weightings | Line: percentage range",
    x = "Sport"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
    panel.grid.minor = element_blank()
  )


#################### Comparison to actual UK Sport 2028 values ###########################


actual_2028 <- tribble(
  ~Sport, ~Actual_Funding,
  "Archery", 2800000,
  "Aquatics (All)", 28750000,
  "Athletics", 20450000,
  "Badminton", 3825000,
  "Baseball / Softball", 700000,
  "Basketball", 2925000,
  "Boxing", 12450000,
  "Canoeing", 12550000,
  "Cycling", 30125000,
  "Equestrian", 12075000,
  "Fencing", 1575000,
  "Flag Football", 500000,
  "Gymnastics", 14175000,
  "Handball", 375000,
  "Hockey", 14425000,
  "Judo", 7025000,
  "Lacrosse", 700000,
  "Modern Pentathlon", 5275000,
  "Rowing", 24850000,
  "Sailing", 23950000,
  "Shooting", 6600000,
  "Skateboarding", 2550000,
  "Sport Climbing", 2275000,
  "Squash", 500000,
  "Surfing", 1375000,
  "Table Tennis", 1375000,
  "Taekwondo", 8975000,
  "Triathlon", 7550000,
  "Volleyball", 675000,
  "Weightlifting", 3450000,
  "Wrestling", 406000
)


funding_compare <- funding_2028 %>%
  mutate(Sport = case_when(
    Sport %in% c("Swimming","Diving","Artistic Swimming","Water Polo") ~ "Aquatics (All)",
    Sport %in% c("Baseball","Softball") ~ "Baseball / Softball",
    TRUE ~ Sport
  )) %>%
  group_by(Sport) %>%
  summarise(
    Modelled_Funding = sum(funding_final, na.rm = TRUE),
    Baseline_Funding = sum(baseline_funding, na.rm = TRUE),
    .groups = "drop"
  )


comparison_df <- funding_compare %>%
  left_join(actual_2028, by = "Sport") %>%
  mutate(
    Diff     = Modelled_Funding - Actual_Funding,
    Pct_Diff = (Diff / Actual_Funding)*100
        )


comparison_df %>%
  pivot_longer(cols = c(Modelled_Funding, Actual_Funding),
               names_to = "Type", values_to = "Funding") %>%
  ggplot(aes(x = reorder(Sport, Funding), y = Funding/1e6, fill = Type)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(title = "Actual vs Modelled Funding (2028)",
       x = "Sport", y = "Funding (£m)")


ggplot(data = comparison_df, 
       mapping = aes(x = reorder(Sport, Pct_Diff), 
                     y = Pct_Diff, 
                     fill = Pct_Diff > 0)) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "green", "FALSE" = "red")) +
  labs(
    title = "Percentage Difference: Modelled vs Actual 2028",
    x = "Sport",
    y = "% Difference"
  ) +
  guides(fill = "none")


######## Recommendations ##############


mu <- mean(combined_df$Funding_Multiplier, na.rm = TRUE)

gap_above <- max(combined_df$Funding_Multiplier, na.rm = TRUE) - mu
gap_below <- mu - min(combined_df$Funding_Multiplier, na.rm = TRUE)

thr_high <- mu + 0.5 * gap_above
thr_low  <- mu - 0.5 * gap_below


tiers_all <- combined_df %>%
  mutate(
    Tier = case_when(
      Funding_Multiplier >= thr_high ~ "High (above threshold)",
      Funding_Multiplier <= thr_low  ~ "Low (below threshold)",
      TRUE                           ~ "Middle"
    ),
    Tier = factor(Tier, levels = c("High (above threshold)",
                                   "Middle",
                                   "Low (below threshold)"))
  ) %>%
  select(Sport, Funding_Multiplier, SB_efficiency, Cross_efficiency, Fairness, Tier)


print(glue::glue("Mean multiplier = {round(mu, 4)}"))
print(glue::glue("High ≥ {round(thr_high, 4)}  |  Low ≤ {round(thr_low, 4)}"))

dplyr::count(tiers_all, Tier) %>% print()

ggplot(tiers_all, aes(x = reorder(Sport, Funding_Multiplier), 
                      y = Funding_Multiplier, fill = Tier)) +
  geom_col() +
  coord_flip() +
  geom_hline(yintercept = mu, linetype = 2) +                 
  geom_hline(yintercept = c(thr_low, thr_high), linetype = 3) + 
  labs(title = "Funding multipliers with relative gap thresholds",
       x = NULL, y = "Funding Multiplier") +
  theme_minimal(base_size = 12)






