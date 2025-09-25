library(tidyverse)
library(ggtext)
library(glue)
library(scales)


setwd("/Users/takayukitamura/Documents/R_Computing/fed_rate_cut")
t_note_2024_9_18 <- 3.70
data <- read_csv("fed_tnote.csv") %>% 
  rename(n = ...1) %>% 
  select(-"2008-12-16")

4.6 - t_note_2024_9_18 
data %>% 
  filter(n > 75)

data[71,11] <- 4.56 - t_note_2024_9_18
data[72, 11] <- 4.6 - t_note_2024_9_18
data[73, 11] <- 4.6 - t_note_2024_9_18
data[74,11] <- 4.62 - t_note_2024_9_18
data[75, 11] <- 4.67 - t_note_2024_9_18
data[76, 11] <- 4.71 - t_note_2024_9_18
data[77, 11] <- 4.69 - t_note_2024_9_18 # 2025-01-09
data[78, 11] <- 4.77 - t_note_2024_9_18 # 2025-01-10
data[79, 11] <- 4.79 - t_note_2024_9_18 # 2025-01-13
data[80, 11] <- 4.79 - t_note_2024_9_18 # 2025-01-14
data[81, 11] <- 4.66 - t_note_2024_9_18 # 2025-01-15
data[82, 11] <- 4.62 - t_note_2024_9_18 # 2025-01-16
data[83, 11] <- 4.63 - t_note_2024_9_18 # 2025-01-17
data[84, 11] <- 4.28 - t_note_2024_9_18 # 2025-01-21
data[85, 11] <- 4.62 - t_note_2024_9_18 # 2025-01-22
data[86, 11] <- 4.65 - t_note_2024_9_18 # 2025-01-23
data[87, 11] <- 4.63 - t_note_2024_9_18 # 2025-01-24
data[88, 11] <- 4.54 - t_note_2024_9_18 # 2025-01-27
data[89, 11] <- 4.54 - t_note_2024_9_18 # 2025-01-28
data[90, 11] <- 4.54 - t_note_2024_9_18 # 2025-01-29
data[91, 11] <- 4.52 - t_note_2024_9_18 # 2025-01-30
data[92, 11] <- 4.54 - t_note_2024_9_18 # 2025-01-31
data[93, 11] <- 4.56 - t_note_2024_9_18 # 2025-02-03
data[94, 11] <- 4.52 - t_note_2024_9_18 # 2025-02-04
data[95, 11] <- 4.43 - t_note_2024_9_18 # 2025-02-05
data[96, 11] <- 4.45 - t_note_2024_9_18 # 2025-02-06
data[97, 11] <- 4.50 - t_note_2024_9_18 # 2025-02-07
data[98, 11] <- 4.50 - t_note_2024_9_18 # 2025-02-10
data[99, 11] <- 4.53 - t_note_2024_9_18 # 2025-02-11
data[100, 11] <- 4.63 - t_note_2024_9_18 # 2025-02-12

colnames(data)

df_long <- data %>% 
  pivot_longer(cols = -n, names_to = "case", values_to = "percentage")

# Reorder the 'case' factor based on value at n = 67
df_long <- df_long %>%
  mutate(case = factor(case, levels = data %>%
                         filter(n == 67) %>%
                         select(-n) %>%
                         pivot_longer(cols = everything(), names_to = "case", values_to = "percentage") %>%
                         arrange(desc(percentage)) %>%
                         pull(case)))

# Plot with reordered legend
df_long %>% 
  mutate(is_this_time = case == "2024-09-18") %>% 
  ggplot(aes(x = n, y = percentage, colour = case, size = is_this_time)) +
  geom_line() +
  scale_size_manual(breaks = c(T, F),
                    values = c(2, 0.5),
                    guide = "none") +
  labs(x = "# of days from Fed's rate-cut",
       y = "10-Year T-note Yield Change (%)",
       color = "Fed's rate-cuts",
       title = "The 10-Year Treasury Yield has rarely risen this sharply 
       in modern history following Fed rate cuts—except in 1981, 
       when Chairman Paul Volcker faced the dual challenges of high inflation and high unemployment") +
  theme_classic() +
  theme(legend.title = element_markdown(),
        legend.text = element_text(size = 14),
        legend.key = element_blank(),
        plot.title.position = "plot",
        plot.title = element_textbox_simple(size = 14, face = "bold"))

df_long %>% 
  mutate(is_this_time = case == "2024-09-18") %>% 
  ggplot(aes(x = n, y = percentage, group = case, colour = is_this_time, size = is_this_time)) +
  geom_line(show.legend = TRUE) +
  scale_color_manual(breaks = c(T, F),
                    values = c("dodgerblue", "gray"),
                    guide = "none") +
  scale_size_manual(breaks = c(T, F),
                    values = c(1, 0.5)) +
  labs(x = "# of days from Fed's rate-cut",
       y = "10-Year T-note Yield Change (%)",
       color = "Fed's rate-cuts",
       title = "The 10-Year Treasury Yield has rarely risen this sharply 
       in modern history following Fed rate cuts—except in 1981, 
       when Chairman Paul Volcker faced the dual challenges of high inflation and high unemployment") +
  theme_classic() +
  theme(legend.title = element_markdown(),
        legend.text = element_text(size = 12),
        legend.key = element_blank(),
        plot.title.position = "plot",
        plot.title = element_textbox_simple())




