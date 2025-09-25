setwd("/Users/takayukitamura/Documents/R_Computing/fed_rate_cut")
# Install/load required packages
library(tidyverse)
library(lubridate)
library(ggtext)
library(scales)
library(plotly)
library(quantmod)   # for Fed Funds
library(fredr) 

#Set my FRED API key
fredr_set_key("0c5fd2514c7d98427fe3c931e2fcb244")

t_note <- fredr(series_id = "DGS10") %>% 
  select(date, yld = value)

fed_rate <- fredr(series_id = "FEDFUNDS") %>% 
  select(date, f_rate = value)
  
lont_fed_tnote <- fed_rate <- fredr(series_id = "FEDFUNDS") %>% 
  select(date, f_rate = value) %>% 
  left_join(., t_note, by = "date") %>% 
  filter(date >= "1964-01-01") %>% 
  pivot_longer(-date)

lont_fed_tnote %>% 
  na.omit() %>% 
  ggplot(aes(x = date, y = value, colour = name)) +
  geom_line()

## Fed's rate-cuts and market reaction

data <- read_csv("fed_rate_cut.csv")

data <- data %>% 
  select(days, `1989-06-06`, `1995-07-06`, `1998-09-29`, `2001-07-20`, `2007-09-18`, `2019-07-31`, `2020-03-03`, `2024-09-18`)

colnames(data)

case_cols <- setdiff(names(data), c("days", "Average"))

data <- data %>%
  mutate(Average = rowMeans(across(all_of(case_cols)), na.rm = TRUE))

df_long <- data %>% 
  pivot_longer(cols = -days, names_to = "case", values_to = "percentage")
  

order_levels <- data %>% 
  filter(days == 120) %>% 
  select(-days) %>% 
  pivot_longer(everything(), names_to = "case", values_to = "percentage") %>% 
  # arrange(desc(case == "Average"), desc(percentage)) %>% 
  arrange(desc(percentage)) %>% 
  pull(case)


df_long %>%
  mutate(case   = factor(case, levels = order_levels),
         is_avg = case == "Average") %>%
  ggplot(aes(x = days, y = percentage, colour = case, size = is_avg)) +
  geom_line() +
  scale_size_manual(values = c(`TRUE` = 1.75, `FALSE` = 0.6), guide = "none") +
  # scale_color_brewer()
  scale_y_continuous(limits = c(NA, NA),
                     labels = label_comma(accuracy = 0.1)) +
  labs(title = "Fed's Rate-cut decision and 10-year treasury yield change, since 1989",
       subtitle = "Fed's rate cuts tend to be priced in advance, relatively limited impacts to 
       the treasury yield after the decisions, average 30bps changes after 120 days
       only exception was in 2008, Fed cut Federal Rate to effectively 0 from 5.25% during the worst recession",
       x = "# of days from Fed's rate-cut",
       y = "10-Year treasury yield change (%)",
       color = "Fed's rate-cut decsion",
       caption = "source: FRED, by Takayuki Tamura") +
  theme(
        plot.title.position = "plot",
        plot.title = element_textbox_simple(size = 16,face = "bold", margin = margin(t = 10, b = 10)),
        plot.subtitle = element_textbox_simple(),
        plot.caption.position = "plot",
        legend.key = element_blank(),
        panel.background = element_blank())


# case_cols <- setdiff(names(data), c("days", "Average"))

# data <- data %>%
  mutate(Average = rowMeans(across(all_of(case_cols)), na.rm = TRUE))

df <- data.frame(
  year = c(2024, 2025),
  var1 = c(1,2),
  var2 = c(2,4),
  var3 = c(3,6)
)

new_cols <- setdiff(names(df), c("year", "Average"))

df %>% 
  mutate(Average = rowMeans(across(all_of(new_cols)), na.rm = TRUE))
