#creating a plot of orgasm frequency vs intensity
library(haven)
library(ggplot2)
library(dplyr)
library(vcd)
library(stringr)
library(viridis)

data <- read_sas("Z:\\Staff Folders\\Students\\Julia Bond\\Correlates of orgasm\\Data\\foranalysis.sas7bdat")

data_org <- data %>% filter(!is.na(sfq_orgasmometer) & sfq_orgasmometer!=-95)
table(data_org$sfq_orgasmometer)

summary_df <- data_org %>%
  group_by(sfq_orgasmfreq) %>%
  summarise(
    mean_orgasmometer = mean(sfq_orgasmometer, na.rm = TRUE),
    se_orgasmometer = sd(sfq_orgasmometer, na.rm = TRUE) / sqrt(n())
  )

summary_df

table(data$sfq_orgasmometer)

counts <-table(data_org$sfq_orgasmfreq, useNA="ifany")

perc <- prop.table(counts)*100

result <- data.frame(Count = counts, Percentages = round(perc,2))
print(result)


# Plot
chart <- ggplot(summary_df, aes(x = factor(sfq_orgasmfreq), y = mean_orgasmometer)) +
  geom_col(fill = "#4682B4", width = 0.6) +
  geom_errorbar(aes(ymin = mean_orgasmometer - se_orgasmometer,
                    ymax = mean_orgasmometer + se_orgasmometer),
                width = 0.2) +
  labs(
    x = "Orgasm Frequency in past 4 weeks (5-point scale)",
    y = "Mean Orgasmometer Score",
  ) +
  scale_x_discrete(labels = c("1"= "Never/Rarely (N=44)", "2" = "A few times (N=108)", "3" = "Sometimes (N=143)", "4"="Most times (N=226)", "5"="Almost Always/Always (N=282)"))+
  theme_minimal() +
  theme(
    text = element_text(size = 12),
    axis.title.x = element_text(margin = margin(t = 10)),
    plot.title = element_text(face = "bold"),
    panel.grid.major=element_blank()
  )

ggsave("Z:\\Staff Folders\\Students\\Julia Bond\\Correlates of orgasm\\barchart.png", plot=chart, dpi=300)

#scatterplot, just to see

chart2 <- ggplot(data_org, aes(x = factor(sfq_orgasmfreq), y = sfq_orgasmometer)) +
  geom_jitter(width = 0.2, height = 0, alpha = 0.5, color = "#4682B4") +  # jitter only on x
  geom_smooth(method = "lm", aes(group = 1), se = TRUE, color = "black") +
  labs(
    x = "Orgasm Frequency in past 4 weeks (5-point scale)",
    y = "Orgasmometer Score"
  ) +
  scale_x_discrete(labels = c(
    "1"= "Never/Rarely (N=44)",
    "2" = "A few times (N=108)",
    "3" = "Sometimes (N=143)",
    "4" = "Most times (N=226)",
    "5" = "Almost Always/\nAlways (N=282)"
  )) +
  scale_y_continuous(breaks = seq(0, 10, by = 2)) + 
  theme_minimal() +
   theme(text = element_text(size = 11),
         axis.title.y=element_text(size=12),
    axis.title.x = element_text(size=12, margin = margin(t = 10)),
    axis.text.x = element_text(size=10),
    plot.title = element_text(face = "bold")
  )

ggsave("Z:\\Staff Folders\\Students\\Julia Bond\\Correlates of orgasm\\scatterchart2.png", plot=chart2, dpi=300)