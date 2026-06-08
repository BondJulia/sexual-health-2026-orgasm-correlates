#creating a plot of orgasm type vs intensity
library(haven)
library(ggplot2)
library(dplyr)
library(vcd)
library(stringr)
library(viridis)

data <- read_sas("Z:\\Staff Folders\\Students\\Julia Bond\\Correlates of orgasm\\Data\\foranalysis.sas7bdat")

data_org <- data %>% filter(!is.na(sfq_orgasmometer) & sfq_orgasmometer!=-95 & (!sfq_orgasmtype %in% c(5, 6)) & (!is.na(sfq_orgasmtype)))

table(data_org$sfq_orgasmometer)

summary_df <- data_org %>%
  group_by(sfq_orgasmtype) %>%
  summarise(
    mean_orgasmometer = mean(sfq_orgasmometer, na.rm = TRUE),
    se_orgasmometer = sd(sfq_orgasmometer, na.rm = TRUE) / sqrt(n())
  )

summary_df

table(data$sfq_orgasmometer)

counts <-table(data_org$sfq_orgasmtype, useNA="ifany")

perc <- prop.table(counts)*100

result <- data.frame(Count = counts, Percentages = round(perc,2))
print(result)



table(data_org$sfq_orgasmtype)

data_org$sfq_orgasmtype <- factor(
  data_org$sfq_orgasmtype,
  levels = c(4,1,2,3),
  labels = c(
    "No orgasms during intercourse (N=56)",
    "Need clitoral stimulation (N=529)",
    "Clitoral stimulation helps (N=206)",
    "Vaginal penetration alone (N=86)"
  )
)

#scatterplot

chart2 <- ggplot(data_org, aes(x = factor(sfq_orgasmtype), y = sfq_orgasmometer)) +
  geom_jitter(width = 0.2, height = 0, alpha = 0.5, color = "#4682B4") +  # jitter only on x
  geom_smooth(method = "lm", aes(group = 1), se = TRUE, color = "black") +
  labs(
    x = "Typical Orgasm Experience during Vaginal Penetration",
    y = "Orgasmometer Score"
  ) +
  scale_x_discrete(labels = function(x) stringr::str_wrap(x, width = 12))+
  scale_y_continuous(breaks = seq(0, 10, by = 2)) + 
  theme_minimal() +
  theme(text = element_text(size = 11),
        axis.title.y=element_text(size=12),
        axis.title.x = element_text(size=12, margin = margin(t = 10)),
        axis.text.x = element_text(size=10),
        plot.title = element_text(face = "bold"),
        
        panel.background = element_rect(fill = "white", color = NA),
        plot.background  = element_rect(fill = "white", color = NA)
  )

print(chart2)

ggsave("Z:\\Staff Folders\\Students\\Julia Bond\\Correlates of orgasm\\scattercharttypeintense.jpg", plot=chart2, dpi=300)