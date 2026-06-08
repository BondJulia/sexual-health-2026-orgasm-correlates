#creating a heatmap or something of two variables
library(haven)
library(ggplot2)
library(dplyr)
library(vcd)
library(stringr)
library(viridis)

data <- read_sas("Z:\\Staff Folders\\Students\\Julia Bond\\Correlates of orgasm\\Data\\foranalysis.sas7bdat")

table(data$sfq_orgasmtype, useNA="ifany")
table(data$sfq_orgasmfreq, useNA="ifany")

df_subset <- data %>%
  filter(!sfq_orgasmtype %in% c(5, 6))

table(df_subset$sfq_orgasmtype, useNA="ifany")
tosee <- df_subset %>% filter(!is.na(sfq_orgasmtype))
table(tosee$sfq_orgasmfreq)

#create contingency table
table_data <- table( df_subset$sfq_orgasmfreq, df_subset$sfq_orgasmtype)
df <- as.data.frame(table_data)

names(df)[1:2] <- c("sfq_orgasmfreq", "sfq_orgasmtype")

head(df)

#calculate percentages (columns)
df <- df %>%
  group_by(sfq_orgasmtype) %>%
  mutate(percent_col = round(100 * Freq / sum(Freq), 1)) %>%
  ungroup()

#creating labels
freq_labels <- c("Never/Rarely", "A few times", "Sometimes", "Most times", "Almost always/Always")
type_labels <- c("Need clitoral Stimulation (N=3214)", "Clitoral Stimulation helps (N=1571)",
                 "Vaginal penetration alone (N=579)", "No orgasms during intercourse (N=608)")
type_labels_wrapped <- str_wrap(type_labels, width=10)

# Convert numeric to factor with labels
df$sfq_orgasmfreq <- factor(df$sfq_orgasmfreq, levels = 1:length(freq_labels), labels = freq_labels)
df$sfq_orgasmtype <- factor(df$sfq_orgasmtype, levels = 1:length(type_labels_wrapped), labels = type_labels_wrapped)

# Reorder x-axis: 4,1,2,3
df$sfq_orgasmtype <- factor(
  df$sfq_orgasmtype,
  levels = type_labels_wrapped[c(4,1,2,3)]
)

head(df)


heatmap <- ggplot(df, aes(x =  sfq_orgasmtype, y =  sfq_orgasmfreq, fill = percent_col)) +
  geom_tile(color = "white")+
  geom_text(aes(label = paste0(Freq, "\n(", percent_col, "%)")), color = "black") +
  scale_fill_gradient(low = "#FFB347", high = "#D73027")   +
  labs(
       y = "Orgasm frequency during sexual activity in the past 4 weeks"
         ,
       x = "Typical Orgasm Experience during Vaginal Penetration",
       fill = "Percent") +
  theme_minimal() +
  theme(
    axis.title.x = element_text(size = 12, margin = margin(t = 10)),       # x-axis label size
    axis.title.y = element_text(size = 12, margin = margin(t = 20)),       # y-axis label size
    axis.text.x = element_text(size = 10),  # x-axis tick labels size/angle
    axis.text.y = element_text(size = 10),        # y-axis tick labels size
    legend.title = element_text(size = 12),       # legend title size
    legend.text = element_text(size = 12),        # legend text size
    plot.title = element_text(size = 14, face = "bold")  # plot title size
  )

print(heatmap)

ggsave(filename = "Z:\\Staff Folders\\Students\\Julia Bond\\Correlates of orgasm\\heatmap3.jpeg", plot = heatmap, 
       width = 8, height = 6, units = "in", dpi = 300, device = "jpeg")

