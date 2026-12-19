library(dplyr)
library(ggplot2)

games_file <- read.csv("/Users/eriklopez/Downloads/vgsales.csv")

gta_data <- games_file %>%
  filter(Platform %in% c("PS2", "XB", "GC"),
         grepl("Grand Theft Auto", Name, ignore.case = TRUE))

gta_data$Name[grepl("Double Pack", gta_data$Name, ignore.case = TRUE)] <-
  "GTA Double Pack: III & Vice City"

print(gta_data %>% select(Name, Platform, Year, Global_Sales, NA_Sales))

picture <- ggplot(gta_data, aes(
  x = reorder(paste0(Name, " (", Year, ")"), as.numeric(as.character(Year))), 
  y = Global_Sales, fill = Platform)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = round(as.numeric(as.character(Global_Sales)), 2)),
            position = position_dodge(width = 0.9),
            vjust = -0.9,
            size = 3.2) +
  scale_y_continuous(limits = c(0, 24), breaks = scales::pretty_breaks(n = 6)) +
  scale_fill_discrete(labels = c(PS2 = "PS2", XB = "XBOX")) +
  labs(title = "Sixth Generation: Grand Theft Auto Sales By Platform",
       subtitle = "Cumulative Global Sales (Millions of Units)",
       x = "Software Titles",
       y = "Global Sales (Millions)",
       fill = "Console") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    axis.text.x = element_text(angle = 20, hjust = 1),
    plot.margin = margin(t = 10, r = 40, b = 10, l = 40))
  
print(picture)

deskstop_file <- path.expand("~/Desktop/gta_sixth_gen_sales.png")
ggsave(filename = deskstop_file, plot = picture, width = 11, height = 6, dpi = 300)
file.exists(deskstop_file)