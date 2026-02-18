pacman::p_load("readxl", "ggplot2", "ggrepel")

vwpas <- read_excel("passat.xlsx")
vwpas


options(scipen = 999)
cols <- c("Privat" = "blue", "Forhandler" = "green")

ggplot(vwpas, aes(x = km_per_liter, y = price, size = motor_size, colour = dealer_type)) +
  geom_point(alpha = 0.6) +
  scale_color_manual(values = cols) +
  labs(x = "Kilometer på literen",
       y = "Pris",
       title = "Priser for brugte vw passat ",
       subtitle = "både hos forhandlere og private",
       caption = "Data fra bilbasen") +
  theme_minimal() +
  geom_text_repel(aes(label = ifelse(motor_size > 1.5 & year > 2014, as.character(car), "")),
                  hjust = 1, vjust = 0,
                  size = 2,
                  colour = "black")
