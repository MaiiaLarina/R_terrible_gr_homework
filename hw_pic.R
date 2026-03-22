#подгружаю библиотеки
library(tidyverse)
library(readxl)
library(gganimate)
library(ggimage)
library(RColorBrewer)

descrip_art <- read_excel('F:\\R_2\\R_1_2026\\artoftea_f_2_desc.xlsx')

my_images <- c(
  "F:\\R_2\\R_1_2026\\photo_2026-03-21_16-48-44_t_3.jpg",
  "F:\\R_2\\R_1_2026\\photo_2026-03-21_16-48-34_t_2.jpg",
  "F:\\R_2\\R_1_2026\\photo_2026-03-21_16-48-21_t_1.jpg"
)

tea_colors <- c(
  "белый чай"    = "white",
  "желтый чай"   = "yellow",
  "улун"         = "turquoise",
  "шу пуэр"      = "#5C4033", 
  "шэн пуэр"     = "#A67B5B", 
  "красный чай"  = "maroon",   
  "черный чай"   = "black",
  "зеленый чай"  = "green",
  "чайный набор" = "orchid"    
) #цвета для разных видов чая

plot_data <- descrip_art %>%
  mutate(
    `Год сбора` = as.numeric(str_extract(as.character(`Год сбора`), "\\d{4}"))
  ) %>%
  filter(!is.na(`Год сбора`), !`Вид чая` %in% c("чай", "пуэр")) %>%
  mutate(
    image_path = rep(my_images, length.out = n()),
    random_move = runif(n(), 0.5, 5),
    text_color = ifelse(`Вид чая` == "чайный набор", 
                        sample(rainbow(10), n(), replace = TRUE), 
                        "cyan")
  )

p <- ggplot(plot_data, aes(x = `Название чая`, fill = `Вид чая`)) +
  geom_col(aes(y = `Год сбора` * random_move), color = "yellow", linewidth = 2) + 
  geom_image(aes(y = `Год сбора` * random_move, image = image_path), size = 0.1) + 
  geom_text(aes(y = `Год сбора` * random_move, label = Аромат, color = text_color), 
            size = 7, angle = 95, vjust = -1, fontface = "bold") +
  
  scale_fill_manual(values = tea_colors) +
  scale_color_identity() +
  
  scale_y_continuous(limits = c(0, 15000), expand = c(0, 0)) +
  coord_cartesian(clip = "off") + 
  theme(
    panel.background = element_rect(fill = "darkgreen"),
    plot.background = element_rect(fill = "red"),
    panel.grid.major = element_line(linewidth = 2, color = "purple"),
    legend.position = "bottom",
    plot.margin = margin(100, 20, 20, 20) 
  ) +
  transition_states(`Вид чая`, transition_length = 1, state_length = 2) +
  enter_fade() + 
  exit_fade() +
  ggtitle("Вид: {closest_state}") +
  labs(caption = "Larina Maiia") #настраиваю анимацию и добавляю подпись

animate(p, nframes = 60, fps = 5, width = 1000, height = 800, renderer = gifski_renderer())
