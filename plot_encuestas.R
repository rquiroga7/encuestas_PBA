# Visualización de encuestas PBA 2025 con ggplot2


library(tidyverse)
library(scales)
library(ggrepel)

# Load data
load("encuestas_pba_2025.RData")

# Define party colors
party_colors <- c(
  "LLA" = "#9370DB",        # Purple (La Libertad Avanza)
  "LLA_PRO" = "#A68FC8",    # Light purple (combined)
  "PRO" = "#FFD700",        # Yellow (PRO)
  "UxP" = "#87CEEB",        # Light blue (Unión por la Patria)
  "PF" = "#19BC9D",         # Teal (Peronismo Federal)
  "UCR" = "#E74C3C",        # Red (UCR)
  "FIT" = "#E74C3C"         # Red (FIT)
)

# ============================================
# PLOT 1: Time series of main parties with election day
# ============================================

# Define election date
eleccion_fecha <- ymd("2025-09-07")

# Split data into three periods
datos_pre_eleccion <- encuestas_long %>%
  filter(partido %in% c("LLA", "UxP"),
         fecha_media < eleccion_fecha)

datos_eleccion <- encuestas_long %>%
  filter(partido %in% c("LLA", "UxP"),
         fecha_media == eleccion_fecha)

datos_post_eleccion <- encuestas_long %>%
  filter(partido %in% c("LLA", "UxP"),
         fecha_media > eleccion_fecha + days(1))

p1 <- encuestas_long %>%
  filter(partido %in% c("LLA", "UxP")) %>%
  ggplot(aes(x = fecha_media, y = porcentaje, color = partido)) +
  # Pre-election regression
  geom_smooth(data = datos_pre_eleccion, 
              method = "loess", se = TRUE, alpha = 0.2, linewidth = 1) +
  # Post-election regression
  geom_smooth(data = datos_post_eleccion, 
              method = "loess", se = TRUE, alpha = 0.2, linewidth = 1) +
  # All poll points
  geom_point(data = filter(encuestas_long, 
                           partido %in% c("LLA", "UxP"),
                           fecha_media != eleccion_fecha),
             aes(size = muestra), alpha = 0.6) +
  # Election day point (larger and distinct)
  geom_point(data = datos_eleccion,
             aes(x = fecha_media, y = porcentaje),
             size = 8, shape = 18, stroke = 2) +
  # Vertical line for election day
  geom_vline(xintercept = as.numeric(eleccion_fecha), 
             linetype = "dashed", color = "gray30", linewidth = 0.8) +
  # Labels for election results
  geom_text_repel(data = datos_eleccion,
                  aes(label = paste0(round(porcentaje, 1), "%")),
                  size = 4, fontface = "bold",
                  box.padding = 1.5,
                  point.padding = 0.5,
                  segment.color = "gray50",
                  segment.size = 0.5,
                  min.segment.length = 0,
                  nudge_x = -5,
                  nudge_y = c(2, -2)) +
  # Annotation for election day
  annotate("text", x = eleccion_fecha, y = 58,
           label = "ELECCIÓN\n7 Sept 2025", 
           hjust = 0.5, vjust = 0, size = 3.5, fontface = "bold", color = "gray30") +
  scale_color_manual(
    values = party_colors,
    labels = c("LLA" = "La Libertad Avanza", "UxP" = "Unión por la Patria")
  ) +
  scale_size_continuous(range = c(2, 6), name = "Tamaño muestra") +
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
  scale_y_continuous(labels = percent_format(scale = 1), limits = c(0, 60)) +
  labs(
    title = "Evolución de intención de voto en Provincia de Buenos Aires",
    subtitle = "Encuestas pre-elección | Resultado electoral | Encuestas post-elección",
    x = NULL,
    y = "Intención de voto (%)",
    color = "Partido",
    caption = "Fuente: Diversas encuestadoras | Línea vertical: día de la elección"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )

ggsave("plot_tendencia_principal.png", p1, width = 12, height = 7, dpi = 300, bg = "white")
cat("✓ Saved: plot_tendencia_principal.png\n")

# ============================================
# PLOT 2: Ventaja entre primer y segundo lugar
# ============================================
p2 <- encuestas_pba_2025 %>%
  filter(!is.na(ventaja)) %>%
  ggplot(aes(x = fecha_media, y = ventaja)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(aes(size = muestra, color = ventaja > 0), alpha = 0.7) +
  geom_smooth(method = "loess", se = TRUE, alpha = 0.2, color = "#2C3E50") +
  scale_color_manual(
    values = c("TRUE" = "#27AE60", "FALSE" = "#E74C3C"),
    guide = "none"
  ) +
  scale_size_continuous(range = c(2, 6), name = "Tamaño muestra") +
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
  scale_y_continuous(labels = percent_format(scale = 1, suffix = " pp")) +
  labs(
    title = "Ventaja del primero sobre el segundo",
    subtitle = "Provincia de Buenos Aires 2025",
    x = NULL,
    y = "Diferencia en puntos porcentuales",
    caption = "Valores positivos indican ventaja del ganador"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )

ggsave("plot_ventaja.png", p2, width = 12, height = 7, dpi = 300, bg = "white")
cat("✓ Saved: plot_ventaja.png\n")

# ============================================
# PLOT 3: Multiple parties comparison with election day
# ============================================

# Split data into three periods for all parties
datos_pre_eleccion_all <- encuestas_long %>%
  filter(partido %in% c("LLA", "UxP", "PF", "PRO", "UCR"),
         fecha_media < eleccion_fecha)

datos_eleccion_all <- encuestas_long %>%
  filter(partido %in% c("LLA", "UxP", "PF", "PRO", "UCR"),
         fecha_media == eleccion_fecha)

datos_post_eleccion_all <- encuestas_long %>%
  filter(partido %in% c("LLA", "UxP", "PF", "PRO", "UCR"),
         fecha_media > eleccion_fecha + days(1))

p3 <- encuestas_long %>%
  filter(partido %in% c("LLA", "UxP", "PF", "PRO", "UCR")) %>%
  ggplot(aes(x = fecha_media, y = porcentaje, color = partido)) +
  # Pre-election regression
  geom_smooth(data = datos_pre_eleccion_all,
              method = "loess", se = FALSE, linewidth = 1.2) +
  # Post-election regression
  geom_smooth(data = datos_post_eleccion_all,
              method = "loess", se = FALSE, linewidth = 1.2) +
  # All poll points (except election day)
  geom_point(data = filter(encuestas_long,
                           partido %in% c("LLA", "UxP", "PF", "PRO", "UCR"),
                           fecha_media != eleccion_fecha),
             alpha = 0.5, size = 2) +
  # Election day points (larger and distinct)
  geom_point(data = datos_eleccion_all,
             aes(x = fecha_media, y = porcentaje),
             size = 6, shape = 18, stroke = 1.5) +
  # Vertical line for election day
  geom_vline(xintercept = as.numeric(eleccion_fecha),
             linetype = "dashed", color = "gray30", linewidth = 0.8) +
  # Labels for election results
  geom_text_repel(data = datos_eleccion_all,
                  aes(label = paste0(round(porcentaje, 1), "%")),
                  size = 3.5, fontface = "bold",
                  box.padding = 0.5,
                  point.padding = 0.3,
                  segment.color = "gray50",
                  segment.size = 0.5,
                  min.segment.length = 0,
                  nudge_x = -3) +
  # Annotation for election day
  annotate("text", x = eleccion_fecha, 
           y = 58,
           label = "ELECCIÓN\n7 Sept 2025",
           hjust = 0.5, vjust = 0, size = 3.5, fontface = "bold", color = "gray30") +
  scale_color_manual(
    values = party_colors,
    labels = c(
      "LLA" = "La Libertad Avanza",
      "UxP" = "Unión por la Patria",
      "PF" = "Peronismo Federal",
      "PRO" = "PRO",
      "UCR" = "UCR"
    )
  ) +
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
  scale_y_continuous(labels = percent_format(scale = 1), limits = c(0, 60)) +
  labs(
    title = "Intención de voto por partido",
    subtitle = "Encuestas pre-elección | Resultado electoral | Encuestas post-elección",
    x = NULL,
    y = "Intención de voto (%)",
    color = "Partido",
    caption = "Fuente: Diversas encuestadoras | Línea vertical: día de la elección"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    legend.position = "right",
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )

ggsave("plot_todos_partidos.png", p3, width = 14, height = 7, dpi = 300, bg = "white")
cat("✓ Saved: plot_todos_partidos.png\n")

# ============================================
# PLOT 4: Latest polls comparison
# ============================================
ultimas_encuestas <- encuestas_pba_2025 %>%
  filter(fecha_fin >= max(fecha_fin, na.rm = TRUE) - days(30)) %>%
  arrange(desc(fecha_fin))

p4 <- ultimas_encuestas %>%
  select(encuestadora, fecha_fin, LLA, UxP, PF) %>%
  pivot_longer(cols = c(LLA, UxP, PF), names_to = "partido", values_to = "porcentaje") %>%
  filter(!is.na(porcentaje)) %>%
  mutate(encuestadora = fct_reorder(encuestadora, desc(fecha_fin))) %>%
  ggplot(aes(x = encuestadora, y = porcentaje, fill = partido)) +
  geom_col(position = "dodge", alpha = 0.8) +
  scale_fill_manual(
    values = party_colors,
    labels = c(
      "LLA" = "La Libertad Avanza",
      "UxP" = "Unión por la Patria",
      "PF" = "Peronismo Federal"
    )
  ) +
  scale_y_continuous(labels = percent_format(scale = 1)) +
  labs(
    title = "Últimas encuestas (últimos 30 días)",
    subtitle = "Comparación de principales fuerzas políticas",
    x = NULL,
    y = "Intención de voto (%)",
    fill = "Partido"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major.x = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )

ggsave("plot_ultimas_encuestas.png", p4, width = 12, height = 7, dpi = 300, bg = "white")
cat("✓ Saved: plot_ultimas_encuestas.png\n")

# ============================================
# PLOT 5: Indecisos over time
# ============================================
p5 <- encuestas_pba_2025 %>%
  filter(!is.na(indecisos)) %>%
  ggplot(aes(x = fecha_media, y = indecisos)) +
  geom_point(aes(size = muestra), alpha = 0.6, color = "#95A5A6") +
  geom_smooth(method = "loess", se = TRUE, alpha = 0.2, color = "#34495E") +
  scale_size_continuous(range = c(2, 6), name = "Tamaño muestra") +
  scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
  scale_y_continuous(labels = percent_format(scale = 1)) +
  labs(
    title = "Evolución de votantes indecisos",
    subtitle = "Provincia de Buenos Aires 2025",
    x = NULL,
    y = "Porcentaje de indecisos (%)",
    caption = "Fuente: Diversas encuestadoras"
  ) +
  theme_bw() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )

ggsave("plot_indecisos.png", p5, width = 12, height = 7, dpi = 300, bg = "white")
cat("✓ Saved: plot_indecisos.png\n")

# ============================================
# Print summary statistics
# ============================================
cat("\n=== ESTADÍSTICAS ÚLTIMAS ENCUESTAS ===\n")
ultimas_3 <- encuestas_pba_2025 %>%
  arrange(desc(fecha_fin)) %>%
  head(3)

cat("\nPromedio últimas 3 encuestas:\n")
cat("LLA:", mean(ultimas_3$LLA, na.rm = TRUE) %>% round(1), "%\n")
cat("UxP:", mean(ultimas_3$UxP, na.rm = TRUE) %>% round(1), "%\n")
cat("Ventaja promedio:", mean(ultimas_3$ventaja, na.rm = TRUE) %>% round(1), "pp\n")
cat("Indecisos:", mean(ultimas_3$indecisos, na.rm = TRUE) %>% round(1), "%\n")

cat("\n✓ All plots saved successfully!\n")
