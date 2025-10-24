# Parse Wikipedia table of polling data for Buenos Aires Province 2025
# Data formatted for ggplot2 visualization

library(tidyverse)
library(lubridate)

# Create dataframe from the polling table
encuestas_pba_2025 <- tribble(
  ~fecha_inicio, ~fecha_fin, ~encuestadora, ~muestra, ~LLA, ~PRO, ~UxP, ~PF, ~UCR, ~FIT, ~PyV, ~otros, ~indecisos, ~ventaja,
  
  # October 2025
  "2025-10-08", "2025-10-14", "Proyección Consultores", 1353, 31.5, NA, 42.3, 3.7, NA, 4.1, NA, 11.6, 6.8, 10.8,
  "2025-10-08", "2025-10-10", "Zubán Córdoba y Asoc.", 1800, 32.3, NA, 43.6, 3.2, NA, 3.1, NA, 14.2, 3.5, 11.3,
  "2025-10-01", "2025-10-08", "Nueva Comunicación", 2759, 28.3, NA, 43.1, 3.3, NA, 4.1, NA, 7.2, 10.6, 14.8,
  "2025-10-01", "2025-10-04", "CB Consultora", 1051, 36.8, NA, 42.0, 4.4, NA, 3.0, NA, 3.0, 7.5, 5.2,
  
  # September 2025
  "2025-09-26", "2025-10-01", "Delfos", NA, 37.4, NA, 47.1, 4.0, NA, 2.6, NA, 3.2, 1.9, 9.7,
  "2025-09-24", "2025-09-28", "Federico González y asoc.", 1800, 27.4, NA, 41.5, 4.7, NA, 2.0, NA, 12.2, 7.0, 14.1,
  "2025-09-22", "2025-09-26", "Analía Del Franco Consultores", 1101, 26.8, NA, 35.9, 3.0, NA, 5.0, NA, 14.6, 5.5, 9.1,
  "2025-09-15", "2025-09-25", "Management & Fit", 800, 30.0, NA, 34.9, 5.9, NA, 5.2, NA, 10.2, 4.5, 4.9,
  "2025-09-15", "2025-09-17", "Zubán Córdoba", 1900, 31.9, NA, 41.8, 2.2, NA, 3.0, NA, 13.7, 4.2, 9.9,
  "2025-09-13", "2025-09-16", "Tendencias Consultora", 4391, 32.3, NA, 40.4, NA, 4.8, 6.5, NA, 6.7, 7.4, 8.1,
  "2025-09-08", "2025-09-12", "CB Consultora", 1027, 35.4, NA, 41.7, 6.2, NA, 3.1, NA, 8.8, 2.7, 6.3,
  "2025-09-07", "2025-09-07", "Elección Provincial", NA, 33.7, NA, 47.28, 5.25, NA, 4.4, NA, NA, NA, 13.58,
  
  # August 2025
  #"2025-08-24", "2025-08-29", "Nueva Comunicación", 2975, 33.8, NA, 42.6, NA, NA, 2.8, NA, 5.4, 9.6, 8.8,
  "2025-08-18", "2025-08-19", "CB Consultora", 1215, 37.9, NA, 31.5, 8.8, NA, 3.0, NA, 10.2, 5.7, 6.4,
  "2025-08-01", "2025-08-31", "PollData", NA, 41.0, NA, 36.1, 3.2, NA, 3.5, NA, 8.6, 4.1, 4.9,
  "2025-08-01", "2025-08-31", "Trends", NA, 44.7, NA, 37.6, NA, 4.1, 3.7, NA, 3.4, 4.6, 7.1,
  "2025-07-24", "2025-08-05", "Proyección", 6089, 37.3, NA, 38.1, NA, 6.1, 3.0, NA, 2.9, 8.5, 0.8,
  "2025-07-25", "2025-08-02", "Trends", 1250, 40.6, NA, 43.2, NA, 3.7, 4.1, NA, NA, 3.5, 2.8,
  
  # July 2025
  "2025-07-23", "2025-07-28", "Giacobbe", 1500, 40.9, NA, 38.8, NA, NA, 3.8, NA, 4.1, 7.7, 2.1,
  "2025-07-14", "2025-07-22", "Trends", 2000, 44.7, NA, 37.6, NA, 4.1, 3.7, NA, 3.4, 6.5, 7.1,
  "2025-06-27", "2025-07-10", "Management & Fit", NA, 42.9, NA, 28.7, 7.9, NA, 3.5, NA, 3.3, 5.8, 14.2,
  "2025-06-25", "2025-07-04", "Trends", 1367, 38.2, 4.0, 34.0, 6.6, 0.6, 4.8, NA, 3.7, 8.1, 4.2,
  "2025-06-26", "2025-06-30", "Giacobbe", 1500, 41.3, 8.1, 39.6, 2.7, 0.3, 2.9, NA, 0.5, 4.7, 1.7,
  "2025-06-25", "2025-06-28", "Tendencias", 2806, 39.8, NA, 36.2, NA, 5.3, 5.6, NA, 3.1, 10.0, 3.6,
  
  # June 2025
  "2025-06-07", "2025-06-15", "Mercados & Estrategia", 943, 31.8, 11.8, 19.2, 23.4, 3.2, 2.1, NA, 6.3, 2.2, 8.4,
  "2025-06-07", "2025-06-12", "Pulso Research", 600, 39.7, 4.7, 30.1, 5.9, 3.0, 6.8, NA, 7.1, 2.7, 9.6,
  "2025-06-02", "2025-06-09", "Trends", 1162, 40.5, 4.9, 27.6, 15.6, 0.8, 5.0, NA, NA, 5.6, 12.9,
  "2025-05-01", "2025-05-31", "Isasi Burdman", NA, 37.0, 6.0, 36.0, NA, 3.0, 3.0, NA, 15.0, NA, 1.0,
  "2025-05-30", "2025-05-30", "Pulso Research", 800, 39.2, NA, 29.6, 9.1, 3.0, 5.7, NA, 7.1, 6.3, 9.4,
  "2025-05-23", "2025-05-27", "CB Consultora", 1098, 31.6, 6.4, 31.0, 7.1, 2.1, 3.6, NA, NA, 18.2, 0.6,
  "2025-05-22", "2025-05-26", "Giacobbe", 1500, 39.1, 5.7, 33.0, 4.3, 0.9, 2.1, NA, 3.7, 14.1, 6.1,
  
  # May 2025
  "2025-04-28", "2025-05-04", "Trends Consultora", 1546, 38.1, 6.6, 23.0, 17.7, 0.8, 6.1, NA, NA, 7.7, 15.1,
  "2025-04-01", "2025-04-30", "Sentimientos Públicos", 1100, 31.0, 7.0, 21.0, 17.0, 3.0, 3.0, NA, 1.0, 17.0, 10.0,
  "2025-04-29", "2025-04-30", "Circuitos", 1162, 28.0, 13.6, 33.8, 0.9, 2.8, 4.6, NA, 3.8, 9.3, 5.8,
  "2025-04-14", "2025-04-28", "Management & Fit", 800, 34.4, 8.7, 29.2, 10.3, 1.9, 4.1, NA, 3.8, 6.1, 5.2,
  "2025-04-16", "2025-04-21", "Giacobbe", 1500, 39.8, 5.7, 35.2, 5.9, 1.8, 4.3, NA, 1.7, 5.5, 4.6,
  
  # March 2025
  "2025-03-15", "2025-03-17", "Analogías", 2365, 27.5, 8.1, 33.3, NA, 4.3, 4.0, NA, NA, 22.8, 5.8,
  "2025-03-13", "2025-03-16", "Mercados & Estrategia", 1012, 39.5, 6.3, 36.3, 3.8, 1.3, 1.7, NA, 0.3, 10.8, 3.2,
  "2025-03-07", "2025-03-10", "Circuitos", 1282, 30.1, 10.8, 39.1, 0.5, 2.6, 4.8, NA, 3.7, 6.2, 9.0,
  "2025-02-28", "2025-03-03", "Giacobbe", 1500, 41.0, 11.6, 21.0, 7.8, 0.4, 2.3, NA, 2.4, 13.5, 20.0,
  
  # February 2025
  "2025-02-01", "2025-02-28", "RDT Consultores", 807, 31.5, 6.0, 25.5, 8.0, 2.3, 5.6, NA, 8.9, 12.2, 6.0,
  "2025-02-10", "2025-02-21", "Management & Fit", 800, 35.1, 8.3, 31.1, 6.8, 1.5, 5.5, NA, 2.2, 9.5, 4.0,
  
  # January 2025
  "2025-01-25", "2025-01-29", "Consultora de Imagen y Gestión Política", 1200, 34.0, 11.5, 26.0, 5.5, NA, 8.5, NA, 2.2, 5.0, 8.0,
  "2025-01-10", "2025-01-21", "Management & Fit", 800, 38.7, 7.0, 30.7, 8.0, 0.9, 3.8, NA, 3.2, 7.8, 8.0,
  "2025-01-06", "2025-01-12", "Pulso Research", 812, 33.9, 9.0, 21.2, 6.5, 1.8, 3.6, NA, 5.9, 18.1, 12.7
) %>%
  mutate(
    # Convert dates
    fecha_inicio = ymd(fecha_inicio),
    fecha_fin = ymd(fecha_fin),
    fecha_media = fecha_inicio + (fecha_fin - fecha_inicio) / 2,
    
    # Create combined LLA+PRO column (when they go together)
    LLA_PRO = case_when(
      !is.na(PRO) ~ LLA + PRO,
      TRUE ~ LLA
    ),
    
    # Add month for grouping
    mes = floor_date(fecha_media, "month")
  )

# Print summary
print(encuestas_pba_2025)
cat("\n=== RESUMEN ===\n")
cat("Total de encuestas:", nrow(encuestas_pba_2025), "\n")
cat("Período:", min(encuestas_pba_2025$fecha_inicio, na.rm = TRUE), "a", 
    max(encuestas_pba_2025$fecha_fin, na.rm = TRUE), "\n")
cat("Encuestadoras:", length(unique(encuestas_pba_2025$encuestadora)), "\n")

# Create a long format for easier plotting
encuestas_long <- encuestas_pba_2025 %>%
  select(fecha_media, encuestadora, muestra, LLA, PRO, UxP, PF, UCR, FIT, LLA_PRO) %>%
  pivot_longer(
    cols = c(LLA, PRO, UxP, PF, UCR, FIT, LLA_PRO),
    names_to = "partido",
    values_to = "porcentaje"
  ) %>%
  filter(!is.na(porcentaje))

# Save both datasets
save(encuestas_pba_2025, encuestas_long, file = "encuestas_pba_2025.RData")

cat("\n✓ Data saved to 'encuestas_pba_2025.RData'\n")
cat("✓ Two dataframes created:\n")
cat("  - encuestas_pba_2025 (wide format)\n")
cat("  - encuestas_long (long format for ggplot2)\n")
