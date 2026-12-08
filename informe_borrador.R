library(tidyverse)
library(sf)
library(gt)
library(gtExtras)

df_euro <- read_csv("./datos/eurostat_deuda.csv")
geometrias_europa <- read_rds("./datos/geometrias_europa.rds")
paises_fondo <- read_rds("./datos/paises_fondo.rds")

df <- df_euro %>%
  filter(sector == "General government",
         na_item == "Government consolidated gross debt",
         unit == "Percentage of gross domestic product (GDP)")

#Mapa deuda actual


df_deuda <- df %>%
  filter(str_length(geo) == 2, year ==2025)
         

df_mapa <- left_join(geometrias_europa,df_deuda, by = "geo")

mapa1<- df_mapa%>%
  ggplot() +
  geom_sf(data = paises_fondo, fill = "grey90", color = "white", linewidth = 0.2) +
  geom_sf(aes(fill=valor),color = "white")+
  coord_sf(xlim = c(-25, 45), ylim = c(34, 72)) +
  scale_fill_steps2(breaks = c(30,60,90,120),limits = c(0,150),midpoint = 60, low = "#085",
                       mid = "#ffffbf", high = "#a50f15",na.value = "grey90") +
  labs(title = "El sur, el más endeudado",
       subtitle = "Deuda pública en % del PIB(2025). Límite de Maastricht(60%)",
       fill = "% del PIB",
       caption = "Fuente: Eurostat (gov_10dd_edpt1)") +
  theme_void() +
  theme(plot.title = element_text(face = "bold"))

mapa1

#Mapa múltiple deuda

df_deuda2 <- df %>%filter(str_length(geo)==2,
                          year %in% c(2007,2012,2020,2025))
  
df_mapa2 <- inner_join(geometrias_europa,df_deuda2, by = "geo")

mapa2 <- df_mapa2%>%
  ggplot() +
  geom_sf(data = paises_fondo, fill = "grey90", color = "white", linewidth = 0.2) +
  geom_sf(aes(fill=valor),color = "white")+
  coord_sf(xlim = c(-25, 45), ylim = c(34, 72)) +
  scale_fill_steps2(breaks = c(30,60,90,120),limits = c(0,150),midpoint = 60, low = "#085",
                    mid = "#ffffbf", high = "#a50f15",na.value = "grey90") +
  facet_wrap(vars(year), ncol = 2) +
  labs(title = "La crisis de 2008 y el COVID disparan la deuda",
       subtitle = "Deuda pública en % del PIB(2007-2025). Límite de Maastricht(60%)",
       fill = "% del PIB",
       caption = "Fuente: Eurostat (gov_10dd_edpt1)") +
  theme_void() +
  theme(plot.title = element_text(face = "bold"))

##| fig-height: #| fig-width:

mapa2

#Gráfico evolución e impacto crisis


df_evol <- df %>%
  filter(geo %in% c("EU27_2020", "EA20"),
         year >= 2000) %>%
  mutate(geo = if_else(geo == "EU27_2020",
                       "UE", "Zona Euro"))

df_evol_ult <- df_evol %>%
  filter(year == max(year))

gr_evol <- df_evol%>%
  ggplot(aes(x = year, y = valor, color = geo)) +
  annotate("rect", xmin = 2008, xmax = 2013, ymin = -Inf,
           ymax = Inf, alpha = 0.15, fill = "grey") +
  annotate("rect", xmin = 2020, xmax = 2023, ymin = -Inf,
           ymax = Inf, alpha = 0.15, fill = "grey") +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 60, linetype = "dashed") +
  geom_text(data = df_evol_ult, aes(label = geo), hjust = 0,nudge_x= 0.4, size = 3.5) +
  scale_x_continuous(breaks = seq(2000, 2025, by = 5),
                     expand = expansion(mult = c(0.02, 0.18)))+
  scale_y_continuous(labels = scales::label_number(suffix = " %")) +
  scale_color_manual(values = c("#7A1F2B", "#2c3e50")) +
  annotate("text", x = 2010.5, y = 102, label = "Crisis financiera", color = "grey30")+
  annotate("text", x = 2021.5, y = 102, label = "COVID", color = "grey30")+
  labs ( title = "Impacto de la crisis y el COVID",
         subtitle = "Evolución de la deuda pública en % del PIB de la UE y la Zona Euro, 2000-2025",
         caption = "Línea discontinua: límite de Maastricht (60 %). Fuente: Eurostat (gov_10dd_edpt1)",   
         x= NULL,
         y= NULL,
         color = NULL) +
  theme_minimal() +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold"))

#Tabla conclusiva

df_tabla <- df %>%
  filter (str_length(geo) == 2,
                    year %in% c(2007,2025)) %>%
  pivot_wider(names_from = year, names_prefix = "deuda_",
              values_from = valor) %>%
  mutate(Variación = deuda_2025 - deuda_2007,
         Maastricht = ifelse(deuda_2025<= 60, "✓","✗"),
         Bandera = recode(geo, EL = "GR")) %>%
  select(geo, pais, deuda_2025, deuda_2007,Variación,Maastricht,Bandera)

tabla_minigraf <- df %>%
  arrange(year) %>%
  group_by(geo) %>%
  summarise(evolucion = list(valor))

df_tabla2 <- left_join(df_tabla,tabla_minigraf,by = "geo")

df_tabla2 %>%
  gt() %>%
  fmt_flag(columns = Bandera) %>%
  fmt_number(columns = c(deuda_2007, deuda_2025),pattern = "{x} %")%>%
  cols_label(pais = "País", deuda_2025= "Deuda 2025", deuda_2007= "Deuda 2007",Bandera="")%>%
  tab_header(title= "Deuda pública por país") %>%
  tab_source_note("Fuente: Eurostat (gov_10dd_edpt1)") %>%
  gt_plt_sparkline(column = evolucion) %>%
  tab_style(style = cell_fill(color = "grey90"),
            locations = cells_body(rows  = geo =="ES"))%>%
  data_color(columns = deuda_2025, method = "bin",
              bins = c(0, 30, 60, 90, 120, 150),
              palette = c("darkgreen", "lightgreen", "lightyellow", "orange", "firebrick"))

  
           

