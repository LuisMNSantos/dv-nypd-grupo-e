# ==============================================================================
# code.R — 4 Cores Pastel Estritas + Todos os Gráficos Interativos
# ==============================================================================
# Lê data/nypd_2020_2026.rds (ou o ficheiro na pasta atual, no Colab), cria os 21 gráficos
# plotly e grava app/app_bundle.rds (ou app_bundle.rds na pasta atual, no Colab).

# TRUE: grava também cada gráfico em PNG (ggplot estático, com subtítulo e fonte) em fig/
#       (ou na pasta atual, no Colab). FALSE: não grava imagens.
GUARDAR_FIGURAS <- FALSE

library(ggplot2)
library(dplyr)
library(scales)
library(stringr)
library(tidyr)
library(lubridate)
library(plotly)

invisible(Sys.setlocale("LC_TIME", "C"))

to_atomic_chr <- function(x) {
  if (is.list(x)) {
    vapply(x, function(el) if (length(el) == 0) NA_character_ else as.character(el[1]), character(1))
  } else {
    as.character(x)
  }
}

black_friday_date <- function(yr) {
  nov_1 <- as.Date(sprintf("%d-11-01", yr))
  wday_nov1 <- as.integer(format(nov_1, "%u"))
  first_thu <- nov_1 + ((4 - wday_nov1) %% 7)
  fourth_thu <- first_thu + 21
  fourth_thu + 1
}

data_file <- Filter(file.exists, c("nypd_2020_2026.rds", "../data/nypd_2020_2026.rds", "data/nypd_2020_2026.rds"))[1]
if (is.na(data_file)) stop("nypd_2020_2026.rds not found. Put it in the data/ folder (next to R/ and app/) or in the working directory.")
fig_dir <- if (dir.exists("../fig")) "../fig/" else ""   # onde gravar os PNG, se GUARDAR_FIGURAS = TRUE
source_caption <- "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2020 to June 2026)"   # texto pedido pela UC
study_start <- as.Date("2020-01-01")
study_end   <- as.Date("2025-12-31")
num_fmt     <- label_number(big.mark = " ")
valid_age_groups <- c("<18", "18-24", "25-44", "45-64", "25-64", "65+")

# ------------------------------------------------------------------------------
# PALETA ESTRITA DE 4 CORES EM TONALIDADES PASTEL
# 1) Residencies  -> Verde pastel
# 2) Streets      -> Azul pastel
# 3) Chain stores -> Vermelho pastel
# 4) Parks        -> Cor-de-rosa pastel
# ------------------------------------------------------------------------------
pal_pastel <- list(
  # Verde pastel (Residencies)
  green_pale   = "#EBF5EE",
  green_light  = "#C8E6C9",
  green_soft   = "#A5D6A7",
  green_main   = "#88B89A",
  green_deep   = "#5A9270",
  
  # Azul pastel (Streets)
  blue_pale    = "#EBF2F8",
  blue_light   = "#CFE3F3",
  blue_mid     = "#A3C6E2",
  blue_main    = "#7EA6C8",
  blue_deep    = "#527FA6",
  
  # Vermelho pastel (Chain stores / Hospitality & Commercial)
  red_pale     = "#FBECEC",
  red_light    = "#F4C2C4",
  red_soft     = "#ECA2A6",
  red_main     = "#E38489",
  red_deep     = "#BD5B60",
  
  # Cor-de-rosa pastel (Parks / Public Spaces)
  pink_pale    = "#FCF0F6",
  pink_light   = "#F7D4E5",
  pink_soft    = "#F0B6D2",
  pink_main    = "#E89BC0",
  pink_deep    = "#C06F96",
  
  # Neutros suaves (apenas estrutura/texto)
  neutral_light = "#E2E8F0",
  neutral_mid   = "#CBD5E1",
  ink           = "#243447",
  muted         = "#5A6B7C",
  ref_line      = "#94A3B8"
)

ecosystem_cols <- c(
  "Residencies"                          = pal_pastel$green_main,
  "Streets"                              = pal_pastel$blue_main,
  "Hospitality and Commercial Buildings" = pal_pastel$red_main,
  "Public Spaces"                        = pal_pastel$pink_main
)

location_cols <- c(
  "Inside the building"  = pal_pastel$green_main,
  "Outside the building" = pal_pastel$green_light
)

theme_pastel <- function(base_size = 11.5) {
  theme_bw(base_size = base_size) +
    theme(
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      plot.title            = element_text(face = "bold", size = 13.5, colour = pal_pastel$ink, margin = margin(b = 3)),
      plot.subtitle         = element_text(size = 10, colour = pal_pastel$muted, margin = margin(b = 10)),
      plot.caption          = element_text(size = 8.5, colour = pal_pastel$muted, margin = margin(t = 8)),
      axis.title            = element_text(face = "bold", size = 10, colour = pal_pastel$ink),
      axis.text             = element_text(size = 9.5, colour = pal_pastel$ink),
      panel.grid.minor      = element_blank(),
      panel.grid.major.x    = element_line(colour = "#EEF2F6", linewidth = 0.4),
      panel.grid.major.y    = element_line(colour = "#EEF2F6", linewidth = 0.4),
      panel.border          = element_rect(colour = "#DCE3EA", fill = NA, linewidth = 0.7),
      strip.background      = element_rect(fill = "#F1F5F9", colour = "#DCE3EA", linewidth = 0.7),
      strip.text            = element_text(face = "bold", size = 10, colour = pal_pastel$ink),
      legend.position       = "bottom",
      legend.background     = element_rect(fill = "transparent", colour = NA),
      legend.key            = element_rect(fill = "transparent", colour = NA),
      legend.title          = element_text(face = "bold", size = 9.5, colour = pal_pastel$ink),
      legend.text           = element_text(size = 9, colour = pal_pastel$ink),
      plot.margin           = margin(10, 14, 8, 10)
    )
}

to_pastel_plotly <- function(p, source_id = NULL, legend_bottom = TRUE) {
  # o ggplotly não mostra o subtítulo nem a legenda (caption) do ggplot:
  # o subtítulo vai para o título e a fonte dos dados para uma nota por baixo do gráfico
  tit_linhas <- str_wrap(p$labels$title, width = 60)               # títulos longos em duas linhas
  n_linhas   <- length(strsplit(tit_linhas, "\n")[[1]])
  titulo <- paste0("<b>", gsub("\n", "<br>", tit_linhas), "</b>",
                   if (!is.null(p$labels$subtitle))
                     paste0("<br><span style='font-size:11px;color:", pal_pastel$muted, "'>", p$labels$subtitle, "</span>"))
  tem_facetas <- !inherits(p$facet, "FacetNull")                    # os rótulos das facetas ficam por cima do gráfico
  # o plotly ancora a 1.ª linha do título; as outras (2.ª linha e subtítulo) descem a partir dela,
  # por isso o espaço por baixo do título conta com elas
  pad_tit <- (if (tem_facetas) 30 else 10) + 20 * (n_linhas - 1) + (if (!is.null(p$labels$subtitle)) 16 else 0)
  m_top   <- pad_tit + 30
  m_bot <- if (legend_bottom) 115 else 80

  plt <- ggplotly(p, tooltip = "text", source = source_id) %>%
    layout(
      title = list(text = titulo, x = 0.01, xanchor = "left", xref = "container",   # desde a margem esquerda da figura
                   y = 1, yanchor = "bottom", yref = "paper", pad = list(b = pad_tit),   # logo acima do gráfico
                   font = list(size = 15, color = pal_pastel$ink)),
      hoverlabel = list(
        bgcolor = "#FFFFFF",
        bordercolor = "#DCE3EA",
        font = list(color = pal_pastel$ink, size = 12)
      ),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      clickmode = "event",
      margin = list(t = m_top, b = m_bot, l = 15, r = 15)
    ) %>%
    add_annotations(
      text = p$labels$caption, showarrow = FALSE,
      xref = "paper", yref = "paper", x = 1, y = 0, xanchor = "right", yanchor = "top",
      yshift = -(m_bot - if (legend_bottom) 44 else 24),               # no fundo, por cima da legenda
      font = list(size = 10, color = pal_pastel$muted)
    ) %>%
    config(
      displaylogo = FALSE,
      responsive = TRUE,
      modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d")
    )
  
  if (legend_bottom) {
    plt <- plt %>% layout(
      legend = list(orientation = "h", x = 0.5, xanchor = "center",
                    yref = "container", y = 0, yanchor = "bottom")   # no fundo da figura, qualquer que seja a altura
    )
  } else {
    plt <- plt %>% layout(showlegend = FALSE)   # estes gráficos não têm legenda no ggplot (o ggplotly mostrava-a na mesma)
  }
  if (!is.null(source_id)) {
    plt <- plotly::event_register(plt, "plotly_click")
  }
  if (GUARDAR_FIGURAS && !is.null(source_id)) {          # versão estática, com subtítulo e fonte
    ggsave(paste0(fig_dir, source_id, ".png"), p, width = 9, height = 5.5, dpi = 300)
  }
  plt
}

# ------------------------------------------------------------------------------
# LIMPEZA RÁPIDA (SÓ COLUNAS NECESSÁRIAS)
# ------------------------------------------------------------------------------
nypd_raw <- as.data.frame(readRDS(data_file))

# só as 15 colunas que os gráficos e a app usam (o ficheiro tem 39)
# - datas: occurred_on e reported_on (iguais a cmplnt_fr_dt e rpt_dt, mas já em formato Date)
# - hora: hour (já é um número de 0 a 23, sem valores em falta)
keep_cols <- c(
  "cmplnt_num", "report_year", "occurred_on", "reported_on", "hour",
  "prem_typ_desc", "ofns_desc", "pd_desc", "boro_nm", "parks_nm",
  "vic_sex", "susp_sex", "vic_age_group", "latitude", "longitude"
)

nypd <- nypd_raw[, keep_cols, drop = FALSE] %>%
  mutate(across(where(~ is.list(.x) || is.factor(.x)), to_atomic_chr)) %>%
  mutate(
    across(where(is.character), ~ {
      s <- str_squish(.x)
      s[s == "" | tolower(s) %in% c("(null)", "unknown")] <- NA_character_
      s
    })
  ) %>%
  { if ("cmplnt_num" %in% names(.)) distinct(., cmplnt_num, .keep_all = TRUE) else . }

rm(nypd_raw); gc()

nypd <- nypd %>%
  mutate(
    report_year   = suppressWarnings(as.numeric(report_year)),
    prem_typ_desc = str_to_upper(prem_typ_desc),
    ofns_desc     = str_to_upper(ofns_desc),
    pd_desc       = str_to_upper(pd_desc),
    boro_clean    = str_to_upper(boro_nm),
    parks_clean   = str_to_upper(parks_nm),
    vic_sex       = if_else(str_to_upper(vic_sex) %in% c("F", "M"), str_to_upper(vic_sex), NA_character_),
    susp_sex      = if_else(str_to_upper(susp_sex) %in% c("F", "M"), str_to_upper(susp_sex), NA_character_),
    vic_age_clean = if_else(str_to_upper(vic_age_group) %in% valid_age_groups, str_to_upper(vic_age_group), "Unknown"),
    event_date    = as.Date(occurred_on),    # data do incidente
    report_date   = as.Date(reported_on),    # data da queixa
    incident_date = coalesce(event_date, report_date),
    year          = year(incident_date),
    month_num     = month(incident_date),
    day_num       = day(incident_date),
    wday_lbl      = wday(incident_date, label = TRUE, abbr = TRUE, week_start = 1),
    wday_num      = wday(incident_date, week_start = 1),
    day_type      = if_else(wday_num %in% c(6, 7), "Weekend", "Weekdays"),
    hour_num      = if_else(hour >= 0 & hour <= 23, as.integer(hour), NA_integer_),
    season = factor(
      case_when(
        month_num %in% c(12, 1, 2)  ~ "Winter",
        month_num %in% c(3, 4, 5)   ~ "Spring",
        month_num %in% c(6, 7, 8)   ~ "Summer",
        month_num %in% c(9, 10, 11) ~ "Autumn",
        TRUE ~ NA_character_
      ),
      levels = c("Winter", "Spring", "Summer", "Autumn")
    ),
    offense_clean = str_replace(ofns_desc, "RELATED OF$", "RELATED OFFENSES"),
    crime_space   = case_when(
      prem_typ_desc %in% c("TRANSIT - NYC SUBWAY", "COMMERCIAL BUILDING", "PARK/PLAYGROUND", "PUBLIC SCHOOL") ~ "Public Spaces",
      prem_typ_desc %in% c("RESIDENCE - APT. HOUSE", "RESIDENCE - PUBLIC HOUSING", "RESIDENCE-HOUSE") ~ "Residencies",
      prem_typ_desc == "STREET" ~ "Streets",
      prem_typ_desc %in% c("CHAIN STORE", "DEPARTMENT STORE", "DRUG STORE", "GROCERY/BODEGA", "RESTAURANT/DINER", "BAR/NIGHT CLUB", "FAST FOOD", "HOTEL/MOTEL") ~ "Hospitality and Commercial Buildings",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(
    !is.na(report_year), report_year >= 2020, report_year < 2026,
    !is.na(incident_date), incident_date >= study_start, incident_date <= study_end,
    is.na(report_date) | is.na(event_date) | event_date <= report_date
  )

# ------------------------------------------------------------------------------
# 1. STREETS -> TONALIDADES DE AZUL PASTEL
# ------------------------------------------------------------------------------
st_base <- nypd %>%
  filter(
    prem_typ_desc == "STREET",
    event_date >= study_start,
    event_date <= study_end,
    is.na(report_date) | event_date <= report_date
  )

fm <- st_base %>%
  filter(vic_sex %in% c("F", "M")) %>%
  mutate(man = vic_sex == "M", ano = year(event_date))

sex_total <- fm %>%
  count(vic_sex) %>%
  mutate(
    sex   = factor(if_else(vic_sex == "M", "Men", "Women"), levels = c("Men", "Women")),
    share = n / sum(n)
  )

p_st_01 <- ggplot(
  sex_total,
  aes(
    x = sex, y = n, fill = sex, key = as.character(sex),
    text = paste0("Victim sex: ", sex, "<br>Complaints: ", num_fmt(n), "<br>Share: ", percent(share, accuracy = 0.1), "<br><i>Click to filter map</i>")
  )
) +
  geom_col(width = 0.52, show.legend = FALSE) +
  scale_fill_manual(values = c("Men" = pal_pastel$blue_main, "Women" = pal_pastel$blue_light)) +
  scale_y_continuous(labels = num_fmt, expand = expansion(mult = c(0, 0.16))) +
  labs(
    title = "1. Street crime victims: men lead overall volume",
    subtitle = "Click a bar to plot male or female victims on the map (2020–2025)",
    x = NULL, y = "Number of complaints", caption = source_caption
  ) +
  theme_pastel() + theme(panel.grid.major.x = element_blank())
fig_st_01_sex_total <- to_pastel_plotly(p_st_01, source_id = "st_01_sex_total", legend_bottom = FALSE)

top_inf <- fm %>%
  filter(!is.na(ofns_desc)) %>%
  count(ofns_desc, sort = TRUE) %>%
  slice_head(n = 9) %>%
  pull(ofns_desc)

sex_off <- fm %>%
  filter(ofns_desc %in% top_inf) %>%
  mutate(sex = if_else(man, "Men", "Women")) %>%
  count(ofns_desc, sex) %>%
  group_by(ofns_desc) %>%
  mutate(
    total     = sum(n),
    share     = n / total,
    men_share = sum(n[sex == "Men"]) / total,
    label     = paste0(ofns_desc, " (n=", num_fmt(total), ")")
  ) %>%
  ungroup() %>%
  mutate(sex = factor(sex, levels = c("Women", "Men")))

p_st_02 <- ggplot(
  sex_off,
  aes(
    x = share, y = reorder(label, men_share), fill = sex, key = ofns_desc,
    text = paste0("Offense: ", ofns_desc, "<br>Sex: ", sex, "<br>Share: ", percent(share, accuracy = 1), "<br><i>Click to plot this offense on map</i>")
  )
) +
  geom_col(width = 0.68) +
  geom_vline(xintercept = 0.5, linetype = "dashed", colour = pal_pastel$ref_line, linewidth = 0.65) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  scale_fill_manual(values = c("Men" = pal_pastel$blue_deep, "Women" = pal_pastel$blue_light), breaks = c("Men", "Women")) +
  labs(
    title = "2. Harassment 2 reverses the gender pattern on streets",
    subtitle = "Click any offense bar to isolate it on the map (dashed line: 50%)",
    x = "Share of complaints", y = NULL, fill = NULL, caption = source_caption
  ) +
  theme_pastel() + theme(panel.grid.major.y = element_blank())
fig_st_02_sex_off <- to_pastel_plotly(p_st_02, source_id = "st_02_sex_off")

har_clock <- fm %>%
  filter(grepl("HARRASSMENT 2", ofns_desc), !is.na(hour_num), !is.na(day_type)) %>%
  count(day_type, hour_num) %>%
  group_by(day_type) %>%
  mutate(share = n / sum(n)) %>%
  ungroup()

p_st_03 <- ggplot(
  har_clock,
  aes(
    x = hour_num, y = share, colour = day_type, group = day_type, key = day_type,
    text = paste0(day_type, "<br>Hour: ", sprintf("%02d:00", hour_num), "<br>Daily share: ", percent(share, accuracy = 0.1), "<br><i>Click to filter map by ", day_type, "</i>")
  )
) +
  geom_line(linewidth = 1.15) +
  geom_point(size = 2.4) +
  scale_x_continuous(breaks = seq(0, 23, by = 2), labels = paste0(sprintf("%02d", seq(0, 23, by = 2)), "h")) +
  scale_y_continuous(labels = percent_format(accuracy = 0.1), expand = expansion(mult = c(0.03, 0.12))) +
  scale_colour_manual(values = c("Weekdays" = pal_pastel$blue_deep, "Weekend" = pal_pastel$blue_mid)) +
  labs(
    title = "3. Street Harassment 2 follows the daytime; weekends shift later",
    subtitle = "Click a point to filter Weekdays vs. Weekend on the map",
    x = "Hour of day", y = "Share of daily complaints", colour = NULL, caption = source_caption
  ) +
  theme_pastel()
fig_st_03_har_clock <- to_pastel_plotly(p_st_03, source_id = "st_03_har_clock")

nomes_sex <- c("Male victims", "Female victims")
har_boro <- fm %>%
  filter(grepl("HARRASSMENT 2", ofns_desc), !is.na(boro_clean)) %>%
  mutate(
    sex  = factor(if_else(man, nomes_sex[1], nomes_sex[2]), levels = nomes_sex),
    boro = tools::toTitleCase(tolower(boro_clean))
  ) %>%
  count(sex, boro_clean, boro, name = "victims") %>%
  arrange(sex, victims) %>%
  mutate(key_y = factor(paste(sex, boro, sep = "|"), levels = unique(paste(sex, boro, sep = "|"))))

p_st_04 <- ggplot(
  har_boro,
  aes(
    x = victims, y = key_y, key = boro_clean,
    text = paste0(sex, "<br>Borough: ", boro, "<br>Complaints: ", num_fmt(victims), "<br><i>Click dot to zoom/filter borough</i>")
  )
) +
  geom_segment(aes(x = 0, xend = victims, yend = key_y), colour = pal_pastel$blue_mid, linewidth = 1.1) +
  geom_point(aes(fill = sex), shape = 21, size = 3.8, colour = pal_pastel$blue_deep) +
  facet_wrap(~sex, scales = "free_y") +
  scale_y_discrete(labels = function(x) sub("^.*\\|", "", x)) +
  scale_x_continuous(labels = num_fmt, limits = c(0, NA), expand = expansion(mult = c(0, 0.2))) +
  scale_fill_manual(values = c("Male victims" = pal_pastel$blue_deep, "Female victims" = pal_pastel$blue_light), guide = "none") +
  labs(
    title = "4. Street Harassment 2 across boroughs by victim sex",
    subtitle = "Click a borough point to filter the map to that borough",
    x = "Number of complaints", y = NULL, caption = source_caption
  ) +
  theme_pastel() + theme(panel.grid.major.y = element_blank())
fig_st_04_har_boro <- to_pastel_plotly(p_st_04, source_id = "st_04_har_boro", legend_bottom = FALSE)

sus_sum <- fm %>%
  filter(grepl("HARRASSMENT 2", ofns_desc)) %>%
  mutate(
    victim  = if_else(man, "Male victims", "Female victims"),
    suspect = case_when(susp_sex == "M" ~ "Man", susp_sex == "F" ~ "Woman", TRUE ~ "Unknown")
  ) %>%
  count(victim, suspect) %>%
  group_by(victim) %>%
  mutate(total = sum(n), share = n / total) %>%
  ungroup() %>%
  mutate(lab = paste0(victim, "\n(n=", num_fmt(total), ")"))

ordem_lab <- sus_sum %>% distinct(victim, lab) %>% arrange(desc(victim)) %>% pull(lab)

p_st_05 <- ggplot(
  sus_sum,
  aes(
    x = share, y = factor(lab, levels = ordem_lab),
    fill = factor(suspect, levels = c("Unknown", "Woman", "Man")),
    key = suspect,
    text = paste0(victim, "<br>Suspect: ", suspect, "<br>Share: ", percent(share, accuracy = 1), " (n=", num_fmt(n), ")<br><i>Click to filter map by suspect</i>")
  )
) +
  geom_col(width = 0.58) +
  scale_x_continuous(labels = percent, expand = c(0, 0)) +
  scale_fill_manual(
    values = c("Man" = pal_pastel$blue_deep, "Woman" = pal_pastel$blue_main, "Unknown" = pal_pastel$blue_pale),
    breaks = c("Man", "Woman", "Unknown")
  ) +
  labs(
    title = "5. Recorded suspect sex in street Harassment 2",
    subtitle = "Click a segment (Man, Woman, Unknown) to filter the map",
    x = "Share of complaints", y = NULL, fill = "Suspect", caption = source_caption
  ) +
  theme_pastel() + theme(panel.grid.major.y = element_blank())
fig_st_05_suspect <- to_pastel_plotly(p_st_05, source_id = "st_05_suspect")

# ------------------------------------------------------------------------------
# 2. RESIDENCIES -> TONALIDADES DE VERDE PASTEL
# ------------------------------------------------------------------------------
resid_types <- c("RESIDENCE - APT. HOUSE", "RESIDENCE-HOUSE", "RESIDENCE - PUBLIC HOUSING")

label_pd <- function(x) {
  case_when(
    str_detect(x, regex("PACKAGE THEFT INSIDE", ignore_case = TRUE))  ~ "Package theft - inside building",
    str_detect(x, regex("PACKAGE THEFT OUTSIDE", ignore_case = TRUE)) ~ "Package theft - outside building",
    str_detect(x, regex("FROM BUILDING", ignore_case = TRUE))         ~ "From building (other)",
    str_detect(x, regex("OPEN AREAS", ignore_case = TRUE))            ~ "From open areas",
    str_detect(x, regex("FROM AUTO", ignore_case = TRUE))              ~ "From automobile",
    TRUE ~ str_to_title(x)
  )
}

res_full <- nypd %>%
  filter(prem_typ_desc %in% resid_types) %>%
  mutate(
    date = as.Date(coalesce(as.character(reported_on), as.character(incident_date))),
    year = year(date),
    mon  = month(date),
    day_num = day(date),
    month = factor(month.abb[mon], levels = month.abb),
    prem = recode(
      prem_typ_desc,
      "RESIDENCE - APT. HOUSE"     = "Apartment buildings",
      "RESIDENCE-HOUSE"            = "Houses",
      "RESIDENCE - PUBLIC HOUSING" = "Public housing"
    ),
    is_pkg = ofns_desc == "PETIT LARCENY" &
      coalesce(str_detect(pd_desc, regex("PACKAGE THEFT", ignore_case = TRUE)), FALSE),
    pkg_loc = case_when(
      !is_pkg ~ NA_character_,
      str_detect(pd_desc, regex("INSIDE", ignore_case = TRUE))  ~ "Inside the building",
      str_detect(pd_desc, regex("OUTSIDE", ignore_case = TRUE)) ~ "Outside the building",
      TRUE ~ NA_character_
    ),
    bf_date = black_friday_date(year),
    days_from_bf = as.numeric(date - bf_date)
  ) %>%
  filter(!is.na(date), year >= 2020, year <= 2025)

years_available <- sort(unique(res_full$year))
n_years <- max(1, length(years_available))
petit <- res_full %>% filter(ofns_desc == "PETIT LARCENY")
top4_res <- res_full %>% count(ofns_desc, sort = TRUE) %>% slice_head(n = 4) %>% pull(ofns_desc)

fig_res_01_top4 <- {
  d <- res_full %>%
    filter(ofns_desc %in% top4_res) %>%
    count(ofns_desc, mon) %>%
    complete(ofns_desc, mon = 1:12, fill = list(n = 0)) %>%
    mutate(
      month = factor(month.abb[mon], levels = month.abb),
      avg_per_year = n / n_years,
      offense = str_replace(ofns_desc, "RELATED OF$", "RELATED OFFENSES"),
      tooltip = paste0("Offense: ", offense, "<br>Month: ", month, "<br>Avg/year: ", round(avg_per_year, 1), "<br><i>Click point to filter offense</i>")
    )
  p <- ggplot(d, aes(month, avg_per_year, group = offense, colour = offense == "PETIT LARCENY", key = ofns_desc, text = tooltip)) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 2.3) +
    facet_wrap(~ offense, scales = "free_y") +
    scale_colour_manual(values = c("TRUE" = pal_pastel$green_deep, "FALSE" = pal_pastel$green_soft), guide = "none") +
    scale_y_continuous(labels = num_fmt) +
    labs(
      title = "1. Top 4 residential offenses: Petit Larceny rises in December",
      subtitle = "Click any point to isolate that offense on the map (2020–2025)",
      x = NULL, y = "Avg complaints / month", caption = source_caption
    ) +
    theme_pastel() + theme(axis.text.x = element_text(size = 8.5))
  to_pastel_plotly(p, source_id = "res_01_top4", legend_bottom = FALSE)
}

fig_res_02_top5_dec <- {
  d <- petit %>%
    filter(mon == 12, !is.na(pd_desc)) %>%
    count(pd_desc, sort = TRUE) %>%
    slice_head(n = 5) %>%
    mutate(
      is_pkg_type = str_detect(pd_desc, regex("PACKAGE THEFT", ignore_case = TRUE)),
      label = label_pd(pd_desc),
      tooltip = paste0("Type: ", label, "<br>December complaints: ", num_fmt(n), "<br><i>Click bar to filter map</i>")
    )
  p <- ggplot(d, aes(n, reorder(label, n), fill = is_pkg_type, key = pd_desc, text = tooltip)) +
    geom_col(width = 0.65) +
    scale_fill_manual(values = c("TRUE" = pal_pastel$green_main, "FALSE" = pal_pastel$green_light), guide = "none") +
    scale_x_continuous(labels = num_fmt, expand = expansion(mult = c(0, 0.14))) +
    labs(
      title = "2. Package theft drives the December Petit Larceny lift",
      subtitle = "Click a bar to plot that specific December subcategory on the map",
      x = "December complaints", y = NULL, caption = source_caption
    ) +
    theme_pastel() + theme(panel.grid.major.y = element_blank())
  to_pastel_plotly(p, source_id = "res_02_top5_dec", legend_bottom = FALSE)
}

win_levels <- c(
  "Early-Mid Nov (1–20)",
  "Pre-Black Friday (Nov 21 to BF-1)",
  "Black Friday & Early Dec (BF to Dec 10)",
  "Mid-December Surge (Dec 11–20)",
  "Pre-Christmas (Dec 21–25)",
  "Post-Christmas / Year-End (Dec 26–31)",
  "January (Jan 1–31)"
)
assign_bf_win <- function(mon_v, day_v, diff_bf) {
  case_when(
    mon_v == 11 & day_v <= 20 ~ "Early-Mid Nov (1–20)",
    mon_v == 11 & diff_bf < 0 ~ "Pre-Black Friday (Nov 21 to BF-1)",
    (mon_v == 11 & diff_bf >= 0) | (mon_v == 12 & day_v <= 10) ~ "Black Friday & Early Dec (BF to Dec 10)",
    mon_v == 12 & day_v %in% 11:20 ~ "Mid-December Surge (Dec 11–20)",
    mon_v == 12 & day_v %in% 21:25 ~ "Pre-Christmas (Dec 21–25)",
    mon_v == 12 & day_v >= 26 ~ "Post-Christmas / Year-End (Dec 26–31)",
    mon_v == 1 ~ "January (Jan 1–31)",
    TRUE ~ NA_character_
  )
}

fig_res_03_zoom_bf <- {
  win_days_lookup <- res_full %>%
    distinct(year, date, mon, day_num, days_from_bf) %>%
    filter(mon %in% c(11, 12, 1)) %>%
    mutate(win = assign_bf_win(mon, day_num, days_from_bf)) %>%
    filter(!is.na(win)) %>%
    count(win, name = "total_window_days")
  
  d <- res_full %>%
    filter(is_pkg, mon %in% c(11, 12, 1)) %>%
    mutate(win = assign_bf_win(mon, day_num, days_from_bf)) %>%
    filter(!is.na(win)) %>%
    count(win, name = "n") %>%
    left_join(win_days_lookup, by = "win") %>%
    mutate(
      win_chr = win,
      win = factor(win, levels = win_levels),
      daily_avg = n / total_window_days,
      is_peak = win_chr %in% c("Black Friday & Early Dec (BF to Dec 10)", "Mid-December Surge (Dec 11–20)", "Pre-Christmas (Dec 21–25)"),
      tooltip = paste0("Window: ", win_chr, "<br>Daily avg: ", round(daily_avg, 1), " thefts/day<br><i>Click bar to filter this window on map</i>")
    ) %>%
    arrange(win)
  
  p <- ggplot(d, aes(win, daily_avg, fill = is_peak, key = win_chr, text = tooltip)) +
    geom_col(width = 0.64) +
    scale_fill_manual(values = c("TRUE" = pal_pastel$green_main, "FALSE" = pal_pastel$green_light), guide = "none") +
    scale_y_continuous(labels = num_fmt, expand = expansion(mult = c(0, 0.14))) +
    labs(
      title = "3. Daily package thefts peak between Black Friday and Christmas",
      subtitle = "Click a shopping window bar to filter the map",
      x = NULL, y = "Avg thefts / day", caption = source_caption
    ) +
    theme_pastel() + theme(axis.text.x = element_text(angle = 22, hjust = 1, size = 8.5))
  to_pastel_plotly(p, source_id = "res_03_zoom_bf", legend_bottom = FALSE)
}

fig_res_04_inout <- {
  d <- res_full %>%
    filter(is_pkg, !is.na(pkg_loc)) %>%
    count(prem, pkg_loc) %>%
    group_by(prem) %>%
    mutate(
      p = n / sum(n),
      total = sum(n),
      prem_label = paste0(prem, "\n(n=", num_fmt(total), ")"),
      tooltip = paste0("Residence: ", prem, "<br>Location: ", pkg_loc, "<br>Share: ", percent(p, accuracy = 0.1), "<br><i>Click to filter residence type</i>")
    ) %>%
    ungroup()
  p <- ggplot(d, aes(prem_label, p, fill = pkg_loc, key = prem, text = tooltip)) +
    geom_col(width = 0.62) +
    scale_fill_manual(values = location_cols) +
    scale_y_continuous(labels = percent, expand = c(0, 0)) +
    coord_flip() +
    labs(
      title = "4. Inside vs. outside package theft by building type",
      subtitle = "Click a bar to filter the map by residence type (2020–2025)",
      x = NULL, y = "Share of incidents", fill = NULL, caption = source_caption
    ) +
    theme_pastel() + theme(panel.grid.major.y = element_blank())
  to_pastel_plotly(p, source_id = "res_04_inout")
}

fig_res_05_boro_cmp <- {
  apt_house_df <- res_full %>%
    filter(!is.na(boro_clean), prem %in% c("Apartment buildings", "Houses")) %>%
    count(boro_clean, prem) %>%
    group_by(boro_clean) %>%
    mutate(total_ah = sum(n), share_ah = n / total_ah) %>%
    ungroup()
  
  boro_order <- apt_house_df %>%
    filter(prem == "Apartment buildings") %>%
    arrange(desc(share_ah)) %>%
    pull(boro_clean)
  
  panel_left <- apt_house_df %>%
    mutate(
      boro_nm = factor(boro_clean, levels = boro_order),
      panel = "Apartments vs. houses share",
      category = prem,
      value = share_ah,
      tooltip = paste0("Borough: ", boro_clean, "<br>Type: ", prem, "<br>Share: ", percent(share_ah, accuracy = 0.1), "<br><i>Click to filter borough</i>")
    ) %>%
    select(boro_clean, boro_nm, panel, category, value, tooltip)
  
  panel_right <- res_full %>%
    filter(is_pkg, !is.na(pkg_loc), !is.na(boro_clean)) %>%
    count(boro_clean, pkg_loc) %>%
    group_by(boro_clean) %>%
    mutate(
      total_loc = sum(n),
      share_loc = n / total_loc,
      boro_nm = factor(boro_clean, levels = boro_order),
      panel = "Package theft location (inside vs. outside)",
      category = pkg_loc,
      value = share_loc,
      tooltip = paste0("Borough: ", boro_clean, "<br>Location: ", pkg_loc, "<br>Share: ", percent(share_loc, accuracy = 0.1), "<br><i>Click to filter borough</i>")
    ) %>%
    ungroup() %>%
    select(boro_clean, boro_nm, panel, category, value, tooltip)
  
  d_all <- bind_rows(panel_left, panel_right)
  cols_combined <- c(
    "Apartment buildings"  = pal_pastel$green_main,
    "Houses"               = pal_pastel$green_light,
    "Inside the building"  = pal_pastel$green_deep,
    "Outside the building" = pal_pastel$green_soft
  )
  
  p <- ggplot(d_all, aes(boro_nm, value, fill = category, key = boro_clean, text = tooltip)) +
    geom_col(position = "stack", width = 0.68) +
    facet_wrap(~ panel, ncol = 2) +
    scale_fill_manual(values = cols_combined) +
    scale_y_continuous(labels = percent, expand = c(0, 0)) +
    labs(
      title = "5. Borough housing mix aligns with indoor vs. outdoor theft",
      subtitle = "Click any borough bar to filter the map to that borough",
      x = NULL, y = "Share", fill = NULL, caption = source_caption
    ) +
    theme_pastel() + theme(axis.text.x = element_text(angle = 22, hjust = 1, size = 8.5))
  to_pastel_plotly(p, source_id = "res_05_boro_cmp")
}

# ------------------------------------------------------------------------------
# 3. PARKS / PUBLIC SPACES -> TONALIDADES DE COR-DE-ROSA PASTEL
# ------------------------------------------------------------------------------
nypd_pbl_spc <- nypd %>%
  filter(
    prem_typ_desc %in% c("TRANSIT - NYC SUBWAY", "COMMERCIAL BUILDING", "PARK/PLAYGROUND", "PUBLIC SCHOOL"),
    !is.na(season)
  )

fig_pbl_01_season <- {
  crime_season <- nypd_pbl_spc %>%
    count(prem_typ_desc, season) %>%
    group_by(prem_typ_desc) %>%
    mutate(percentage = n / sum(n) * 100) %>%
    ungroup()
  
  p <- ggplot(
    crime_season,
    aes(
      x = season, y = prem_typ_desc, fill = percentage, key = prem_typ_desc,
      text = paste0("Space: ", prem_typ_desc, "<br>Season: ", season, "<br>Share: ", round(percentage, 1), "%<br><i>Click tile to filter this space</i>")
    )
  ) +
    geom_tile(colour = "#FFFFFF", linewidth = 0.8) +
    geom_text(aes(label = paste0(round(percentage, 1), "%")), size = 3.2, colour = pal_pastel$ink) +
    scale_fill_gradient(low = pal_pastel$pink_pale, high = pal_pastel$pink_main, name = "Share (%)") +
    labs(
      title = "1. Seasonal share of complaints across public spaces",
      subtitle = "Click any tile to isolate that public space type on the map",
      x = NULL, y = NULL, caption = source_caption
    ) +
    theme_pastel() + theme(panel.grid = element_blank())
  to_pastel_plotly(p, source_id = "pbl_01_season")
}

fig_pbl_02_parks_jump <- {
  park_season_counts <- nypd_pbl_spc %>%
    filter(prem_typ_desc == "PARK/PLAYGROUND", season %in% c("Winter", "Summer"), !is.na(parks_clean)) %>%
    count(parks_clean, season) %>%
    complete(parks_clean, season = c("Winter", "Summer"), fill = list(n = 0)) %>%
    pivot_wider(names_from = season, values_from = n, values_fill = 0) %>%
    mutate(difference = Summer - Winter) %>%
    arrange(desc(difference)) %>%
    slice_head(n = 10) %>%
    arrange(difference) %>%
    mutate(parks_str = parks_clean, parks_clean = factor(parks_clean, levels = parks_clean))
  
  p <- ggplot(park_season_counts, aes(y = parks_clean, key = parks_str)) +
    geom_segment(aes(x = Winter, xend = Summer, yend = parks_clean), colour = pal_pastel$pink_light, linewidth = 1.1) +
    geom_point(aes(x = Winter, colour = "Winter", text = paste0("Park: ", parks_str, "<br>Winter: ", Winter, "<br>Summer: ", Summer, "<br><i>Click to plot this park</i>")), size = 3.4) +
    geom_point(aes(x = Summer, colour = "Summer", text = paste0("Park: ", parks_str, "<br>Winter: ", Winter, "<br>Summer: ", Summer, "<br><i>Click to plot this park</i>")), size = 3.4) +
    scale_colour_manual(values = c("Winter" = pal_pastel$pink_light, "Summer" = pal_pastel$pink_deep)) +
    scale_x_continuous(labels = num_fmt) +
    labs(
      title = "2. Winter vs. summer complaints in top 10 parks",
      subtitle = "Click a park point to zoom into that park on the map",
      x = "Number of complaints", y = NULL, colour = NULL, caption = source_caption
    ) +
    theme_pastel() + theme(panel.grid.major.y = element_blank())
  to_pastel_plotly(p, source_id = "pbl_02_parks_jump")
}

fig_pbl_03_wsp_offences <- {
  washington_crime_counts <- nypd_pbl_spc %>%
    filter(parks_clean == "WASHINGTON SQUARE PARK", season %in% c("Winter", "Summer"), !is.na(ofns_desc)) %>%
    count(ofns_desc, season) %>%
    pivot_wider(names_from = season, values_from = n, values_fill = 0) %>%
    mutate(increase = Summer - Winter) %>%
    arrange(desc(increase)) %>%
    slice_head(n = 10) %>%
    arrange(increase) %>%
    mutate(ofns_str = ofns_desc, ofns_desc = factor(ofns_desc, levels = ofns_desc))
  
  p <- ggplot(washington_crime_counts, aes(y = ofns_desc, key = ofns_str)) +
    geom_segment(aes(x = Winter, xend = Summer, yend = ofns_desc), colour = pal_pastel$pink_light, linewidth = 1.1) +
    geom_point(aes(x = Winter, colour = "Winter", text = paste0("Offense: ", ofns_str, "<br>Winter: ", Winter, "<br>Summer: ", Summer, "<br><i>Click to filter offense</i>")), size = 3.4) +
    geom_point(aes(x = Summer, colour = "Summer", text = paste0("Offense: ", ofns_str, "<br>Winter: ", Winter, "<br>Summer: ", Summer, "<br><i>Click to filter offense</i>")), size = 3.4) +
    scale_colour_manual(values = c("Winter" = pal_pastel$pink_light, "Summer" = pal_pastel$pink_deep)) +
    scale_x_continuous(labels = num_fmt) +
    labs(
      title = "3. Washington Square Park: winter vs. summer offenses",
      subtitle = "Click an offense point to filter Washington Square Park on the map",
      x = "Number of complaints", y = NULL, colour = NULL, caption = source_caption
    ) +
    theme_pastel() + theme(panel.grid.major.y = element_blank())
  to_pastel_plotly(p, source_id = "pbl_03_wsp_offences")
}

fig_pbl_04_wsp_time <- {
  grand_larceny_time <- nypd_pbl_spc %>%
    filter(
      prem_typ_desc == "PARK/PLAYGROUND",
      parks_clean == "WASHINGTON SQUARE PARK",
      ofns_desc == "GRAND LARCENY",
      season == "Summer",
      !is.na(wday_lbl),
      !is.na(hour_num),
      hour_num %in% 0:23
    ) %>%
    mutate(
      time_period = factor(
        case_when(
          hour_num >= 6  & hour_num < 12 ~ "Morning",
          hour_num >= 12 & hour_num < 18 ~ "Afternoon",
          hour_num >= 18                 ~ "Evening",
          TRUE                           ~ "Night"
        ),
        levels = c("Morning", "Afternoon", "Evening", "Night")
      )
    )
  
  weekday_time <- grand_larceny_time %>%
    count(wday_lbl, time_period) %>%
    complete(wday_lbl, time_period, fill = list(n = 0)) %>%
    mutate(time_str = as.character(time_period))
  
  p <- ggplot(
    weekday_time,
    aes(x = time_period, y = wday_lbl, fill = n, key = time_str,
        text = paste0("Day: ", wday_lbl, "<br>Period: ", time_str, "<br>Complaints: ", n, "<br><i>Click tile to filter ", time_str, "</i>"))
  ) +
    geom_tile(colour = "#FFFFFF", linewidth = 0.7) +
    geom_text(aes(label = n), size = 3.2, colour = pal_pastel$ink) +
    scale_fill_gradient(low = pal_pastel$pink_pale, high = pal_pastel$pink_main, name = "Complaints") +
    labs(
      title = "4. Summer Grand Larceny by day and time period",
      subtitle = "Click a time-of-day tile to filter Washington Square Park on the map",
      x = NULL, y = NULL, caption = source_caption
    ) +
    theme_pastel() + theme(panel.grid = element_blank())
  to_pastel_plotly(p, source_id = "pbl_04_wsp_time")
}

fig_pbl_05_wsp_age <- {
  grand_larceny_age_pd <- nypd_pbl_spc %>%
    filter(
      prem_typ_desc == "PARK/PLAYGROUND",
      parks_clean == "WASHINGTON SQUARE PARK",
      ofns_desc == "GRAND LARCENY",
      vic_age_clean %in% valid_age_groups,
      season == "Summer",
      !is.na(pd_desc)
    ) %>%
    count(pd_desc, vic_age_clean)
  
  top_3_pd <- grand_larceny_age_pd %>%
    group_by(pd_desc) %>%
    summarise(total = sum(n), .groups = "drop") %>%
    slice_max(total, n = 3, with_ties = FALSE) %>%
    pull(pd_desc)
  
  grand_larceny_age_pd_top3 <- grand_larceny_age_pd %>%
    filter(pd_desc %in% top_3_pd)
  
  p <- ggplot(
    grand_larceny_age_pd_top3,
    aes(
      x = vic_age_clean, y = n, fill = pd_desc, key = vic_age_clean,
      text = paste0("Classification: ", pd_desc, "<br>Age group: ", vic_age_clean, "<br>Complaints: ", n, "<br><i>Click bar to filter age group</i>")
    )
  ) +
    geom_col(position = position_dodge(width = 0.75), width = 0.65) +
    scale_fill_manual(values = c(pal_pastel$pink_deep, pal_pastel$pink_main, pal_pastel$pink_light)) +
    scale_y_continuous(labels = num_fmt, expand = expansion(mult = c(0, 0.12))) +
    labs(
      title = "5. Summer Grand Larceny by victim age group",
      subtitle = "Click an age-group bar to filter Washington Square Park on the map",
      x = "Victim age group", y = "Number of complaints", fill = NULL, caption = source_caption
    ) +
    theme_pastel() + theme(panel.grid.major.x = element_blank())
  to_pastel_plotly(p, source_id = "pbl_05_wsp_age")
}

# ------------------------------------------------------------------------------
# 4. CHAIN STORES / HOSPITALITY & COMMERCIAL -> TONALIDADES DE VERMELHO PASTEL
# ------------------------------------------------------------------------------
commercial_premises <- c(
  "CHAIN STORE", "DEPARTMENT STORE", "GROCERY/BODEGA", "RESTAURANT/DINER",
  "CLOTHING/BOUTIQUE", "BAR/NIGHT CLUB", "FAST FOOD", "HOTEL/MOTEL"
)

hosp_base <- nypd %>%
  mutate(
    prem_clean = prem_typ_desc,
    victim_profile = if_else(
      vic_age_clean == "Unknown" | is.na(vic_sex),
      "Entity / Unknown (Property Offenses)",
      "Individual Victim (Interpersonal Offenses)"
    )
  ) %>%
  filter(prem_clean %in% commercial_premises)

prem_summary <- hosp_base %>% count(prem_clean)
p_hosp_01 <- ggplot(
  prem_summary,
  aes(
    x = reorder(prem_clean, n), y = n, fill = (n == max(n)), key = prem_clean,
    text = paste0("Premise: ", prem_clean, "<br>Complaints: ", num_fmt(n), "<br><i>Click bar to plot this premise</i>")
  )
) +
  geom_col(width = 0.65, show.legend = FALSE) +
  coord_flip() +
  scale_y_continuous(labels = num_fmt, expand = expansion(mult = c(0, 0.14))) +
  scale_fill_manual(values = c("FALSE" = pal_pastel$red_light, "TRUE" = pal_pastel$red_main)) +
  labs(
    title = "1. Complaints across commercial and hospitality venues",
    subtitle = "Click a venue bar to isolate it on the map (2020–2025)",
    x = NULL, y = "Number of complaints", caption = source_caption
  ) +
  theme_pastel() + theme(panel.grid.major.y = element_blank())
fig_hosp_01_prem <- to_pastel_plotly(p_hosp_01, source_id = "hosp_01_prem", legend_bottom = FALSE)

chain_vic_age_group <- hosp_base %>% filter(prem_clean == "CHAIN STORE") %>% count(vic_age_clean)
p_hosp_02 <- ggplot(
  chain_vic_age_group,
  aes(
    x = vic_age_clean, y = n, fill = (n == max(n)), key = vic_age_clean,
    text = paste0("Age group: ", vic_age_clean, "<br>Complaints: ", num_fmt(n), "<br><i>Click bar to filter age group</i>")
  )
) +
  geom_col(width = 0.62, show.legend = FALSE) +
  scale_y_continuous(labels = num_fmt, expand = expansion(mult = c(0, 0.14))) +
  scale_fill_manual(values = c("FALSE" = pal_pastel$red_light, "TRUE" = pal_pastel$red_main)) +
  labs(
    title = "2. Chain store complaints by recorded victim age group",
    subtitle = "Click an age-group bar to filter chain store complaints on the map",
    x = "Victim age group", y = "Number of complaints", caption = source_caption
  ) +
  theme_pastel() + theme(panel.grid.major.x = element_blank())
fig_hosp_02_age <- to_pastel_plotly(p_hosp_02, source_id = "hosp_02_age", legend_bottom = FALSE)

crimes_comp_plot <- hosp_base %>%
  filter(prem_clean == "CHAIN STORE", !is.na(ofns_desc)) %>%
  count(victim_profile, ofns_desc) %>%
  group_by(victim_profile) %>%
  slice_max(n, n = 5, with_ties = FALSE) %>%
  ungroup()

p_hosp_03 <- ggplot(
  crimes_comp_plot,
  aes(
    x = reorder(ofns_desc, n), y = n, fill = victim_profile, key = ofns_desc,
    text = paste0(victim_profile, "<br>Offense: ", ofns_desc, "<br>Complaints: ", num_fmt(n), "<br><i>Click bar to filter this offense</i>")
  )
) +
  geom_col(width = 0.64, show.legend = FALSE) +
  coord_flip() +
  facet_wrap(~ victim_profile, scales = "free_y", ncol = 1) +
  scale_y_continuous(labels = num_fmt, expand = expansion(mult = c(0, 0.15))) +
  scale_fill_manual(values = c(
    "Entity / Unknown (Property Offenses)" = pal_pastel$red_main,
    "Individual Victim (Interpersonal Offenses)" = pal_pastel$red_light
  )) +
  labs(
    title = "3. Top offenses in chain stores by victim profile",
    subtitle = "Click an offense bar to plot it on the map",
    x = NULL, y = "Number of complaints", caption = source_caption
  ) +
  theme_pastel() + theme(panel.grid.major.y = element_blank())
fig_hosp_03_offences <- to_pastel_plotly(p_hosp_03, source_id = "hosp_03_offences", legend_bottom = FALSE)

chain_temporal <- hosp_base %>% filter(prem_clean == "CHAIN STORE", !is.na(report_year)) %>% count(report_year, victim_profile)
p_hosp_04 <- ggplot(
  chain_temporal,
  aes(
    x = report_year, y = n, colour = victim_profile, key = as.character(report_year),
    text = paste0("Year: ", report_year, "<br>Profile: ", victim_profile, "<br>Complaints: ", num_fmt(n), "<br><i>Click point to filter year</i>")
  )
) +
  geom_line(linewidth = 1.15) +
  geom_point(size = 2.6) +
  scale_x_continuous(breaks = sort(unique(chain_temporal$report_year))) +
  scale_y_continuous(labels = num_fmt, expand = expansion(mult = c(0.03, 0.12))) +
  scale_colour_manual(values = c(
    "Entity / Unknown (Property Offenses)" = pal_pastel$red_deep,
    "Individual Victim (Interpersonal Offenses)" = pal_pastel$red_soft
  )) +
  labs(
    title = "4. Annual chain store trend by victim profile",
    subtitle = "Click a year point to plot that year's chain store complaints on the map",
    x = "Year", y = "Number of complaints", colour = NULL, caption = source_caption
  ) +
  theme_pastel()
fig_hosp_04_trend <- to_pastel_plotly(p_hosp_04, source_id = "hosp_04_trend")

chain_borough_comp <- hosp_base %>%
  filter(prem_clean == "CHAIN STORE", !is.na(boro_clean), !is.na(report_year)) %>%
  count(report_year, boro_clean, victim_profile)

boro_red_cols <- c(
  "MANHATTAN"     = pal_pastel$red_deep,
  "BROOKLYN"      = pal_pastel$red_main,
  "BRONX"         = pal_pastel$red_soft,
  "QUEENS"        = pal_pastel$red_light,
  "STATEN ISLAND" = pal_pastel$red_pale
)

p_hosp_05 <- ggplot(
  chain_borough_comp,
  aes(
    x = report_year, y = n, colour = boro_clean, key = boro_clean,
    text = paste0("Borough: ", boro_clean, "<br>Year: ", report_year, "<br>Complaints: ", num_fmt(n), "<br><i>Click point to filter borough</i>")
  )
) +
  geom_line(linewidth = 1.05) +
  geom_point(size = 2.3) +
  facet_wrap(~ victim_profile, scales = "free_y", ncol = 2) +
  scale_x_continuous(breaks = sort(unique(chain_borough_comp$report_year))) +
  scale_y_continuous(labels = num_fmt) +
  scale_colour_manual(values = boro_red_cols) +
  labs(
    title = "5. Chain store trends across boroughs",
    subtitle = "Click a borough point to zoom into that borough on the map",
    x = "Year", y = "Number of complaints", colour = NULL, caption = source_caption
  ) +
  theme_pastel() + theme(axis.text.x = element_text(angle = 30, hjust = 1, size = 8.5))
fig_hosp_05_boro_trend <- to_pastel_plotly(p_hosp_05, source_id = "hosp_05_boro_trend")

chain_season <- hosp_base %>%
  filter(prem_clean == "CHAIN STORE", !is.na(boro_clean), !is.na(season)) %>%
  count(boro_clean, season, victim_profile) %>%
  group_by(boro_clean, victim_profile) %>%
  mutate(percentage = n / sum(n) * 100, season_str = as.character(season)) %>%
  ungroup()

p_hosp_06 <- ggplot(
  chain_season,
  aes(
    x = season, y = boro_clean, fill = percentage, key = season_str,
    text = paste0("Borough: ", boro_clean, "<br>Season: ", season_str, "<br>Share: ", round(percentage, 1), "%<br><i>Click tile to filter season</i>")
  )
) +
  geom_tile(colour = "#FFFFFF", linewidth = 0.7) +
  geom_text(aes(label = paste0(round(percentage, 1), "%")), size = 3.0, colour = pal_pastel$ink) +
  facet_wrap(~ victim_profile, ncol = 1) +
  scale_fill_gradient(low = pal_pastel$red_pale, high = pal_pastel$red_main, name = "Share (%)") +
  labs(
    title = "6. Seasonal share of chain store complaints by borough",
    subtitle = "Click a season tile to filter chain store complaints on the map",
    x = NULL, y = NULL, caption = source_caption
  ) +
  theme_pastel() + theme(panel.grid = element_blank())
fig_hosp_06_season <- to_pastel_plotly(p_hosp_06, source_id = "hosp_06_season")

# ------------------------------------------------------------------------------
# EXPORTAÇÃO LEVE PARA A APP
# ------------------------------------------------------------------------------
all_plots <- list(
  st_01_sex_total     = fig_st_01_sex_total,
  st_02_sex_off       = fig_st_02_sex_off,
  st_03_har_clock     = fig_st_03_har_clock,
  st_04_har_boro      = fig_st_04_har_boro,
  st_05_suspect       = fig_st_05_suspect,
  
  res_01_top4         = fig_res_01_top4,
  res_02_top5_dec     = fig_res_02_top5_dec,
  res_03_zoom_bf      = fig_res_03_zoom_bf,
  res_04_inout        = fig_res_04_inout,
  res_05_boro_cmp     = fig_res_05_boro_cmp,
  
  pbl_01_season       = fig_pbl_01_season,
  pbl_02_parks_jump   = fig_pbl_02_parks_jump,
  pbl_03_wsp_offences = fig_pbl_03_wsp_offences,
  pbl_04_wsp_time     = fig_pbl_04_wsp_time,
  pbl_05_wsp_age      = fig_pbl_05_wsp_age,
  
  hosp_01_prem        = fig_hosp_01_prem,
  hosp_02_age         = fig_hosp_02_age,
  hosp_03_offences    = fig_hosp_03_offences,
  hosp_04_trend       = fig_hosp_04_trend,
  hosp_05_boro_trend  = fig_hosp_05_boro_trend,
  hosp_06_season      = fig_hosp_06_season
)

prep_map_df <- function(df) {
  df$.lat <- suppressWarnings(as.numeric(df$latitude))
  df$.lon <- suppressWarnings(as.numeric(df$longitude))
  keep <- intersect(names(df), c(
    ".lat", ".lon", "crime_space", "prem_typ_desc", "prem_clean", "offense_clean",
    "ofns_desc", "pd_desc", "boro_clean", "parks_clean", "season", "day_type",
    "hour_num", "vic_age_clean", "victim_profile", "report_year", "man", "susp_sex",
    "mon", "day_num", "days_from_bf", "prem", "is_pkg", "pkg_loc"
  ))
  df[, keep, drop = FALSE]
}

cap_rows <- function(df, max_n = 25000L) {
  if (nrow(df) <= max_n) return(df)
  set.seed(42)
  dplyr::slice_sample(df, n = max_n)
}

app_bundle <- list(
  all_plots    = all_plots,
  nypd_idx     = prep_map_df(nypd %>% filter(!is.na(crime_space))) %>% cap_rows(30000L),
  nypd_idx_cnt = nrow(nypd %>% filter(!is.na(crime_space))),
  idx_summary  = nypd %>%
    filter(!is.na(crime_space)) %>%
    count(crime_space, prem_typ_desc) %>%
    group_by(crime_space) %>% arrange(desc(n), .by_group = TRUE) %>%
    summarise(total = sum(n), premises = paste(head(prem_typ_desc, 6), collapse = "<br>"), .groups = "drop"),
  fm           = prep_map_df(fm) %>% cap_rows(25000L),
  res_full     = prep_map_df(res_full) %>% cap_rows(25000L),
  nypd_pbl_spc = prep_map_df(nypd_pbl_spc) %>% cap_rows(25000L),
  hosp_base    = prep_map_df(hosp_base) %>% cap_rows(25000L),
  top4_res     = top4_res,
  top_inf      = top_inf,
  valid_age_groups = valid_age_groups,
  location_cols = location_cols,
  kpis = list(
    res = {
      pk <- res_full %>% filter(is_pkg) %>% count(mon)
      paste0("+", percent(pk$n[pk$mon == 12] / mean(pk$n[pk$mon != 12]) - 1, accuracy = 1), " package thefts in December vs. Jan–Nov monthly average")
    },
    st = {
      h <- fm %>% filter(grepl("HARRASSMENT 2", ofns_desc))
      paste0(percent(mean(!h$man), accuracy = 1), " of street Harassment 2 victims are women")
    },
    pbl = {
      pk <- nypd_pbl_spc %>% filter(prem_typ_desc == "PARK/PLAYGROUND", season %in% c("Summer", "Winter")) %>% count(season)
      paste0(round(pk$n[pk$season == "Summer"] / pk$n[pk$season == "Winter"], 1), "× more park complaints in summer than in winter")
    },
    hosp = {
      ch <- hosp_base %>% filter(prem_clean == "CHAIN STORE")
      paste0(percent(mean(ch$vic_age_clean == "Unknown"), accuracy = 1), " of chain-store complaints have unknown victim age")
    }
  )
)

bundle_path <- if (dir.exists("../app")) "../app/app_bundle.rds" else "app_bundle.rds"
saveRDS(app_bundle, bundle_path, compress = "xz")
message("Pronto! 'app_bundle.rds' guardado com as 4 cores pastel e todos os gráficos interativos.")