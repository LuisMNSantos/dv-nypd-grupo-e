library(shiny); library(bslib); library(leaflet); library(plotly)
library(dplyr); library(tidyr); library(lubridate); library(scales); library(stringr)

bundle_file <- Filter(file.exists, c("app_bundle.rds", "app/app_bundle.rds"))[1]
if (is.na(bundle_file)) stop("app_bundle.rds not found. Run R/code.R once (it creates app/app_bundle.rds) and then run the app again.")
bundle <- readRDS(bundle_file)

all_plots        <- bundle$all_plots
nypd_idx         <- bundle$nypd_idx
nypd_idx_cnt     <- bundle$nypd_idx_cnt
idx_summary      <- bundle$idx_summary
fm               <- bundle$fm
res_full         <- bundle$res_full
nypd_pbl_spc     <- bundle$nypd_pbl_spc
hosp_base        <- bundle$hosp_base
top4_res         <- bundle$top4_res
top_inf          <- bundle$top_inf
valid_age_groups <- bundle$valid_age_groups
location_cols    <- bundle$location_cols
kpis             <- bundle$kpis

petit <- res_full %>% filter(ofns_desc == "PETIT LARCENY")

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

# ---- PALETA ESTRITA DE 4 CORES EM TONALIDADES PASTEL ------------------------
# 1) Residencies  -> Verde pastel
# 2) Streets      -> Azul pastel
# 3) Chain stores -> Vermelho pastel
# 4) Parks        -> Cor-de-rosa pastel
PAL <- list(
  residencies = list(
    name = "Residencies", label = "Residencies",
    main = "#88B89A", dark = "#5A9270", mid = "#A5D6A7", light = "#C8E6C9", pale = "#EBF5EE"
  ),
  streets = list(
    name = "Streets", label = "Streets",
    main = "#7EA6C8", dark = "#527FA6", mid = "#A3C6E2", light = "#CFE3F3", pale = "#EBF2F8"
  ),
  hospitality = list(
    name = "Hospitality & Commercial", label = "Hospitality and Commercial Buildings",
    main = "#E38489", dark = "#BD5B60", mid = "#ECA2A6", light = "#F4C2C4", pale = "#FBECEC"
  ),
  public = list(
    name = "Public Spaces", label = "Public Spaces",
    main = "#E89BC0", dark = "#C06F96", mid = "#F0B6D2", light = "#F7D4E5", pale = "#FCF0F6"
  )
)

IDX_COLS <- c(
  "Residencies"                          = "#88B89A",
  "Streets"                              = "#7EA6C8",
  "Hospitality and Commercial Buildings" = "#E38489",
  "Public Spaces"                        = "#E89BC0"
)

SPACE_TO_KEY <- c(
  "Residencies"                          = "residencies",
  "Streets"                              = "streets",
  "Hospitality and Commercial Buildings" = "hospitality",
  "Public Spaces"                        = "public"
)

CHAPTER_ORDER <- c("residencies", "streets", "public", "hospitality")

# ---- MAPA & HELPERS ----------------------------------------------------------
geo_prep <- function(df) {
  if (is.null(df) || nrow(df) == 0 || !all(c(".lat", ".lon") %in% names(df))) return(df[0, , drop = FALSE])
  df[!is.na(df$.lat) & !is.na(df$.lon) &
       df$.lat >= 40.48 & df$.lat <= 40.92 & df$.lon >= -74.26 & df$.lon <= -73.70, , drop = FALSE]
}

sample_pts <- function(df, n) {
  if (nrow(df) <= n) return(df)
  set.seed(42); dplyr::slice_sample(df, n = n)
}

resolve_cols <- function(grp, cols, pal) {
  lv <- unique(grp)
  if (!is.null(cols) && !is.null(names(cols))) {
    known <- intersect(names(cols), lv); extra <- setdiff(lv, names(cols))
    out <- c(unname(cols[known]), rep("#CBD5E1", length(extra)))
    names(out) <- c(known, extra)
    return(out)
  }
  lv <- sort(lv)
  setNames(colorRampPalette(c(pal$light, pal$dark))(max(length(lv), 2))[seq_along(lv)], lv)
}

# fonte dos dados (texto pedido pela UC), mostrada nos mapas e no gráfico do índice
SOURCE_TXT <- "Data: NYPD Complaint Data, NYC Open Data (complaints reported from January 2020 to June 2026)"

# contornos dos distritos: ficheiro local em app/ (funciona sem internet); se não existir, lê do GitHub
# (fonte: github.com/dwillis/nyc-maps, boroughs.geojson)
boro_src <- if (file.exists("boroughs.geojson")) "boroughs.geojson" else
  "https://raw.githubusercontent.com/dwillis/nyc-maps/master/boroughs.geojson"
boro_sf <- tryCatch({
  b <- sf::st_read(boro_src, quiet = TRUE)
  b <- sf::st_simplify(sf::st_transform(b, 4326), dTolerance = 0.001, preserveTopology = TRUE)
  b$boro_label <- tools::toTitleCase(tolower(as.character(b$BoroName)))
  b
}, error = function(e) NULL)

make_map <- function(df, groups, cols, border, legend, budget = 3500, view = NULL, radius = 3.6) {
  vw <- if (is.null(view)) list(lng = -73.96, lat = 40.72, zoom = 10) else view
  m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) %>%
    addProviderTiles(providers$Esri.WorldGrayCanvas) %>%
    setView(lng = vw$lng, lat = vw$lat, zoom = vw$zoom) %>%
    addControl(html = paste0("<span style='font-size:10px;color:#5A6B7C;'>", SOURCE_TXT, "</span>"),
               position = "bottomleft")
  
  if (!is.null(boro_sf)) {
    m <- m %>% addPolygons(
      data = boro_sf, fillColor = "#FFFFFF", fillOpacity = 0.18, color = border, weight = 1.3, opacity = 0.85,
      label = ~boro_label,
      labelOptions = labelOptions(sticky = TRUE, textsize = "12px",
                                  style = list("font-weight" = "bold", "color" = "#243447")),
      highlightOptions = highlightOptions(weight = 2.2, fillOpacity = 0.3, bringToFront = FALSE))
  }
  if (nrow(df) == 0) return(m)
  
  df$.g <- groups
  df <- sample_pts(df, budget)
  grp <- as.character(df$.g); grp[is.na(grp) | !nzchar(grp)] <- "Other"
  cl <- resolve_cols(grp, cols, list(light = "#E2E8F0", dark = border))
  dom <- factor(names(cl), levels = names(cl))
  pf  <- colorFactor(palette = unname(cl), domain = dom)
  
  hover <- paste0("<strong>", grp, "</strong><br>Offense: ", coalesce(as.character(df$offense_clean), "N/A"),
                  "<br>Premise: ", coalesce(as.character(df$prem_typ_desc), "N/A"),
                  "<br>Borough: ", coalesce(as.character(df$boro_clean), "N/A"))
  
  m %>%
    addCircleMarkers(lng = df$.lon, lat = df$.lat, radius = radius, stroke = TRUE, color = "#243447", weight = 0.35,
                     fillColor = pf(grp), fillOpacity = 0.85, label = lapply(hover, HTML)) %>%
    addLegend("bottomright", pal = pf, values = dom, title = legend, opacity = 0.92)
}

p_groups_fixed <- ggplot(idx_summary, aes(x = reorder(crime_space, total), y = total, fill = crime_space, key = crime_space,
                                          text = paste0("Ecosystem: ", crime_space,
                                                        "<br>Total complaints: ", comma(total),
                                                        "<br><br>Main premises:<br>", premises,
                                                        "<br><i>Click to plot on map</i>"))) +
  geom_col(width = 0.65) + coord_flip() +
  scale_fill_manual(values = IDX_COLS, guide = "none") +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.14))) +
  labs(title = "NYPD complaints by crime space", x = NULL, y = "Number of complaints") +
  theme_bw(base_size = 11.5) +
  theme(plot.title = element_text(size = 13, face = "bold", colour = "#243447"), plot.title.position = "plot",
        axis.text = element_text(size = 9.5, colour = "#243447"), panel.grid.minor = element_blank(),
        panel.border = element_rect(colour = "#DCE3EA", fill = NA))

fig_index <- ggplotly(p_groups_fixed, tooltip = "text", source = "groups") %>%
  layout(margin = list(l = 190, r = 20, t = 40, b = 55), clickmode = "event") %>%
  add_annotations(text = SOURCE_TXT, showarrow = FALSE, xref = "paper", yref = "paper", x = 1, y = 0,
                  xanchor = "right", yanchor = "top", yshift = -35, font = list(size = 9, color = "#5A6B7C")) %>%
  config(displaylogo = FALSE, responsive = TRUE, modeBarButtonsToRemove = c("lasso2d", "select2d")) %>%
  plotly::event_register("plotly_click")

# ---- HISTÓRIAS COM FILTRO DE CLIQUE + TONALIDADES POR CATEGORIA ------------
S <- function(plot, short, title, why, nxt, map = NULL, click_filter = NULL, h = 440) {
  list(kind = "plot", plot = plot, short = short, title = title, why = why, nxt = nxt,
       map = map, map_open = !is.null(map), click_filter = click_filter, h = h)
}
MP <- function(data, group, cols = NULL, legend = "Group") list(data = data, group = group, cols = cols, legend = legend)
C  <- function(short, title, headline, text, cards) {
  list(kind = "conclusion", short = short, title = title, why = text, nxt = "Summary & action points.",
       map = NULL, map_open = FALSE, click_filter = NULL, headline = headline, cards = cards)
}

har2       <- function() fm %>% filter(grepl("HARRASSMENT 2", ofns_desc))
wsp        <- function() nypd_pbl_spc %>% filter(parks_clean == "WASHINGTON SQUARE PARK")
wsp_gl_sum <- function() wsp() %>% filter(prem_typ_desc == "PARK/PLAYGROUND", ofns_desc == "GRAND LARCENY",
                                          season == "Summer", !is.na(hour_num), hour_num %in% 0:23)
chain      <- function() hosp_base %>% filter(prem_clean == "CHAIN STORE")
top_jump_parks <- function(n = 10) {
  x <- nypd_pbl_spc %>%
    filter(prem_typ_desc == "PARK/PLAYGROUND", season %in% c("Winter", "Summer"), !is.na(parks_clean)) %>%
    count(parks_clean, season) %>%
    pivot_wider(names_from = season, values_from = n, values_fill = 0)
  for (cc in c("Winter", "Summer")) if (!cc %in% names(x)) x[[cc]] <- 0L
  x %>% mutate(diff = Summer - Winter) %>% arrange(desc(diff)) %>% slice_head(n = n) %>% pull(parks_clean)
}

# Tonalidades pastel estritas por categoria
res_month_cols  <- c("November" = "#C8E6C9", "December" = "#88B89A", "January" = "#A5D6A7")
res_top4_cols   <- c("Petit Larceny" = "#5A9270", "Other top-4 offenses" = "#C8E6C9")
res_dec_cols    <- c("Package theft" = "#88B89A", "Other Petit Larceny (Dec)" = "#C8E6C9")

st_sex_cols     <- c("Men" = "#7EA6C8", "Women" = "#CFE3F3",
                     "Male victims" = "#527FA6", "Female victims" = "#CFE3F3")
st_clock_cols   <- c("Weekdays" = "#527FA6", "Weekend" = "#A3C6E2")
st_sus_cols     <- c("Man" = "#527FA6", "Woman" = "#7EA6C8", "Unknown" = "#EBF2F8")

pbl_season_cols <- c("Winter" = "#F7D4E5", "Spring" = "#F0B6D2", "Summer" = "#E89BC0", "Autumn" = "#C06F96")
pbl_ws_cols     <- c("Winter" = "#F7D4E5", "Summer" = "#C06F96")
pbl_time_cols   <- c("Morning" = "#FCF0F6", "Afternoon" = "#F7D4E5", "Evening" = "#E89BC0", "Night" = "#C06F96")

hosp_prof_cols  <- c("Entity / Unknown (Property Offenses)" = "#E38489",
                     "Individual Victim (Interpersonal Offenses)" = "#F4C2C4")

STORIES <- list(
  
  # ---------------- RESIDENCIES (Verde pastel) ----------------
  residencies = list(
    S("res_01_top4", "1. Top 4 offenses",
      "Step 1: Which residential offense stands out in December?",
      "Among the four most frequent residential offenses, Petit Larceny is the only one with a clear December lift. Click any point to isolate that offense on the map.",
      "Next: What drives Petit Larceny during December?",
      MP(function() res_full %>% filter(ofns_desc %in% top4_res),
         function(d) if_else(d$ofns_desc == "PETIT LARCENY", "Petit Larceny", "Other top-4 offenses"),
         res_top4_cols, "Offense"),
      click_filter = function(d, k) d %>% filter(ofns_desc == k)),
    
    S("res_02_top5_dec", "2. December breakdown",
      "Step 2: Package theft leads December Petit Larceny",
      "Inside residential Petit Larceny in December, package theft subcategories sit at the top. Click a bar to filter that subcategory on the map.",
      "Next: How does daily package theft evolve around the holiday shopping calendar?",
      MP(function() petit %>% filter(mon == 12),
         function(d) if_else(d$is_pkg, "Package theft", "Other Petit Larceny (Dec)"),
         res_dec_cols, "December type"),
      click_filter = function(d, k) d %>% filter(pd_desc == k)),
    
    S("res_03_zoom_bf", "3. Black Friday to Christmas",
      "Step 3: Daily volume builds from Black Friday through Christmas",
      "Comparing daily averages across holiday shopping windows shows where delivery theft concentrates. Click a window bar to plot it on the map.",
      "Next: Does theft happen inside or outside depending on the building?",
      MP(function() res_full %>% filter(is_pkg, mon %in% c(11, 12, 1)),
         function(d) month.name[d$mon],
         res_month_cols, "Month"),
      click_filter = function(d, k) d %>% filter(assign_bf_win(mon, day_num, days_from_bf) == k),
      h = 470),
    
    S("res_04_inout", "4. Inside vs. outside",
      "Step 4: Building architecture shapes inside vs. outside theft",
      "Apartment buildings lean toward indoor theft, whereas houses lean toward outdoor theft. Click a bar to filter by residence type.",
      "Next: How does this play out across NYC boroughs?",
      MP(function() res_full %>% filter(is_pkg, !is.na(pkg_loc)),
         function(d) d$pkg_loc, location_cols, "Location"),
      click_filter = function(d, k) d %>% filter(prem == k)),
    
    S("res_05_boro_cmp", "5. Borough housing mix",
      "Step 5: Borough housing stock aligns with theft location",
      "Compare apartment vs. house share on the left with inside vs. outside package theft share on the right. Click any borough bar to filter the map.",
      "Next: Bring together the main takeaways for residential prevention.",
      MP(function() res_full %>% filter(is_pkg, !is.na(pkg_loc)),
         function(d) d$pkg_loc, location_cols, "Location"),
      click_filter = function(d, k) d %>% filter(boro_clean == k),
      h = 470),
    
    C("6. Conclusions", "Conclusions & housing-tailored solutions",
      "Parcels follow the holiday calendar; building type shapes where they disappear",
      "Package theft rises from Black Friday into December, and each borough's housing stock shifts risk between indoor lobbies and outdoor porches.",
      list(
        list(title = "Apartment-heavy boroughs", items = c("Controlled lobby/mailroom access and secure parcel lockers.", "Delivery alerts so residents collect indoor parcels promptly.")),
        list(title = "House-heavy boroughs", items = c("Concealed porch lockboxes out of street view.", "Local pickup points during peak December weeks.")),
        list(title = "Seasonal window", items = c("Focus outreach between Black Friday and December 20.", "Track indoor vs. outdoor trends per building type."))
      ))
  ),
  
  # ---------------- STREETS (Azul pastel) ----------------
  streets = list(
    S("st_01_sex_total", "1. Victims by sex",
      "Step 1: Hypothesis rejected: men, not women, are the majority of street victims",
      "We expected more female victims on the street, but men are 62% of complaints with victim sex recorded (2020–2025). Click Men or Women to filter the map.",
      "Next: Is the male majority the same in every offence?",
      MP(function() fm, function(d) if_else(d$man, "Men", "Women"), st_sex_cols, "Victim sex"),
      click_filter = function(d, k) d %>% filter(if_else(man, "Men", "Women") == k)),
    
    S("st_02_sex_off", "2. Harassment 2 exception",
      "Step 2: Harassment 2 is the exception: most victims are women",
      "Most of the 9 most common offences have a male majority of victims; Harassment 2 is the only one with a female majority (55%). Click any offense bar to map it.",
      "Next: At what time of day do complaints happen, and does this change at weekends?",
      MP(function() fm %>% filter(ofns_desc %in% top_inf),
         function(d) if_else(d$man, "Men", "Women"), st_sex_cols, "Victim sex"),
      click_filter = function(d, k) d %>% filter(ofns_desc == k),
      h = 470),
    
    S("st_03_har_clock", "3. Daily clock",
      "Step 3: Complaints follow the daytime; weekends shift later",
      "Both curves follow the daytime and fall at night. Weekdays have more complaints per day (36.5 vs 31.5 on average), mostly from morning and afternoon; weekends have more complaints in the early hours (00h-05h). Click a line point to filter Weekdays vs. Weekend.",
      "Next: Which boroughs record the highest Harassment 2 counts?",
      MP(function() har2() %>% filter(!is.na(day_type)),
         function(d) d$day_type, st_clock_cols, "Day type"),
      click_filter = function(d, k) d %>% filter(day_type == k)),
    
    S("st_04_har_boro", "4. Borough distribution",
      "Step 4: Harassment 2 counts across boroughs by victim sex",
      "Brooklyn has the most complaints for both sexes, but these are raw counts: bigger boroughs have more people. Click any dot to isolate that borough.",
      "Next: Who is recorded as the suspect?",
      MP(function() har2() %>% filter(!is.na(boro_clean)),
         function(d) if_else(d$man, "Male victims", "Female victims"),
         st_sex_cols, "Victim sex"),
      click_filter = function(d, k) d %>% filter(boro_clean == k)),
    
    S("st_05_suspect", "5. Suspect profile",
      "Step 5: Recorded suspect sex in street Harassment 2",
      "Suspects are mostly men, for both male and female victims (about 56-58%); a fifth to a quarter have no recorded sex. Click any segment to filter the map.",
      "Next: Summarize the street findings and practical precautions.",
      MP(function() har2(),
         function(d) case_when(d$susp_sex == "M" ~ "Man", d$susp_sex == "F" ~ "Woman", TRUE ~ "Unknown"),
         st_sus_cols, "Suspect"),
      click_filter = function(d, k) d %>% filter(case_when(susp_sex == "M" ~ "Man", susp_sex == "F" ~ "Woman", TRUE ~ "Unknown") == k),
      h = 400),
    
    C("6. Conclusions", "Conclusions & street-level solutions",
      "On NYC streets, Harassment 2 stands out with a female victim majority",
      "Complaints reflect both street dynamics and reporting patterns across times of day, days of the week, and boroughs.",
      list(
        list(title = "Time & routine awareness", items = c("Account for weekday commute/afternoon peaks vs. weekend evening/night shifts.", "Maintain well-lit pedestrian corridors and visible transit links.")),
        list(title = "Borough & reporting focus", items = c("Target outreach and easy reporting channels where volumes are highest.", "Pair raw counts with local foot traffic before comparing boroughs."))
      ))
  ),
  
  # ---------------- PUBLIC SPACES / PARKS (Cor-de-rosa pastel) ----------------
  public = list(
    S("pbl_01_season", "1. Seasons by space",
      "Step 1: How do public spaces shift across seasons?",
      "Percentage of each premises type's complaints by season. Click any heatmap tile to plot that public space on the map.",
      "Next: Which parks jump most from winter to summer?",
      MP(function() nypd_pbl_spc, function(d) as.character(d$season), pbl_season_cols, "Season"),
      click_filter = function(d, k) d %>% filter(prem_typ_desc == k)),
    
    S("pbl_02_parks_jump", "2. Parks that surge",
      "Step 2: Top 10 parks with the largest summer increase",
      "Winter-to-summer complaint changes across parks (2020–2025). Click a park dot to zoom into that park on the map.",
      "Next: Focus on Washington Square Park.",
      MP(function() {
        pk <- top_jump_parks(10)
        nypd_pbl_spc %>% filter(prem_typ_desc == "PARK/PLAYGROUND", parks_clean %in% pk, season %in% c("Winter", "Summer"))
      }, function(d) as.character(d$season), pbl_ws_cols, "Season"),
      click_filter = function(d, k) d %>% filter(parks_clean == k)),
    
    S("pbl_03_wsp_offences", "3. Washington Sq. offenses",
      "Step 3: Winter vs. summer offenses at Washington Square Park",
      "Offenses with the largest summer rise at Washington Square Park. Click any offense point to plot it on the map.",
      "Next: When does summer Grand Larceny occur there?",
      MP(function() wsp() %>% filter(season %in% c("Winter", "Summer")),
         function(d) as.character(d$season), pbl_ws_cols, "Season"),
      click_filter = function(d, k) d %>% filter(ofns_desc == k)),
    
    S("pbl_04_wsp_time", "4. When (weekday × period)",
      "Step 4: Summer Grand Larceny by weekday and time period",
      "Washington Square Park, summers 2020–2025. Click any tile to filter by Morning, Afternoon, Evening, or Night.",
      "Next: Which victim age groups appear most often?",
      MP(function() wsp_gl_sum(),
         function(d) case_when(d$hour_num >= 6 & d$hour_num < 12 ~ "Morning",
                               d$hour_num >= 12 & d$hour_num < 18 ~ "Afternoon",
                               d$hour_num >= 18 ~ "Evening", TRUE ~ "Night"),
         pbl_time_cols, "Time period"),
      click_filter = function(d, k) d %>% filter(
        case_when(hour_num >= 6 & hour_num < 12 ~ "Morning",
                  hour_num >= 12 & hour_num < 18 ~ "Afternoon",
                  hour_num >= 18 ~ "Evening", TRUE ~ "Night") == k
      )),
    
    S("pbl_05_wsp_age", "5. Victim age",
      "Step 5: Summer Grand Larceny by victim age group",
      "Top 3 offense classifications at Washington Square Park in summer across age groups. Click an age-group bar to filter the map.",
      "Next: Review key takeaways for summer public spaces.",
      MP(function() wsp_gl_sum() %>% filter(vic_age_clean %in% valid_age_groups),
         function(d) d$vic_age_clean, NULL, "Victim age"),
      click_filter = function(d, k) d %>% filter(vic_age_clean == k)),
    
    C("6. Conclusions", "Conclusions & solutions for summer parks",
      "Summer activity concentrates pressure in specific parks and windows",
      "Seasonal increases are not uniform across all public spaces; a handful of parks and time slots carry most of the rise.",
      list(
        list(title = "Seasonal planning", items = c("Scale summer outreach and presence in parks with the largest winter-to-summer jump.", "Compare against winter baselines each year.")),
        list(title = "Washington Square Park", items = c("Focus personal-belonging reminders during peak summer days and time periods.", "Align support with the most affected age groups."))
      ))
  ),
  
  # ---------------- HOSPITALITY & COMMERCIAL / CHAIN STORES (Vermelho pastel) ----------------
  hospitality = list(
    S("hosp_01_prem", "1. Premise volume",
      "Step 1: Chain stores lead commercial and hospitality complaints",
      "Among commercial and hospitality premises (2020–2025), chain stores record the highest volume. Click any venue bar to plot it on the map.",
      "Next: Who is listed as the victim in chain store reports?",
      MP(function() hosp_base, function(d) tools::toTitleCase(tolower(d$prem_clean)), NULL, "Premise"),
      click_filter = function(d, k) d %>% filter(prem_clean == k)),
    
    S("hosp_02_age", "2. Victim age profile",
      "Step 2: Unknown/entity entries dominate chain store filings",
      "A large share of chain store complaints has no individual victim age. Click any age-group bar to filter the map.",
      "Next: How do offenses differ between entity and individual profiles?",
      MP(function() chain(), function(d) d$vic_age_clean, NULL, "Victim age"),
      click_filter = function(d, k) d %>% filter(vic_age_clean == k),
      h = 420),
    
    S("hosp_03_offences", "3. Entity vs. individual",
      "Step 3: Top offenses by victim profile in chain stores",
      "Comparing top offenses for entity/unknown filings versus individual-victim filings. Click an offense bar to map it.",
      "Next: How have both profiles evolved year by year?",
      MP(function() chain(), function(d) d$victim_profile, hosp_prof_cols, "Victim profile"),
      click_filter = function(d, k) d %>% filter(ofns_desc == k),
      h = 540),
    
    S("hosp_04_trend", "4. Annual trend",
      "Step 4: Yearly chain store complaints by victim profile",
      "Annual trajectory from 2020 to 2025 separating property/entity filings from individual incidents. Click a year point to filter the map.",
      "Next: How do these trends look across boroughs?",
      MP(function() chain(), function(d) d$victim_profile, hosp_prof_cols, "Victim profile"),
      click_filter = function(d, k) d %>% filter(as.character(report_year) == as.character(k))),
    
    S("hosp_05_boro_trend", "5. Borough trends",
      "Step 5: Borough trajectories by victim profile",
      "Annual counts across boroughs for each victim profile (2020–2025). Click a borough point to filter the map.",
      "Next: Do seasonal shares shift across boroughs?",
      MP(function() chain() %>% filter(!is.na(boro_clean)),
         function(d) d$victim_profile, hosp_prof_cols, "Victim profile"),
      click_filter = function(d, k) d %>% filter(boro_clean == k),
      h = 470),
    
    S("hosp_06_season", "6. Seasonal share",
      "Step 6: Seasonal distribution across boroughs and profiles",
      "Share of complaints in each season by borough. Click any heatmap tile to filter the map by season.",
      "Next: Wrap up the commercial takeaways.",
      MP(function() chain() %>% filter(!is.na(season)),
         function(d) as.character(d$season), NULL, "Season"),
      click_filter = function(d, k) d %>% filter(as.character(season) == k),
      h = 560),
    
    C("7. Conclusions", "Conclusions & commercial solutions",
      "In chain stores, separating store losses from individual incidents clarifies risk",
      "Treating corporate property filings and individual-victim incidents separately helps tailor operational measures.",
      list(
        list(title = "Store-level operations", items = c("Monitor store-level inventory loss separately from personal incidents.", "Target high-frequency items and checkout controls.")),
        list(title = "Staff & shopper safety", items = c("Support frontline staff and customers in interpersonal incidents.", "Use borough and seasonal patterns for staffing."))
      ))
  )
)

# ---- ÍNDICE ------------------------------------------------------------------
CHAPTERS <- list(
  residencies = list(num = 1, tag = "Winter · At home", title = "The doorstep in December",
                     hook = "Seasonal package deliveries bring a clear December lift across residential premises.",
                     kpi = kpis$res,
                     teaser = "Moving from home to the street, victim profiles shift across offenses."),
  streets = list(num = 2, tag = "Every day · On the street", title = "Who is on the street?",
                 hook = "While men lead street complaints overall, Harassment 2 stands out with a female majority.",
                 kpi = kpis$st,
                 teaser = "As weather warms, outdoor activity shifts attention toward public parks."),
  public = list(num = 3, tag = "Summer · In the parks", title = "When the city moves outdoors",
                hook = "Summer brings higher complaint volumes in key parks such as Washington Square Park.",
                kpi = kpis$pbl,
                teaser = "Across commercial spaces, chain stores show distinct entity and individual patterns."),
  hospitality = list(num = 4, tag = "Commercial · In the stores", title = "The store is the victim",
                     hook = "Chain stores record the highest commercial volume, shaped by entity vs. individual filings.",
                     kpi = kpis$hosp,
                     teaser = "Across all four settings, place, time, and victim profile shape what is reported.")
)

chapter_card <- function(key) {
  ch <- CHAPTERS[[key]]; pal <- PAL[[key]]
  div(class = "chapter",
      div(class = "chapter-dot", style = paste0("background:", pal$main, "; color:#243447;"), ch$num),
      div(class = "category-card", style = paste0("border-left: 5px solid ", pal$main, ";"),
          div(style = "display:flex; justify-content:space-between; align-items:flex-start; gap:8px;",
              div(span(class = "chapter-tag", style = paste0("color:#243447; background:", pal$pale, ";"), ch$tag),
                  h6(ch$title, style = "color:#243447; font-weight:700; margin:4px 0 0 0;")),
              div(style = "white-space:nowrap;",
                  actionButton(paste0("map_cat_", key), "Plot on Map", class = "btn btn-outline-secondary btn-xs",
                               style = "font-size:0.75rem; padding:2px 8px; margin-right:4px;"),
                  actionButton(paste0("open_cat_", key), "Read chapter →", class = "btn btn-sm",
                               style = paste0("background:", pal$main, "; color:#243447; font-weight:600; font-size:0.78rem; padding:2px 10px;")))),
          p(style = "margin:6px 0 4px 0; font-size:0.86rem; color:#5A6B7C; font-style:italic;", ch$hook),
          div(style = "font-size:0.84rem; color:#243447;", tags$strong(ch$kpi))))
}

# ---- UI ----------------------------------------------------------------------
ui <- page_fluid(
  theme = bs_theme(version = 5, bootswatch = "minty", primary = "#7EA6C8", success = "#88B89A"),
  tags$head(
    tags$style(HTML("
      body { background-color: #F8FAFC; color: #243447; }
      .top-bar { background:#FFFFFF; border-bottom:2px solid #DCE3EA; padding:12px 24px; margin-bottom:18px; }
      .pill-btn { border:none; border-radius:999px; padding:8px 18px; font-weight:600; font-size:.88rem; cursor:pointer;
                  box-shadow:0 2px 8px rgba(36,52,71,.08); transition:transform .15s ease, box-shadow .15s ease;
                  display:inline-flex; align-items:center; gap:6px; }
      .pill-btn:hover { transform:translateY(-1px); box-shadow:0 4px 12px rgba(36,52,71,.12); }
      .pill-btn-ghost { background:#F1F5F9; color:#243447; border:1px solid #DCE3EA; box-shadow:none; }
      .pill-btn-ghost:hover { background:#E2E8F0; box-shadow:none; }
      .pill-btn[disabled] { opacity:.45; cursor:default; transform:none; }
      .step-dots-row { display:flex; align-items:center; justify-content:center; gap:8px; margin-top:10px; flex-wrap:wrap; }
      .step-pill-dot { height:8px; border-radius:999px; cursor:pointer; transition:all .22s ease; }
      .insight-box { background:#F8FAFC; border-left:4px solid #88B89A; padding:13px 16px; border-radius:8px; margin-bottom:14px; }
      .category-card { border:1px solid #DCE3EA; border-radius:10px; padding:11px 14px; background:#FFFFFF; margin-bottom:9px; }
      .filter-badge { color:#243447; font-weight:600; padding:4px 11px; border-radius:20px; font-size:.82rem; display:inline-block; }
      .story-card { background:#FFFFFF; border-radius:14px; border:1px solid #DCE3EA; box-shadow:0 4px 16px rgba(36,52,71,.04); }
      .journey { position:relative; padding-left:36px; }
      .journey::before { content:''; position:absolute; left:14px; top:10px; bottom:10px; width:3px;
        background:linear-gradient(#88B89A, #7EA6C8, #E89BC0, #E38489); border-radius:3px; }
      .chapter { position:relative; }
      .chapter-dot { position:absolute; left:-36px; top:10px; width:30px; height:30px; border-radius:50%;
        font-weight:700; display:flex; align-items:center; justify-content:center; box-shadow:0 0 0 4px #FFFFFF; z-index:1; }
      .chapter-tag { font-size:.72rem; font-weight:700; padding:2px 9px; border-radius:999px; letter-spacing:.02em; }
      .journey-hero { background:#F1F5F9; border-radius:10px; padding:12px 14px; margin-bottom:14px; }
    ")),
    tags$script(HTML("
      document.addEventListener('keydown', function(e) {
        if (['INPUT','SELECT','TEXTAREA'].includes(document.activeElement.tagName)) return;
        if (e.key === 'ArrowRight') Shiny.setInputValue('key_step', 'next_' + Date.now(), {priority:'event'});
        else if (e.key === 'ArrowLeft') Shiny.setInputValue('key_step', 'prev_' + Date.now(), {priority:'event'});
      });
      Shiny.addCustomMessageHandler('map_toggle', function(show) {
        var l = document.getElementById('story_left'), r = document.getElementById('story_right');
        if (!l || !r) return;
        l.className = show ? 'col-md-7' : 'col-md-12';
        r.style.display = show ? 'block' : 'none';
        setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 200);
      });
    "))
  ),
  
  div(class = "top-bar",
      fluidRow(
        column(7, h3("NYC Crime & Premises Explorer (2020–2025)", style = "color:#243447; font-weight:700; margin-bottom:2px;"),
               span(textOutput("header_subtitle"), class = "text-muted")),
        column(5, div(style = "display:flex; justify-content:flex-end; align-items:center; gap:8px; flex-wrap:wrap; padding-top:4px;",
                      actionButton("go_index", "Index", class = "btn-outline-secondary btn-sm"),
                      uiOutput("story_nav_buttons_ui", inline = TRUE)))),
      uiOutput("step_dots_ui")),
  
  conditionalPanel(
    "output.is_index_view === true",
    fluidRow(
      column(6, card(
        card_header(strong("A year in NYC, in four chapters", style = "color:#243447;")),
        card_body(
          div(class = "journey-hero",
              h5("Place, timing, and victim profile across NYC.", style = "color:#243447; font-weight:700;"),
              p(style = "font-size:.88rem; margin-bottom:8px; color:#5A6B7C;",
                "Explore four urban settings across 2020–2025, moving step by step through each story."),
              actionButton("start_journey", "▶ Start the journey", class = "btn btn-secondary btn-sm",
                           style = "background:#88B89A; border-color:#88B89A; color:#243447; font-weight:600;")),
          div(class = "journey", lapply(CHAPTER_ORDER, chapter_card)),
          hr(style = "margin:12px 0 6px 0;"),
          p(class = "text-muted", style = "font-size:.8rem; margin-bottom:2px;", "Scale check: complaints per crime space (click a bar to plot it)"),
          plotlyOutput("p_index_overview", height = "200px")))),
      column(6, card(
        card_header(div(style = "display:flex; justify-content:space-between; align-items:center;",
                        strong("Index point comparison map", style = "color:#243447;"),
                        div(uiOutput("index_selection_badge"),
                            actionButton("clear_index_filters", "All 4 categories", class = "btn-outline-secondary btn-xs",
                                         style = "margin-left:6px; font-size:.75rem;")))),
        card_body(p(class = "text-muted", style = "font-size:.86rem; margin-bottom:8px;", textOutput("index_map_summary")),
                  leafletOutput("index_map", height = "590px"))))
    )
  ),
  
  conditionalPanel(
    "output.is_index_view === false",
    div(class = "row",
        div(id = "story_left", class = "col-md-7", uiOutput("story_left_ui")),
        div(id = "story_right", class = "col-md-5",
            card(
              card_header(div(style = "display:flex; justify-content:space-between; align-items:center; gap:6px; flex-wrap:wrap;",
                              strong("NYC Map", style = "color:#243447;"),
                              div(style = "display:flex; align-items:center; gap:6px; flex-wrap:wrap;",
                                  uiOutput("map_badge"),
                                  uiOutput("reset_chart_filter_ui"),
                                  actionButton("toggle_dense", "Density mode", class = "btn-outline-secondary btn-xs",
                                               style = "font-size:.72rem; padding:2px 7px;")))),
              card_body(p(class = "text-muted", style = "font-size:.86rem; margin-bottom:8px;", textOutput("map_summary_text")),
                        leafletOutput("story_map", height = "520px")))))
  )
)

# ---- SERVER ------------------------------------------------------------------
server <- function(input, output, session) {
  
  active_view     <- reactiveVal("index")
  active_category <- reactiveVal("residencies")
  current_step    <- reactiveVal(1L)
  show_map        <- reactiveVal(TRUE)
  dense_map       <- reactiveVal(FALSE)
  idx_cat         <- reactiveVal(NULL)
  clicked_key     <- reactiveVal(NULL)
  
  output$is_index_view <- reactive({ identical(active_view(), "index") })
  outputOptions(output, "is_index_view", suspendWhenHidden = FALSE)
  
  cur_pal  <- reactive({ PAL[[active_category()]] })
  cur_list <- reactive({ STORIES[[active_category()]] })
  cur_step <- reactive({ s <- cur_list(); s[[min(current_step(), length(s))]] })
  
  go_to_step <- function(k) {
    s <- cur_list(); k <- max(1L, min(length(s), as.integer(k)))
    clicked_key(NULL)
    current_step(k)
    show_map(isTRUE(s[[k]]$map_open))
  }
  open_category <- function(key) {
    clicked_key(NULL)
    active_category(key); idx_cat(key); active_view("story")
    current_step(1L); show_map(isTRUE(STORIES[[key]][[1]]$map_open))
  }
  
  observeEvent(input$go_index, { clicked_key(NULL); active_view("index") })
  observeEvent(input$start_journey, { open_category("residencies") })
  observeEvent(input$prev_step, { go_to_step(current_step() - 1L) })
  observeEvent(input$next_step, { go_to_step(current_step() + 1L) })
  observeEvent(input$next_chapter, {
    ci <- match(active_category(), CHAPTER_ORDER)
    if (ci < length(CHAPTER_ORDER)) open_category(CHAPTER_ORDER[ci + 1]) else active_view("index")
  })
  observeEvent(input$toggle_map, { show_map(!show_map()) })
  observeEvent(input$toggle_dense, { dense_map(!dense_map()) })
  observeEvent(input$clear_index_filters, { idx_cat(NULL) })
  observeEvent(input$reset_chart_filter, { clicked_key(NULL) })
  
  observeEvent(input$key_step, {
    req(active_view() == "story")
    k <- as.character(input$key_step)
    if (startsWith(k, "next_")) { if (current_step() < length(cur_list())) go_to_step(current_step() + 1L) }
    else if (startsWith(k, "prev_")) go_to_step(current_step() - 1L)
  }, ignoreInit = TRUE)
  observeEvent(input$dot_jump, { req(active_view() == "story"); go_to_step(as.integer(input$dot_jump)) }, ignoreInit = TRUE)
  
  for (key in CHAPTER_ORDER) local({
    k <- key
    observeEvent(input[[paste0("open_cat_", k)]], { open_category(k) }, ignoreInit = TRUE)
    observeEvent(input[[paste0("map_cat_", k)]],  { idx_cat(k) },       ignoreInit = TRUE)
  })
  
  observe({
    vis <- identical(active_view(), "story") && isTRUE(show_map())
    session$sendCustomMessage("map_toggle", vis)
  })
  
  output$header_subtitle <- renderText({
    if (active_view() == "index") {
      "Index: pick a chapter, or click a bar to plot a crime space on the map"
    } else {
      paste0(cur_pal()$name, " · Step ", current_step(), " of ", length(cur_list()), " (click any chart element to filter the map)")
    }
  })
  
  output$story_nav_buttons_ui <- renderUI({
    if (active_view() != "story") return(NULL)
    pal <- cur_pal(); cur <- current_step(); n_tot <- length(cur_list())
    ci <- match(active_category(), CHAPTER_ORDER); is_last <- cur >= n_tot
    lbl <- if (!is_last) "Next Step →" else if (ci < length(CHAPTER_ORDER)) paste0("Chapter ", ci + 1, " →") else "Finish ✓"
    js  <- if (!is_last) "Shiny.setInputValue('next_step', Math.random(), {priority:'event'});"
    else "Shiny.setInputValue('next_chapter', Math.random(), {priority:'event'});"
    tagList(
      tags$button(type = "button", class = "pill-btn pill-btn-ghost", disabled = if (cur <= 1L) "disabled" else NULL,
                  onclick = "Shiny.setInputValue('prev_step', Math.random(), {priority:'event'});", "← Prev"),
      tags$button(type = "button", class = "pill-btn", style = sprintf("background:%s; color:#243447;", pal$main), onclick = js, lbl)
    )
  })
  
  output$step_dots_ui <- renderUI({
    if (active_view() != "story") return(NULL)
    cur <- current_step(); pal <- cur_pal()
    div(class = "step-dots-row",
        lapply(seq_along(cur_list()), function(i) {
          st <- cur_list()[[i]]; on <- (i == cur)
          tags$div(class = "step-pill-dot", title = st$short,
                   style = sprintf("width:%s; background:%s;", if (on) "28px" else "10px", if (on) pal$main else "#CBD5E1"),
                   onclick = sprintf("Shiny.setInputValue('dot_jump', %d, {priority:'event'});", i))
        }))
  })
  
  used_ids <- unique(unlist(lapply(STORIES, function(s) unlist(lapply(s, function(x) if (x$kind == "plot") x$plot)))))
  for (id in used_ids) local({
    id_ <- id
    if (!id_ %in% names(all_plots)) return(NULL)
    p <- all_plots[[id_]]
    output[[paste0("plt_", id_)]] <- renderPlotly({ p })
    
    observeEvent(event_data("plotly_click", source = id_), {
      req(active_view() == "story")
      ed <- event_data("plotly_click", source = id_)
      val <- as.character(ed$key[1])
      if (!is.na(val) && nzchar(val)) {
        if (identical(clicked_key(), val)) {
          clicked_key(NULL)
        } else {
          clicked_key(val)
          show_map(TRUE)
        }
      }
    }, ignoreInit = TRUE)
  })
  
  plot_ui <- function(id, h) {
    if (!id %in% names(all_plots)) return(div(class = "alert alert-warning", paste0("Plot not found: ", id)))
    plotlyOutput(paste0("plt_", id), height = paste0(h, "px"))
  }
  
  conclusion_ui <- function(st, pal) {
    n <- length(st$cards); w <- max(1L, 12L %/% n)
    div(style = "padding:4px 2px;",
        div(class = "insight-box", style = paste0("background:", pal$pale, "; border-left:4px solid ", pal$main, "; margin-bottom:12px;"),
            h6(st$headline, style = "color:#243447; font-weight:700; margin-bottom:4px;"),
            p(style = "margin-bottom:0; font-size:.9rem; color:#243447;", st$why)),
        do.call(fluidRow, lapply(st$cards, function(cd) {
          column(w, div(class = "insight-box", style = paste0("background:", pal$pale, "; border-left:4px solid ", pal$dark, ";"),
                        h6(cd$title, style = "color:#243447; font-weight:700;"),
                        tags$ul(lapply(cd$items, tags$li))))
        })))
  }
  
  bridge_ui <- function(st) {
    if (current_step() < length(cur_list())) return(NULL)
    key <- active_category(); ci <- match(key, CHAPTER_ORDER)
    nxt <- if (ci < length(CHAPTER_ORDER)) CHAPTER_ORDER[ci + 1] else key
    pn <- PAL[[nxt]]
    div(class = "insight-box", style = paste0("margin-top:12px; background:", pn$pale, "; border-left:4px solid ", pn$main, ";"),
        h6(if (ci < length(CHAPTER_ORDER)) paste0("Next chapter: ", CHAPTERS[[nxt]]$title) else "Epilogue",
           style = "color:#243447; font-weight:700;"),
        p(CHAPTERS[[key]]$teaser, style = "margin:0; font-size:.9rem; color:#243447;"))
  }
  
  output$story_left_ui <- renderUI({
    req(active_view() == "story")
    st <- cur_step(); pal <- cur_pal()
    has_map <- !is.null(st$map)
    div(class = "story-card p-3", style = sprintf("border-top:4px solid %s;", pal$main),
        div(style = "display:flex; justify-content:space-between; align-items:flex-start; gap:10px;",
            div(class = "insight-box", style = paste0("background:", pal$pale, "; border-left:4px solid ", pal$dark, "; flex:1; margin-bottom:10px;"),
                h4(st$title, style = "color:#243447; font-weight:700; margin-bottom:4px;"),
                p(st$why, style = "margin-bottom:4px; font-size:.92rem; color:#243447;"),
                p(tags$em(st$nxt), style = "margin-bottom:0; font-size:.86rem; color:#5A6B7C; font-weight:600;")),
            if (has_map) tags$button(type = "button", class = "pill-btn pill-btn-ghost", style = "white-space:nowrap; margin-top:2px;",
                                     onclick = "Shiny.setInputValue('toggle_map', Math.random(), {priority:'event'});",
                                     if (isTRUE(show_map())) "Hide Map" else "Show Map")),
        if (st$kind == "plot") plot_ui(st$plot, st$h) else conclusion_ui(st, pal),
        bridge_ui(st))
  })
  
  step_map <- reactive({
    req(active_view() == "story")
    st <- cur_step(); req(!is.null(st$map))
    raw <- st$map$data()
    ck <- clicked_key()
    if (!is.null(ck) && !is.null(st$click_filter)) {
      raw <- tryCatch(st$click_filter(raw, ck), error = function(e) raw)
    }
    list(raw_n = nrow(raw), d = geo_prep(raw), spec = st$map, ck = ck)
  })
  
  output$story_map <- renderLeaflet({
    sm <- step_map(); pal <- isolate(cur_pal())
    budget <- if (isTRUE(dense_map())) 7000 else 3500
    ctr <- isolate(input$story_map_center); zm <- isolate(input$story_map_zoom)
    view <- if (is.null(ctr) || is.null(zm)) NULL else list(lng = ctr$lng, lat = ctr$lat, zoom = zm)
    d <- sm$d
    grp <- if (nrow(d) > 0) as.character(sm$spec$group(d)) else character(0)
    make_map(d, grp, sm$spec$cols, pal$dark, sm$spec$legend, budget = budget, view = view)
  })
  
  output$map_badge <- renderUI({
    pal <- cur_pal()
    ck <- clicked_key()
    lbl <- if (!is.null(ck)) paste0("Filtered: ", tools::toTitleCase(tolower(ck))) else cur_step()$short
    span(class = "filter-badge", style = paste0("background:", pal$light, ";"), lbl)
  })
  
  output$reset_chart_filter_ui <- renderUI({
    if (is.null(clicked_key())) return(NULL)
    actionButton("reset_chart_filter", "Reset chart filter", class = "btn-outline-danger btn-xs",
                 style = "font-size:.72rem; padding:2px 7px;")
  })
  
  output$map_summary_text <- renderText({
    sm <- step_map()
    budget <- if (isTRUE(dense_map())) 7000 else 3500
    paste0(comma(sm$raw_n), " sampled records in view · ~", comma(min(nrow(sm$d), budget)), " dots plotted.")
  })
  
  output$p_index_overview <- renderPlotly({ fig_index })
  
  observeEvent(event_data("plotly_click", source = "groups"), {
    req(active_view() == "index")
    ed <- event_data("plotly_click", source = "groups")
    k <- as.character(ed$key[1])
    if (!is.na(k) && k %in% names(SPACE_TO_KEY)) idx_cat(SPACE_TO_KEY[[k]])
  }, ignoreInit = TRUE)
  
  index_data <- reactive({
    d <- nypd_idx
    k <- idx_cat()
    if (!is.null(k)) d <- d %>% filter(crime_space == PAL[[k]]$label)
    list(d = d, key = k)
  })
  
  output$index_selection_badge <- renderUI({
    k <- idx_cat()
    span(class = "filter-badge", style = paste0("background:", if (!is.null(k)) PAL[[k]]$light else "#E2E8F0", ";"),
         if (!is.null(k)) PAL[[k]]$name else "All 4 categories")
  })
  
  output$index_map_summary <- renderText({
    ix <- index_data()
    paste0("Total dataset scope: ", comma(nypd_idx_cnt), " complaints · ~",
           comma(min(nrow(geo_prep(ix$d)), 3500)), " dots plotted.")
  })
  
  output$index_map <- renderLeaflet({
    req(active_view() == "index")
    ix <- index_data()
    d <- geo_prep(ix$d)
    if (is.null(ix$key)) {
      make_map(d, d$crime_space, IDX_COLS, "#7EA6C8", "Crime space", budget = 3500)
    } else {
      pal <- PAL[[ix$key]]
      make_map(d, tools::toTitleCase(tolower(d$prem_typ_desc)), NULL, pal$dark, pal$name, budget = 3500)
    }
  })
}

shinyApp(ui = ui, server = server)