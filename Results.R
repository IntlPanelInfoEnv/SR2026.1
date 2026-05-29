#################Meta-Analysis Results##############
#25ver
meta <- read_excel("")

#extracting useful statistics per sample groups
#effect studies:
misinfoEffect <- c(32:69)
misinfoEffectMisperseption <- c(82:85)

#measure studies:
corrective <- c(3:15)
labeling <- c(23:29)

#main function, use label above to select appropriate sample of studies
metaG <- meta[misinfoEffect,] %>%
  select(
    'NN',
    'TI',
    'AU',
    'Year',
    'DateOfCollection',
    'nTotalEx',
    'GAIModel',
    'DVShort',
    'IVShort',
    'FormatType',
    'MisinforDomain',
    'MethodType',
    'PeopleType',
    'GeoContext',
    'Significant',
    'd',
    'v'
  ) %>%
  rowwise() %>%
  mutate(nTotal = as.numeric(nTotalEx)) %>%
  mutate(d = as.numeric(d)) %>%
  mutate(g = hedges_g(as.numeric(d), as.numeric(nTotal))) %>%
  filter(complete.cases(g),)  %>%
  mutate(se = sqrt(as.numeric(v))) %>% #accoridng to https://stats.stackexchange.com/questions/8487/how-do-you-calculate-confidence-intervals-for-cohens-d
  mutate(AU = str_to_title(AU)) %>%
  mutate(MisinfoDomainLabel = map_chr(MisinforDomain, function(x) {
    codes <- str_split(x, ",")[[1]] %>% str_trim()
    labels <- domainMap[codes]
    labels[is.na(labels)] <- "Unknown"
    paste(labels, collapse = ", ")
  })) %>%
  mutate(FormatType = map_chr(FormatType, function(x) {
    codes <- str_split(x, ",")[[1]] %>% str_trim()
    labels <- FormatTypeMap[codes]
    labels[is.na(labels)] <- "Unknown"
    paste(labels, collapse = ", ")
  })) %>%
  mutate(GAIModelLabel = map_chr(GAIModel, function(x) {
    codes <- str_split(x, ",")[[1]] %>% str_trim()
    labels <- flatten_chr(map(codes, ~ GAIMap[[.x]] %||% "Unknown"))
    paste(unique(labels), collapse = ", ")
  })) %>%
  mutate(GAIModelFactor = factor(GAIModelLabel)) %>%
  mutate(v = as.numeric(as.character(v))) %>%
  mutate(
    # Extract year (4 digits)
    YearD = if_else(
      str_detect(DateOfCollection, "Pub "),
      as.numeric(str_extract(DateOfCollection, "\\b(2018|2019|2020|2021|2022|2023|2024|2025)\\b")) - 1,
      as.numeric(str_extract(DateOfCollection, "\\b(2018|2019|2020|2021|2022|2023|2024|2025)\\b"))),
    # Extract month if present (Jan, Feb, March, etc.)
    Month = str_extract(DateOfCollection,
                        "(?i)Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec"),
    # Fix common typos in month names
    Month = str_replace_all(Month, c(
      "Novemeber" = "Nov",
      "October." = "Oct",
      "July." = "Jul",
      "Pub" = ""
    )),
    # If month missing, set to July
    Month = ifelse(is.na(Month), "Jul", Month),

    # Build a clean date string
    cleanDate = paste(Month, YearD),
    
    # Parse into Date object (defaults to 1st of month)
    DateParsed = parse_date_time(cleanDate, orders = "b Y"),
    DateParsed = as.Date(DateParsed),
    FractionalYear = year(DateParsed) + (month(DateParsed) - 1) / 12 
    
  ) %>%
  ungroup() %>%              # make sure no grouping is active
  mutate(MisinfoDomainLabelFactor = factor(MisinfoDomainLabel)) %>%
  mutate(DVShort = capitalize_first_word(DVShort)) %>%
  mutate(IVShort = capitalize_first_word(IVShort)) %>%
  mutate(se = sqrt(v)) %>%
  mutate(
    GAIModelMerged = case_when(
    GAIModelFactor %in% c("Faceswap", "Other Visual") ~ "Visual",
    TRUE ~ as.character(GAIModelFactor)
  )) %>%
  mutate(index = row_number()) %>%
  mutate(GAIModelMergedFactor = factor(GAIModelMerged)) %>%
  mutate(weights = 1 / v) %>%
  ungroup() %>%              # make sure no grouping is active
  mutate(index = row_number()) 

#process the data
metaG$AU <- mapply(extract_first_words, metaG$AU, metaG$Significant)

#un-comment relevant code to select studies needed to be filtered;
metaGG <- metaG  #%>%
#  filter(GAIModelMerged == "Visual")  %>%
#  filter(str_detect(cleanDate, "2022|2023|2024|2025")) 
#  filter(str_detect(MisinfoDomainLabel, "Politics"))
#  filter(!str_detect(DVShort, "Detect")) 

#the functions running meta-analysis - select appropriate depending on if IV, DV, or both needed to be displayed
m.gen <- run_meta_analysis(
  data = metaGG,
  g = metaGG$g,
  se = metaGG$se,
  AU = metaGG$AU,
  Year = metaGG$Year,
  output_file = "FigureMeta.png",
  image_width = 12,
  image_height = 5,
  font_size = 30
)

m.gen
#publications:
length(unique(metaGG$NN))

m.gen <- run_meta_analysisNoIV(
  data = metaGG,
  g = metaGG$g,
  se = metaGG$se,
  AU = metaGG$AU,
  Year = metaGG$Year,
  output_file = "FigureMeta.png",
  image_width = 12,
  image_height = 5.5,
  font_size = 30
)

#plots for visuals with no DV or IV needed
m.gen <- run_meta_analysisNoIVDV(
  data = metaGG,
  g = metaGG$g,
  se = metaGG$se,
  AU = metaGG$AU,
  Year = metaGG$Year,
  output_file = "FigureMeta.png",
  image_width = 10.5,
  image_height = 5,
  font_size = 30
  
)

m.gen
length(unique(metaGG$NN))