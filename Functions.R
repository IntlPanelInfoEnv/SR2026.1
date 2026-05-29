
extract_first_words <- function(text, significant) {
  # Split the string by commas
  parts <- unlist(strsplit(text, ","))
  
  # Trim whitespace and extract relevant name components
  first_words <- sapply(parts, function(x) {
    trimmed <- trimws(x)
    words <- strsplit(trimmed, " ")[[1]]
    
    # Check for "van" or "der" in the name
    if (any(tolower(words) %in% c("van", "der"))) {
      # Include all words up to and including "van"/"der" and the word after
      idx <- which(tolower(words) %in% c("van", "der"))
      start <- max(1, idx[1] - 1)
      end <- min(length(words), idx[length(idx)] + 1)
      paste(words[start:end], collapse = " ")
    } else {
      words[1]
    }
  })
  
  # Count commas
  comma_count <- length(parts) - 1
  
  # Format the output
  if (comma_count > 2) {
    formatted <- paste(first_words[1], "et al.")
  } else if (length(first_words) == 1) {
    formatted <- first_words
  } else if (length(first_words) == 2) {
    formatted <- paste(first_words, collapse = " and ")
  } else {
    formatted <- paste(
      paste(first_words[-length(first_words)], collapse = ", "),
      "and", first_words[length(first_words)]
    )
  }
  
  # Add asterisk if Significant == 1
  if (!is.na(significant) && as.numeric(significant) == 1) {
    formatted <- paste0(formatted, "*")
  }
  
  return(formatted)
}


capitalize_first_word <- function(column) {
  sapply(column, function(x) {
    if (is.na(x) || x == "") return(x)
    paste0(toupper(substring(x, 1, 1)), substring(x, 2))
  })
}

run_meta_analysis <- function(
    data, g, se, AU, Year,
    output_file,
    font_size,
    image_width,
    image_height,
    image_res = 300,
    diamond_color = "#EEAE00",
    square_color = "#396AB2"
) {
  # Validate input lengths
  if (length(g) != nrow(data) || length(se) != nrow(data) ||
      length(AU) != nrow(data) || length(Year) != nrow(data)) {
    stop("Length of g, se, AU, and Year must match number of rows in data.")
  }
  
  #inverse variance method for meta-analysis
  m.gen <- metagen(
    TE = g,
    seTE = se,
    studlab = paste(AU, Year),
    data = data,
    sm = "SMD",
    common = FALSE,
    random = TRUE,
    method.tau = "EB",
    prediction = TRUE,
      hakn = FALSE
  )
  
  # I: Heterogeneity analysis is a method that treats the primary results as outcomes
  # and studies their relationship to study-level covariates (Thompson and Higgins 2002)
  m.gen[["sm"]] <- c("g")
  summary(m.gen)
  
  png(
    file = output_file,
    width = image_width,
    height = image_height,
    res = image_res,
    units = "in"
  )
  
  
  forest(
    m.gen,
    sortvar = TE,
    fontsize = font_size, spacing = 1.3,
    print.tau2 = TRUE,
    print.tau2.ci = TRUE,
    fontfamily = "Source Sans Pro",
    rightcols = c("effect", "ci"),
    rightlabs = c("g", "95% CI"),
    leftcols = c("studlab", "nTotal","cleanDate", "GAIModelLabel", 'MisinfoDomainLabel', 'FormatType', 'DVShort','IVShort',"seTE"),
    leftlabs = c("Authors", "Sample", "DCP","GAIModel", 'Domain', 'Format', 'DV','IV', "SE"),
    col.diamond = diamond_color,
    col.diamond.lines = "black",
    #  col.study = c("green", "blue", "red", "orange"),
    col.square = square_color,
    col.square.lines = "black" 
    )
  
  dev.off()
  
  # Return the meta-analysis object for further use
  return(m.gen)
}


run_meta_analysisNoIV <- function(
    data, g, se, AU, Year,
    output_file,
    font_size,
    image_width,
    image_height,
    image_res = 300,
    diamond_color = "#EEAE00",
    square_color = "#396AB2"
) {
  # Validate input lengths
  if (length(g) != nrow(data) || length(se) != nrow(data) ||
      length(AU) != nrow(data) || length(Year) != nrow(data)) {
    stop("Length of g, se, AU, and Year must match number of rows in data.")
  }
  
# the inverse variance method for meta-analysis
  m.gen <- metagen(
    TE = g,
    seTE = se,
    studlab = paste(AU, Year),
    data = data,
    sm = "SMD",
    common = FALSE,
    random = TRUE,
    method.tau = "EB",
    prediction = TRUE,
    hakn = FALSE
  )
  
  # I: Heterogeneity analysis is a method that treats the primary results as outcomes
  # and studies their relationship to study-level covariates (Thompson and Higgins 2002)
  m.gen[["sm"]] <- c("g")
  summary(m.gen)
  
  png(
    file = output_file,
    width = image_width,
    height = image_height,
    res = image_res,
    units = "in"
  )
  
  theme(text = element_text(family = "Source Sans Pro"))
  
  forest(
    m.gen,
    sortvar = TE,
    fontsize = font_size,spacing = 1.3,
    print.tau2 = TRUE,
    print.tau2.ci = TRUE,
    fontfamily = "Source Sans Pro",
    rightcols = c("effect", "ci"),
    rightlabs = c("g", "95% CI"),
    leftcols = c("studlab", "nTotal","cleanDate", "GAIModelLabel", 'MisinfoDomainLabel', 'FormatType', 'DVShort',"seTE"),
    leftlabs = c("Authors", "Sample", "DCP","GAIModel", 'Domain', 'Format', 'DV', "SE"),
    col.diamond = diamond_color,
    col.diamond.lines = "black",
    col.square = square_color,
    col.square.lines = "black"
  )
  
  dev.off()
  
  # Return the meta-analysis object for further use
  return(m.gen)
}


run_meta_analysisNoIVDV <- function(
    data, g, se, AU, Year,
    output_file,
    font_size,
    image_width,
    image_height,
    image_res = 300,
    diamond_color = "#EEAE00",
    square_color = "#396AB2"
) {
  # Validate input lengths
  if (length(g) != nrow(data) || length(se) != nrow(data) ||
      length(AU) != nrow(data) || length(Year) != nrow(data)) {
    stop("Length of g, se, AU, and Year must match number of rows in data.")
  }
  
  # the generic inverse variance method for meta-analysis
  m.gen <- metagen(
    TE = g,
    seTE = se,
    studlab = paste(AU, Year),
    data = data,
    sm = "SMD",
    common = FALSE,
    random = TRUE,
    method.tau = "EB",
    prediction = TRUE,
    hakn = FALSE
  )
  
  # I: Heterogeneity analysis is a method that treats the primary results as outcomes
  # and studies their relationship to study-level covariates (Thompson and Higgins 2002)
  m.gen[["sm"]] <- c("g")
  summary(m.gen)
  
  png(
    file = output_file,
    width = image_width,
    height = image_height,
    res = image_res,
    units = "in"
  )
  
  theme(text = element_text(family = "Source Sans Pro"))
  
  forest(
    m.gen,
    sortvar = TE,
    fontsize = font_size,spacing = 1.3,
    print.tau2 = TRUE,
    print.tau2.ci = TRUE,
    fontfamily = "Source Sans Pro",
    rightcols = c("effect", "ci"),
    rightlabs = c("g", "95% CI"),
    leftcols = c("studlab", "nTotal","cleanDate", "GAIModelLabel", 'MisinfoDomainLabel', 'FormatType', "seTE"),
    leftlabs = c("Authors", "Sample", "DCP","GAIModel", 'Domain', 'Format', "SE"),
    col.diamond = diamond_color,
    col.diamond.lines = "black",
    col.square = square_color,
    col.square.lines = "black"
  )
  
  dev.off()
  
  # Return the meta-analysis object for further use
  return(m.gen)
}


FormatTypeMap <- c(
  "0" = "Other",
  "1" = "Text",
  "2" = "Image&text",
  "3" = "Video",
  "4" = "Audio",
  "5" = "Image"
)

domainMap <- c(
  "0" = "Mixed",
  "1" = "Health",
  "2" = "Politics",
  "3" = "Gender",
  "4" = "Other",
  "5" = "Climate"
)

GAIMap <- list(
  "0" = "None",
  "100" = "Other Visual",
  "1" = "GPT",
  "120" = "GPT-2",
  "130" = "GPT-3",
  "135" = "GPT-3.5",
  "140" = "GPT-4",
  "1" = "GPT",
  "2" = c("Gemini", "Mistral"),
  "3" = "Grok",
  "4" = "Qwen",
  "5" = "Claude",
  "6" = "Vicuna",
  "9" = "MPT",
  "10" = "LLaMA",
  "11" = "WizardLM",
  "12" = "XGen",
  "13" = "ChatGLM",
  "14" = "Faceswap",
  "15" = "Unspecified Text. Model"
)
