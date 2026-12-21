# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"
This dataset provides a detailed, plot-level record of rice agronomic practices collected through the validation trial of the RiceAdvice Lite decision-support tool across diverse countries. It captures the full production cycle from field preparation to harvest, including land clearing, tillage intensity, planting density, crop establishment method, and exact sowing and transplanting dates. The dataset comprehensively documents fertilizer management practices such as the type of NPK fertilizer applied, application rates of nitrogen (N), phosphorus (P₂O₅), and potassium (K₂O), and total fertilizer investment cost per hectare alongside crop performance indicators including grain yield at 14% moisture content and nutrient-use efficiency metrics (NUE, PUE, KUE). It also includes spatially referenced production system information (latitude, longitude), variety used, and experimental treatments. Finally, the dataset quantifies economic data such as gross revenue and return on fertilizer investment, enabling rigorous evaluation of profitability and agronomic effectiveness. (2025-10-25)
"
  
issues <- "
	Abstract states fertilizer rates are N, P2O5, and K2O, whereas dictionary.xls defines elemental P and K; followed dictionary.xls.
	Nine Nigeria records have missing variety in data.xls.
"

notes <- "
	Corrected western-hemisphere sign on Bama (Burkina Faso) and Sikasso (Mali) longitudes; replaced missing/invalid coordinates in Sierra Leone, Ghana, and Nigeria with ADM1 centroids (geo_from_source = FALSE).
	land_prep_method is inferred from number_tillage (0 -> \"none\", >0 -> \"tillage\", NA left NA).
"

  uri <- "doi:10.7910/DVN/BBKJH0"
  group <- "agronomy"
  ff  <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
   data_organization = "AfricaRice",
   publication = NA,
   project = "EiA",
   data_type = "on-farm experiment",
   treatment_vars = "herbicide_used; variety; planting_method; N_fertilizer;P_fertilizer;K_fertilizer",
   response_vars = "yield", 
   carob_completion = 100,
   carob_contributor = "Blessing Dzuda; Kora Simperegui",
   carob_effort = NA,
   carob_date = "2025-05-30",
   design = NA
  )
  
  f <- ff[basename(ff) == "data.xls"]
  r <- carobiner::read.excel(f, na= c("n/a", "no data"))

    d <- data.frame(
      hhid= as.character(r$HHID),
      country= r$country_name,
      adm1= r$first_level_administrative_unit,
      longitude = round(as.numeric(gsub(",", ".", r$longitude)), 4),
      latitude = round(as.numeric(gsub(",", ".", r$latitude)), 4),
      geo_from_source = TRUE,
      season= r$season,
      variety= r$variety_used,
      rep=as.integer(r$replicate),
      treatment= r$experimental_treatment_name,
      planting_method= tolower(r$planting_method),
      planting_date= as.character(r$sowing_date),
      transplanting_date= as.character(r$transplanting_date),
      harvest_date= as.character(r$harvest_date),
      land_prep_method=as.character(r$number_tillage),
      N_fertilizer= r$n_applied_kg_ha,
      P_fertilizer= r$p_applied_kg_ha,
      K_fertilizer= r$k_applied_kg_ha,
      yield = r$`yield_at_14%_moisture_content_kg_ha`,
      herbicide_used = grepl("herbicide", r$land_preparation_clearing),
      weeding_times = as.integer(r$number_weeding),
      irrigated = grepl("irrigated", tolower(r$production_system)),
      fertilizer_cost = r$total_fertilizer_cost_usd_ha,
      trial_id = paste(r$use_case_name, r$activity_name, r$activity_type, sep = "-")
    ) 
   
    # For the land preparation, the number of tillage was used as a proxy: 0 for "none", >0 for "tillage", NA left NA
    d$land_prep_method[d$land_prep_method == "0"] <- "none"
    d$land_prep_method[!is.na(d$land_prep_method) & d$land_prep_method != "none"] <- "tillage"
    
    
    d$fertilizer_used <- !(d$K_fertilizer == 0 & d$N_fertilizer == 0 & d$P_fertilizer == 0)
    d$fertilizer_type <- ifelse(d$fertilizer_used, "NPK;urea", "none")
    d$currency <- "USD"
    
    d$season <- ifelse(d$season=="dry season","dry","wet")
    d$planting_method <- ifelse(d$planting_method=="direct","direct seeding","transplanting")
    d$country <- gsub("Cote d'Ivoire","Côte d'Ivoire",d$country)
    d$on_farm <- TRUE
    d$is_survey <- FALSE
    d$crop <- "rice"
    d$yield_part <- "grain"
    d$yield_moisture <- 14
    
    ### fixing incorrect coordinates (conflict errors) 
    i <- grepl("Bama", d$adm1) & grepl("Burkina Faso", d$country)
    d$longitude[i] <- -abs(d$longitude[i])
    i <- grepl("Sikasso", d$adm1) & grepl("Mali", d$country)
    d$longitude[i] <- -abs(d$longitude[i])
    
    geo <- data.frame(
      country = c("Sierra Leone", "Sierra Leone", "Ghana", "Nigeria"),
      adm1 = c("North West", "Southern", "Northern", "Nasarawa"),
      lon = c(-12.70098, -11.9802, -0.2859, 8.1873),
      lat = c(9.12379, 7.7798, 9.4628, 8.4989),
      geo_uncertainty = c(117178, 153729, 145430, 158136),
      geo_source = c("Google Maps", rep("GADM 4.1, adm1", 3)),
      geo_from = FALSE
    )
    
    d <- merge(d, geo, by = c("adm1", "country"), all.x = TRUE)
    x <- !is.na(d$lon) & (is.na(d$longitude) | d$longitude %in% c(-8.4622, -8.7155, -8.6588, -8.7168, -8.6579, -8.6941, -8.7180, -8.9488, -8.9484, -8.9487, -8.9493, -8.9490, -9.0620, -9.0560, -9.1022, -8.5745, -8.5226, -9.1143, -9.0378, -8.1359, -8.4646, -8.5243, -8.5276, -8.5245, -8.5050, -8.4660, -7.3014, -7.3010, -7.2112, -7.2916, -7.2826, -7.2640, -7.2621, -7.2550, 1.1190))
    
    d$longitude[x] <- d$lon[x]
    d$latitude[x] <- d$lat[x]
    d$geo_from_source[x] <- d$geo_from[x]
    d$lon <- d$lat <- d$geo_from <- NULL
    
	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
