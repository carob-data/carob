# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"
The dataset includes agronomic and climatic records collected from 2015 to 2025, as well as soil data collected in 2015, 2023, and 2026. Data were collected at the AfricaRice research station in M'Bé, Bouaké, Côte d'Ivoire (7.8528° N, 5.1111° W), from a long-term experiment (LTE) established on upland rice-based cropping systems. The experiment was conducted in large plots, with an elementary plot size of 152 m². The LTE comprises a range of cropping systems differing in: • Soil tillage: conventional tillage (disc ploughing followed by harrowing) or no-till conservation agriculture; • Crop association and rotation: continuous rice cultivation or rice-maize rotations; • Cover crops: annual or perennial legume species; • Cropping season: sowing in March, June, or July; • Upland rice variety: NERICA 4 or WAB 56-50; • Fertilization: no fertilizer application or NPK fertilization; • Seed treatment: with or without fungicide and insecticide treatment. Agronomic data were obtained through field observations and measurements conducted within the LTE plots. 
"


issues <- "
	2025 F0+ and F1+ P-S-Ca rates are described in a comment, but System_Fertilization contains only F0 and F1, so that addition was not applied.
"

  uri <- "doi:10.7910/DVN/UNHWEI"
  group <- "agronomy"
  ff  <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "AfricaRice; CIRAD",
		publication = NA,
		project = "Sustainable and Diversified Rice-based Farming Systems",
		data_type = "experiment",
		treatment_vars = "land_prep_method;crop_rotation;seed_treatment;variety;N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield", 
		carob_completion = 100,
		carob_contributor = "Kora Simperegui",
		carob_effort = 12,
		carob_date = "2026-08-26",
		notes = NA, 
		design = NA
  )
  
  f1 <- ff[basename(ff) == "5 Agronomy 2015-2025-1.xls"]
  f2 <- ff[basename(ff) == "6 Soil  2015-1.xls"]
  f3 <- ff[basename(ff) == "7 Soil 2023-26-1.xls"]
  
  r1 <- suppressWarnings(carobiner::read.excel(f1, na= c("n/a", "no data", "NA", "nA", "NM", "CNE", "")))
  r2 <- carobiner::read.excel(f2, na= c("n/a", "no data", "NA", "nA", "NM", "CNE", ""))
  r3 <- carobiner::read.excel(f3, na= c("n/a", "no data", "NA", "nA", "NM", "CNE", ""))

  d <- data.frame(
    country= "Côte d'Ivoire",
    location = "M'be",
    plot_id = r1$Plot_ID,
    rep = as.integer(r1$Replicate),
    trial_id = as.character(r1$Year),
    latitude = 7.8528,
    longitude = -5.1111,
    geo_from_source = TRUE,
    crop = gsub("\\(|\\)", "", tolower(r1$Main_Crop)),
    intercrops = gsub("\\(|\\)", "", tolower(r1$Crop_Association)),
    intercrop_type = "unknown", # Type of intercropping (e.g. mixed, strip)
    variety= r1$Main_Crop_Variety,
    planting_date = r1$Main_Crop_Sowing, #as.Date(as.numeric(r1$Main_Crop_Sowing), origin = "1899-12-30"),
    emergence_date= r1$Emergence, #as.Date(as.numeric(r1$Emergence), origin = "1899-12-30"),
    flowering_date= r1$Flowering,
    maturity_date = r1$Maturity,
    harvest_date= r1$Harvesting,
	#Here the number of pods is per meter square. So we timed it per 10,000 to bring it per ha
    pod_density = r1$Nbpods_m_2*10000, 
    weeding_dates = r1$Weeding,
    weeding_done = !is.na(r1$Weeding),
    plant_height = r1$Average_Plant_Height_cm,
    plot_area_treated = r1$Treated_Plot_Size_m2,
    plot_area_non_treated = r1$Untreated_Plot_Size_m2,
    yield_treated = r1$`Treated_Plot_Yield_kg_ ha_1`,
    yield_non_treated = r1$`Untreated_Plot_Yield_kg_ ha_1`,
    grain_fill = (1 - r1$`%_Empty_Grains`) * 100, # proportion -> %
    # F0 is no fertilizer. F1 is N-P-K 104-21-30. F0+ and F1+ are not coded in System_Fertilization.
    # A recorded Soil_Tillage date is conventional tillage; a blank date is no-till (none).
    crop_rotation = r1$Cropping_System_Rotation,
    land_prep_method = ifelse(is.na(r1$Soil_Tillage), "none", "conventional"),
    N_fertilizer= ifelse(r1$System_Fertilization=="F0",0,104),
    P_fertilizer= ifelse(r1$System_Fertilization=="F0",0,21),
    K_fertilizer= ifelse(r1$System_Fertilization=="F0",0,30),
    S_fertilizer = 0,
    Ca_fertilizer = 0,
    irrigated = FALSE
  ) 
  
  # "+" joins crops grown together; "/" and "//" separate the phases of the rotation.
  # "sc" is a short-cycle note, and "(March)" is a sowing month.
  burnt <- grepl("straw burning", d$crop_rotation)
  retained <- grepl("straw retention", d$crop_rotation)
  d$previous_crop_burnt <- ifelse(burnt, TRUE, ifelse(retained, FALSE, NA))
  rot <- tolower(d$crop_rotation)
  rot <- gsub("\\s*\\([^)]*\\)", "", rot)
  rot <- gsub(" sc", "", rot)
  rot <- gsub(" with tillage and straw burning", "", rot)
  rot <- gsub(" with tillage and straw retention", "", rot)
  rot <- gsub("\\s*//\\s*", ";", rot)
  rot <- gsub("\\s*/\\s*", ";", rot)
  rot <- gsub("\\s*\\+\\s*", "_", rot)
  rot <- gsub("stylo", "stylosanthes", rot)
  d$crop_rotation <- trimws(rot)

  #The name of the crops is not standardized. We need to do it in first place (both crop and intercropped)
  d$intercrops <- gsub("\\s*\\+\\s*", "_", d$intercrops) # Standardize spacing around the "+" sign
  
  # Keep only the crop occurring after "+" if there is no "+", return a blank
  d$intercrops <- ifelse(grepl("_", d$intercrops), trimws(sub("^[^_]*_", "", d$intercrops)), "")    
  d$intercrops[d$intercrops == "v. radiata"] <- "mung bean"
  d$intercrops <- gsub("stylo", "stylosanthes", d$intercrops)
  d$intercrops[d$intercrops == ""] <- NA
  d$intercropped <- !is.na(d$intercrops) 
  
  d$crop[d$crop == "stylo"] <- "stylosanthes"

  #No application of fertilizer for experiments with K_fertilizer = N_fertilizer = P_fertilizer == 0
  d$fertilizer_used <- !(d$K_fertilizer == 0 & d$N_fertilizer == 0 & d$P_fertilizer == 0)  
  d$on_farm <- FALSE
  d$is_survey <- FALSE
  d$yield_isfresh <- TRUE
  d$yield_part <- "grain"
  d$yield_part[d$crop == "cassava"] <- "roots"
  d$yield_part[d$crop %in% c("pigeon pea", "dolichos")] <- "seed"
  d$yield_part[d$crop == "stylosanthes"] <- "aboveground biomass"
  
  # Convert date columns to character first so ifelse() does not strip POSIXct to Unix seconds
  date_vars <- c("emergence_date", "flowering_date", "maturity_date", "weeding_dates", "planting_date", "harvest_date")
  d[date_vars] <- lapply(d[date_vars], as.character)

  # Some inconsistencies were found in the dates. Below, I am fixing it
  d$maturity_date <- ifelse(d$maturity_date=="3/11/20017", "3/11/2017", d$maturity_date)
  d$harvest_date <- ifelse(tolower(d$harvest_date)=="no harvest", NA, d$harvest_date)
  d$planting_date <- ifelse(d$planting_date %in% c("Not sown (ants and bees)", "17"), NA, d$planting_date)
  d$flowering_date <- ifelse(d$flowering_date=="16/092018", "16/09/2018", d$flowering_date)
  
  # Some of the dates are converted to numerical values after loading the data while some were not. I fix it here
  convert_mixed_date <- function(x) {
    x <- trimws(as.character(x))
    x[x %in% c("-", "")] <- NA
    is_iso <- grepl("^\\d{4}-\\d{2}-\\d{2}", x)
    x[is_iso] <- substr(x[is_iso], 1, 10)
    x[is_iso & x < "1950-01-01"] <- NA_character_
    # Identify values already in D/M/YYYY or DD/MM/YYYY format and transform them to YYYY-MM-DD format
    is_date <- grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", x)
    x[is_date] <- format(as.Date(x[is_date], format = "%d/%m/%Y"), "%Y-%m-%d")
  
    # For values that are not already dates and are not NA, convert Excel serials (origin 1899-12-30)
    is_num <- !is_iso & !is_date & !is.na(x) & grepl("^\\d+(\\.\\d+)?$", x)
    nums <- as.numeric(x[is_num])
    x[is_num] <- ifelse(nums >= 18264, format(as.Date(nums, origin = "1899-12-30"), "%Y-%m-%d"), NA_character_)
    x[!is_iso & !is_date & !is_num] <- NA_character_
    x
  }
  
  # Now I apply it to all the variables recording date
  d[date_vars] <- lapply(d[date_vars], convert_mixed_date)
    
  # seed treatment / no seed treatment was done and yields as well as plot area size
  # were recorded for both. Here I will merge them and create the seed_treatment variable
  d$row_id <- seq_len(nrow(d))
  d <- reshape(d, varying = list(c("yield_treated", "yield_non_treated"), c("plot_area_treated", "plot_area_non_treated")),
    v.names = c("yield", "plot_area"), timevar = "seed_treatment",  times = c("treated", "untreated"),
	idvar = "row_id", direction = "long")
  rownames(d) <- NULL
  d$row_id <- NULL
  
  s_2015 <- data.frame(
    date = "2015",
    plot_id = r2$Plot_ID,
    depth_top = ifelse(r2$Horizon=="0-5 cm", 0, ifelse(r2$Horizon=="15-25 cm", 15, ifelse(r2$Horizon=="35-45 cm", 35, NA))),
    depth_bottom = ifelse(r2$Horizon=="0-5 cm", 5, ifelse(r2$Horizon=="15-25 cm", 25, ifelse(r2$Horizon=="35-45 cm", 45, NA))),
    soil_pH = r2$pH_H2O,
    soil_EC = r2$EC25_µs_cm_1 / 1000, # µS/cm -> mS/cm
    soil_SOC = r2$Organic_C_gkg_1_2015 / 10, # g/kg -> %
    soil_clay = r2$`Clay_%`,
    soil_silt = r2$`Silt_%`,
    soil_sand = r2$`Sand_%`,
    soil_bd = r2$Bulk_Density_g_cm_3)
  
  s_2023 <- data.frame(
    date = "2023",
    plot_id = r3$Plot_ID,
    depth_top = ifelse(r3$Horizon=="0 -5cm", 0, ifelse(r3$Horizon=="05-10 cm", 5, ifelse(r3$Horizon=="10 -20 cm", 10, ifelse(r3$Horizon=="20 -30 cm", 20, ifelse(r3$Horizon=="30 -50 cm", 30, NA))))),
    depth_bottom = ifelse(r3$Horizon=="0 -5cm", 5, ifelse(r3$Horizon=="05-10 cm", 10, ifelse(r3$Horizon=="10 -20 cm", 20, ifelse(r3$Horizon=="20 -30 cm", 30, ifelse(r3$Horizon=="30 -50 cm", 50, NA))))),
    soil_pH = r3$pH_H2O,
    soil_SOC = r3$Organic_C_gkg_1_2026 / 10, # g/kg -> %
    soil_clay = r3$`Clay_%`,
    soil_silt = r3$`Silt_%`,
    soil_sand = r3$`Sand_%`,
    soil_bd = r3$Bulk_Density_g_cm_3,   
    #The values below were initially in % and then converted to mg/kg as required by the terminag
    soil_Mn_total	= r3$`Mn_%`*10000, # indicates the percentage of Mn (percentage of total mass) measured by XRF
    soil_Mg_total	= r3$`Mg_%`*10000,
    soil_Mo_total	= r3$`Mo_%`*10000,
    soil_Fe_total	= r3$`Fe_%`*10000,
    soil_Cd_total	= r3$`Cd_%`*10000,
    soil_Pb_total	= r3$`Pb_%`*10000,
    soil_Cr_total	= r3$`Cr_%`*10000,
    soil_Co_total	= r3$`Co _%`*10000,
    soil_K_total	= r3$`K_%`*10000,
    soil_Ni_total	= r3$`Ni_%`*10000,
    soil_Cu_total	= r3$`Cu_%`*10000,
    soil_Zn_total	= r3$`Zn_%`*10000,
    soil_As_total	= r3$`As_%`*10000,
    soil_S_total	= r3$`S_%`*10000,
    soil_P_total	= r3$`P_%`*10000,
    soil_Al_total	= r3$`Al_%`*10000,	#To be added in the terminag
    soil_Ca_total	= r3$`Ca_%`*10000, # To be added in the terminag
    soil_Ti_total	= r3$`Ti_%`*10000, # To be added in the terminag
    soil_Se_total	= r3$`Se_%`*10000, # To be added in the terminag
    soil_Na_total	= r3$`Na_%`*10000 # To be added in the terminag
    )
  
  # Combine both soil data
  soil <- carobiner::bindr(s_2015, s_2023)
 
  # Add soil information to d
  #d <- merge(d, soil, by = c("plot_id", "date"), all.x = TRUE, sort = FALSE) # Some rows will be duplicated because different layers of soil were sampled and analyzed for that plot
  
  carobiner::write_files(path, meta, d, long=soil, issues=issues)
}
