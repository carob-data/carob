# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Ethiopia Performance Trials 2016

Performance trials (N=52) in two zones (West Shewa and Jimma) in Ethiopia. Trials comprise four nutrient management treatments, namely control with zero fertilizer; and three fertilizer recommendations to achieve the same target yield based on regional fertilizer recommendation, a Nutrient Expert (IPNI software) based recommendation and a soil-test NE based recommendation.  Trials were conducted on-farm with four plots per farm. Observations include biomass and grain yields, as well as pre-sowing pH, nitrogen and phosphorus levels. Some N & K data are missing.
"


issues <- "
	Some files have not been processed because the fertilizer rate information is missing.
"

	uri <- "hdl:11529/10548390"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		carob_effort = NA,
		carob_date = "2026-06-08",
		design = NA,
		data_type = "experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield", 
		carob_contributor = "Cedric Ngakou",
		carob_completion = 80,	
		notes = "Some files have not been processed because the fertilizer rate information is missing."
	)
	

	f1 <- ff[basename(ff) == "TAMASA_ET_PT_2016F.xlsx"]
	f2 <- ff[basename(ff) == "TAMASA_NE_PT_Data_Ethiopia_2016 (Blurred).xlsx"]

	
	r1b <- carobiner::read.excel(f1, sheet="Plot layout")
	r1 <- carobiner::read.excel(f1, sheet="Variables")
	#r2 <- carobiner::read.excel(f1, sheet="Raw Data")
	r3 <- carobiner::read.excel(f1, sheet="Revised Data")
	r4 <- carobiner::read.excel(f1, sheet="Soil and fertilizer data", fix_names = TRUE)
	r5 <- carobiner::read.excel(f2, sheet="Variable list & description ")
	r6 <- carobiner::read.excel(f2, sheet="Data (NE database) ")
	#r7 <- carobiner::read.excel(f2, sheet="Data(source)-Omonada")
	#r8 <- carobiner::read.excel(f2, sheet="Data(source)-Kersa")
	#r9 <- carobiner::read.excel(f2, sheet="Data(source)-Bako RS")
	#r10 <- carobiner::read.excel(f2, sheet="Data(source)-Bako NRS")
	#r11 <- carobiner::read.excel(f2, sheet="Data(source)-Gobusayo RS")
	#r12 <- carobiner::read.excel(f2, sheet="Data(source)-Gobusayo NRS")
	#r13 <- carobiner::read.excel(f2, sheet="Data(source)-NOT Area 2")
	#r14 <- carobiner::read.excel(f2, sheet="Data(source)-IFA_NOT")
	#r15 <- carobiner::read.excel(f2, sheet="Data(source)-Bako_2016")
	#r16 <- carobiner::read.excel(f2, sheet="Data(source)-Jimma_2016")

	tn <- as.character(r3$`TN               (%)`)
	tn[tn == "."] <- NA
	d11 <- data.frame(
		adm1 = carobiner::fix_name(r3$Region, "title"),
		adm2 = carobiner::fix_name(r3$Zone, "title"),
		adm3 = carobiner::fix_name(r3$Districts, "title"),
		location = carobiner::fix_name(r3$Location, "title"),
		elevation = r3$Altitude,
		treatment = r3$Treatments,
		#shelling_percentage = r3$`Shelling factor`*100,
		yield_moisture = r3$`Grain MC(%)`,
		yield = r3$`Kernel yield       (kg/ha)`,
		fwy_total = r3$`Total Biomass Weight (kg)`*100, # kg/ha
		plot_area = 100, # m2
		soil_pH = r3$pH,
		soil_N_total = as.numeric(tn) * 10000, # % to mg/kg
		soil_P = r3$`Av. P (ppm)`,
		country = "Ethiopia",
		crop = "maize",
		planting_date = "2016",
		trial_id = paste(r3$`Crop Stand count`, r3$Districts, sep = "-"), 
		on_farm = TRUE, 
		is_survey = FALSE, 
		yield_part = "grain", 
		irrigated = NA
	)
	
	cols <- c("elevation" , "soil_pH", "soil_N_total", "soil_P")
	
	for(v in cols) {
	  i <- cumsum(!is.na(d11[[v]]))
	  d11[[v]] <- d11[[v]][match(i, i)]
	}
	d11$soil_pH <- round(as.numeric(gsub("^.$", NA, d11$soil_pH)), 3)
	d11$soil_N_total <- round(as.numeric(gsub("^.$", NA, d11$soil_N_total)), 3)
	
	rr <- reshape(r4, varying = c("Control", "NE.Recomm", "Regional.Recom", "Soil.Test.Based.Recom"), v.names = "NPK",
	              timevar = "Treatments",
	              times = c("Control", "NE Recommendation", "Regional Recommendation", "Soil Test Based Recommendation"),
	               direction = "long")
	rownames(rr) <- NULL
	
	d12 <- data.frame(
	  location = carobiner::fix_name(rr$Peasant.Association, "title"),
	  soil_pH = rr$pH.1.2.5.water,
	  soil_N_total = as.numeric(rr$TN..pct) * 10000, # % to mg/kg
	  soil_P = rr$Av.P.ppm,
	  NPK = rr$NPK,
	  treatment = rr$Treatments
	  
	)

	d1 <- merge(d11, d12, by= intersect(names(d11), names(d12)), all.x = TRUE)
	tmp <- do.call(rbind, strsplit(d1$NPK, split = "-"))
	d1$N_fertilizer  <- as.numeric(tmp[, 1])
	d1$P_fertilizer  <- as.numeric(tmp[, 2]) / 2.29 # P2O5 to P
	d1$K_fertilizer  <- as.numeric(tmp[, 3]) / 1.2051 # K2O to K
	d1$NPK <- NULL
	### 

	d2 <- data.frame(
	  planting_date = r6$Date,
	  country = r6$Country,
	  adm1 = carobiner::fix_name(r6$Region, "title"),
	  adm2 = carobiner::fix_name(r6$`Province/State`, "title"),
	  adm3 = carobiner::fix_name(r6$`Municipality/District`, "title"),
	  location = carobiner::fix_name(r6$`Location/Site name`, "title"),
	  crop = tolower(r6$Crop),
	  variety_type = r6$`Variety type`,
	  latitude = r6$Latitude,
	  longitude = r6$Longitude,
	  soil_pH = r6$Soil_pH,
	  previous_crop_residue_perc = as.numeric(gsub("Removed all", NA, r6$Residue_tc)),
	  land_prep_method = tolower(r6$Tillage),
	  soil_texture = r6$soil_texture,
	  soil_color = r6$soil_color,
	  soil_P = r6$P_soil_value,
	  N_fertilizer_ST = r6$ST_N_NPK,
	  P_fertilizer_ST = r6$ST_P_NPK,
	  K_fertilizer_ST = r6$ST_K_NPK,
	  yield_ST = r6$GY_ST*1000,
	  N_fertilizer_FP = r6$FP_N_NPK,
	  K_fertilizer_FP = r6$FP_K_NPK,
	  P_fertilizer_FP = r6$FP_P_NPK,
	  yield_FP = r6$GY_FP*1000,
	  N_fertilizer_SR = r6$SR_N_NPK,
	  P_fertilizer_SR = r6$SR_P_NPK,
	  K_fertilizer_SR = r6$SR_K_NPK,
	  yield_SR = r6$GY_SR*1000,
	  N_fertilizer_cnt = 0,
	  P_fertilizer_cnt = 0,
	  K_fertilizer_cnt = 0,
	  yield_cnt = r6$GY_control*1000,
	  geo_from_source = TRUE,
	  trial_id = paste(r6$Data_no., r6$`User name`, sep = "-"), 
	  on_farm = TRUE, 
	  is_survey = FALSE, 
	  yield_part = "grain", 
	  irrigated = NA
	  
	  
	)
	
	dd <- reshape(d2, varying = list(c("N_fertilizer_ST", "N_fertilizer_FP", "N_fertilizer_SR", "N_fertilizer_cnt"), c("P_fertilizer_ST", "P_fertilizer_FP", "P_fertilizer_SR", "P_fertilizer_cnt"),
	                                 c("K_fertilizer_ST", "K_fertilizer_FP", "K_fertilizer_SR", "K_fertilizer_cnt"),
	                                 c("yield_ST", "yield_FP", "yield_SR", "yield_cnt")),
	              v.names = c("N_fertilizer", "P_fertilizer", "K_fertilizer", "yield"),
	              timevar = "treatment",
	              times = c("Soil Test Recommendation", "Farmer's pratices", "State recommendation", "control"),
	              direction = "long")
	
	rownames(dd) <- NULL
	dd$id <- NULL
	dd$P_fertilizer <- dd$P_fertilizer / 2.29
	dd$K_fertilizer <- dd$K_fertilizer / 1.2051
	
	
	d <- carobiner::bindr(d1, dd)
	
	d$soil_texture <- gsub("Clayey|Cleyey", "clay", d$soil_texture)
	d$soil_texture <- gsub("Loamy", "loam", d$soil_texture)
	
	## Adding missing long and lat coordinate using location
	geo <- data.frame(
	  location = c("Gambela Tare", "Ongobo Bakanisa", "Sombo Kejo", "Bari abbo", "Tulu Sangota", "Saden Kite", "cheka dimtu", "Oda Haro", "Babo", "Tikur Balto", "Goro Seden", "Soyoadami", "Waktola", "Kejelo", "Bechera, wayu"),
	  long = c(37.0167, 36.9925, 36.9820, 37.08, 38.6500, 37.14, 37.0333, 35.16667, 37.0158, 37.244861,37.210083 , 37.1940, 37.033, 36.7949, 39.1167 ),
	  lat = c(9.0667, 9.0992, 9.1700, 9.12,  9.3167, 9.12, 9.0667, 9.56667, 7.7197, 7.669250, 7.67665, 7.7260, 8.2500, 7.7060, 9.0167)
	)
	
	d <- merge(d, geo, by= "location", all.x = TRUE)
	i <- is.na(d$longitude)| is.na(d$latitude)
	d$longitude[i] <- d$long[i]
	d$latitude[i] <- d$lat[i]
	d$geo_source[i] <- "Google Maps"
	d$geo_from_source[i] <- FALSE
	d$lat  <- d$long  <- NULL
	
	## use adm3 to fill geo coordinates for unknown location 
	geo1 <- data.frame(
	  adm3 = c("Kersa", "Omo Nada", "Sekoru", "Tiro Afeta","Bako Tibe" , "Ilu Galen", "Gobu Sayo"),
	  lon = c(37.0021, 37.2238, 37.4460, 37.2628, 37.1510, 37.3303, 36.982),
	  lat = c(7.7676, 7.5385, 8.0053, 7.9720, 9.0841, 8.9975, 9.170),
	  geo_uncertainty = c(25576, 29464, 44137, 25579, 18615, NA, NA),
	  geo_s = c(rep("GADM 4.1, adm3", 5), rep("Google Maps", 2))
	)
	
	d <- merge(d, geo1, by= "adm3", all.x = TRUE)
	i <- is.na(d$longitude)| is.na(d$latitude)
	d$longitude[i] <- d$lon[i]
	d$latitude[i] <- d$lat[i]
	d$geo_source[i] <- d$geo_s[i]
	d$geo_from_source[i] <- FALSE
	d$lat  <- d$lon  <-  d$geo_s <- NULL
	
	## Fix admin names and coordinates 
	#1. Harmonise admin names: "Bako"/"Jimma" in adm1 are zones, not regions
	bk <- d$adm1 %in% "Bako"
	jm <- d$adm1 %in% "Jimma"
	d$adm2[bk] <- "West Shewa"
	d$adm2[jm] <- "Jimma"
	d$adm1[bk | jm | d$adm1 %in% "Oromiya"] <- "Oromia"
	d$adm2[d$adm2 %in% "West Showa"] <- "West Shewa"
	
	#2. One point per woreda for coarse / misplaced coordinates
	# Sources:
	# Kersa (Jimma)  -> https://www.geonames.org/8643773
	# Omo Nada       -> https://www.geonames.org/329881
	# Sekoru         -> https://www.geonames.org/328963
	# Tiro Afeta     -> https://www.geonames.org/8643769
	# Bako Tibe      -> https://www.geonames.org/8643697)
	# Gobu Sayo      -> dataset point 36.9925, 9.0992 
	# Ilu Galen      -> dataset point 37.3303, 8.9975 
	woreda_pt <- data.frame(
		adm3 = c("Bako Tibe", "Gobu Sayo", "Ilu Galen", "Kersa", "Omo Nada", "Sekoru", "Tiro Afeta"),
		lon  = c(37.151,   36.9925, 37.3303, 37.0833, 37.25,  37.4167, 37.3333),
		lat  = c(9.0841,   9.0992,  8.9975,  7.75,    7.6333, 7.9167,  7.9167)
	)
	
	near <- function(x, y) abs(x - y) < 1e-3
	coarse <- near(d$longitude, round(d$longitude, 1)) & near(d$latitude, round(d$latitude, 1))
	# misplaced points
	wrong <- (d$adm3 %in% "Bako Tibe" & (near(d$longitude, 35.16667) | near(d$longitude, 38.65))) |
		(d$adm3 %in% "Omo Nada"  & near(d$latitude, 8.25)) |
		(d$adm3 %in% "Tiro Afeta" & near(d$longitude, 37.0158) & near(d$latitude, 7.7197))
	
	i <- match(d$adm3, woreda_pt$adm3)
	r <- (coarse | wrong) & !is.na(i)
	d$longitude[r] <- woreda_pt$lon[i[r]]
	d$latitude[r]  <- woreda_pt$lat[i[r]]
	
	carobiner::write_files(path, meta, d, issues=issues)
}

