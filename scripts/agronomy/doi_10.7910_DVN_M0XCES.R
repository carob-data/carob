# R script for "carob"

carob_script <- function(path) {

"The dataset contains six datasheets with different types of data i.e., cropping system physiological characteristics, gross margins, soil nutrient characterization, seasonal physical conditions of the soil, soil water infiltration and seasonal weather conditions. The data will be helpful in assessing how the different Climate Smart Agricultural practices (CSA) affect crop physiological characteristics, yield, and soil physical attributes.

11 The cropping system physiological characteristic datasheet contains data on maize leaf chlorophyll measurements using SPAD and soil moisture and temperature reading using time domain reflectometry.

2. The gross margin datasheet contains data on yields of the different plant (maize, beans and pigeon pea) components (grain, stover, maize toppings, haulms, stalks and husks). The different components were converted into gross revenue using the farm gate prices of each parameter.

3. The soil nutrient characterization datasheet contains data on soil nutrient content at 0-20 cm depth which was sampled at block level during planting.

4. The seasonal physical conditions of soil datasheet has data on daily soil physical conditions i.e., soil moisture, temperatures and bulk electrical conductivity during the cropping season. This data was measured at a meteorological station located in the low altitude-low rainfall eco-zone of Babati.

5. The soil water infiltration datasheet indicates the rate of water infiltrating under two suctions i.e., -2 cm sec2 and -6 cm sec2 using mini-disc infiltrometer at field level.

6. The seasonal weather condition indicates daily weather data collected in three agro-ecological conditions of Babati during the 2019 long rain season."


issues <- "
	Slow-release N formulation, MSN micronutrient rates (MSN, Cowpea Relay), and weather-guided maize cultivar are not quantified in the codebook and remain only in treatment.
"

notes <- "
	Treatment management (50 kg N/ha, 20 kg P/ha, varieties, tied ridges, cowpea relay) comes from 01_Codes_Trial_2_Data_2019.xlsx.
	K_fertilizer, irrigated, and inoculated are not reported in the dataset.
	Coordinates for Gallapo, Sabilo, and Long (weather table) are village-level estimates (geo_from_source = FALSE).
"

   uri <- "doi:10.7910/DVN/M0XCES"
   group <- "agronomy"
   ff <- carobiner::get_data(uri, path, group)
   
   meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
      project="AfricaRISING", 
      publication= NA, 
      data_organization = "ABC", 
      carob_contributor="Cedric Ngakou", 
      treatment_vars="variety;intercrops;land_prep_method",
      response_vars= "yield;fwy_residue",
      carob_effort = NA,
      carob_date="2024-05-14", 
      data_type="experiment",
      notes = NA
   )
   
   ### yield data 
	r1 <- carobiner::read.excel(ff[basename(ff)=="03_Gross Margins_Trial_2_Data_2019.xlsx"], fix_names=TRUE)

	d1 <- rbind(
		data.frame(
			crop = "maize",
			farmer = r1$Farmer.Name,
			location = r1$Ecozone,
			rep = as.integer(r1$Rep),
			treatment = r1$Trt_Descr,
			yield = r1$Mz.Grain_Yld.t.ha * 1000, # in kg/ha
			fwy_residue = r1$Mz.Stover_Yld.t.ha * 1000 # in kg/ha
		),
		data.frame(
			crop = "common bean",
			farmer = r1$Farmer.Name,
			location = r1$Ecozone,
			rep = as.integer(r1$Rep),
			treatment = r1$Trt_Descr,
			yield = r1$Bn.Grain.Yld.t.ha * 1000, # in kg/ha
			fwy_residue = r1$Bn.Haulm.Yld.t.ha * 1000 # in kg/ha
		),
		data.frame(
			crop = "pigeon pea",
			farmer = r1$Farmer.Name,
			location = r1$Ecozone,
			rep = as.integer(r1$Rep),
			treatment = r1$Trt_Descr,
			yield = r1$PP.Grain_Yld.t.ha * 1000, # in kg/ha
			fwy_residue = r1$PP.Stalks_Yld.t.ha * 1000 # in kg/ha
		)
	)

	# Cowpea Relay replaces common bean with cowpea (no bean planted)
	d1 <- d1[!(d1$crop == "common bean" & d1$treatment == "Cowpea Relay"), ]

	d1$country <- "Tanzania"
	d1$adm1 <- "Manyara"
	d1$adm2 <- "Babati"
	d1$on_farm <- TRUE
	d1$is_survey <- FALSE
	d1$irrigated <- NA
	d1$inoculated <- NA
	d1$yield_part <- "grain"  
	d1$yield_part[d1$crop %in% c("common bean", "pigeon pea")] <- "seed"
	d1$planting_date <- "2019"
	d1$trial_id <- paste(d1$location, gsub(" ", "", d1$farmer), d1$planting_date, sep = "_")

   ## From 01_Codes_Trial_2_Data_2019.xlsx
	d1$intercrops <- NA_character_
	d1$intercrops[d1$crop == "maize"] <- ifelse(d1$treatment[d1$crop == "maize"] == "Cowpea Relay", "cowpea; pigeon pea", "common bean; pigeon pea")
	d1$intercrops[d1$crop == "common bean"] <- "maize; pigeon pea"
	d1$intercrops[d1$crop == "pigeon pea"] <- ifelse(d1$treatment[d1$crop == "pigeon pea"] == "Cowpea Relay", "cowpea; maize", "common bean; maize")

	d1$variety <- NA_character_
	d1$variety[d1$crop == "maize" & d1$treatment != "Maize variety guided by regional weather forecast"] <- "Meru 513"
	d1$variety[d1$crop == "pigeon pea"] <- "Karatu"
	d1$variety[d1$crop == "common bean"] <- ifelse(d1$treatment[d1$crop == "common bean"] == "Selian 11", "Selian 11", "Jesica")

	d1$land_prep_method <- ifelse(d1$treatment == "Tied Ridges", "tied ridges", "conventional")

	# From 01_Codes_Trial_2_Data_2019.xlsx (50 kg N/ha and 20 kg P/ha across all treatments)
	d1$N_fertilizer <- 50
	d1$P_fertilizer <- 20
	d1$K_fertilizer <- as.numeric(NA)

   ## Add longitude and latitude    
	geo <- data.frame(
		location=c("Gallapo", "Sabilo" ), 
		longitude=c(35.853, 35.477), 
		latitude=c(-4.283, -4.346)
	)
	d1 <- merge(d1, geo, by="location", all.x = TRUE)
   d1$geo_from_source <- FALSE

# merge soil data and yield data
	r2 <- carobiner::read.excel(ff[basename(ff)=="05_Soil_Characterization_Trial_2_Data_2019.xlsx"], fix_names=TRUE)
	d2 <- data.frame(
		farmer = r2$Farmer.Name,
		location = r2$Ecozone, 
		rep = as.integer(r2$Reps),
		depth_top = 0,
		depth_bottom = 20,
		soil_pH = r2$pH, 
		soil_EC = r2$X.EC.Salts.uS.cm / 1000, # uS/cm -> mS/cm 
		soil_N_total = r2$pctN * 10000, # % -> mg/kg
		soil_SOC = r2$pctC,
		soil_P = r2$X.Phosphorus.Olsen.ppm, 
		soil_K = r2$Potassium.ppm, 
		soil_Ca = r2$Calcium.ppm, 
		soil_Mg = r2$Magnesium.ppm, 
		soil_Mn = r2$Manganese.ppm,
		soil_S = r2$Sulphur.ppm, 
		soil_Cu = r2$Copper.ppm, 
		soil_B = r2$Boron.ppm, 
		soil_Zn = r2$Zinc.ppm, 
		soil_Fe = r2$Iron.ppm, 
		soil_Na = r2$X.Sodium.ppm, 
		soil_CEC = r2$X.C.E.C.meq.100g
	)
	d <- merge(d1, d2, by=c("location", "farmer", "rep"), all.x = TRUE)
	d$farmer <- NULL

	w <- carobiner::read.excel(ff[basename(ff)=="07_Seasonal_Weather_2019_Trial_2_Data_2019.xlsx"], fix_names=TRUE)
	dw <- data.frame(
		country = "Tanzania",
		date = paste0(w$Measurement.Date, "-2019"),
		location = w$Ecozone,
		temp = w$Temperature.C,
		dewp = w$Dew.Point.C,
		prec = w$Rainfall.mm,
		rhum = w$Relative.Humidity.pct, 
		wspd = w$Wind.Speed.km.h / 3.6, #km/h -> m/s
		wdir = w$Wind.Direction.Deg,
		wgst = w$Wind.Gust.km.h / 3.6, #km/h -> m/s
		irad = w$Solar.Rad.wat.m2 # W/m2 = J s-1 m-2
	)
	dw$date <- as.Date(carobiner::eng_months_to_nr(dw$date), format="%d-%m-%Y") |> as.character()
	wgeo <- data.frame(
		location = c("Gallapo 1", "Gallapo 2", "Sabilo", "Long"),
		longitude = c(35.853, 35.853, 35.477, 35.4515),
		latitude = c(-4.283, -4.283, -4.346, -4.23025),
		geo_from_source = FALSE
	)
	dw <- merge(dw, wgeo, by = "location", all.x = TRUE)
	
	d$yield_isfresh <- as.numeric(NA) #needs to be checked
	d$yield_moisture <- as.numeric(NA) #needs to be checked

	carobiner::write_files(path, meta, d, wth=dw, issues=issues, notes=notes)   
}


