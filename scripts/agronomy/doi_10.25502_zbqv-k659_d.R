# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Cassava best planting practices set 5

The African Cassava Agronomy Initiative (ACAI) aims at improving cassava root yield and quality, and cassava supply to the processing sector. The project has 6 use cases of which best planting practices (BPP) is one. BPP is focusing on guiding farmers in choosing best-suited planting practices for cassava, with a focus on tillage operations and in close relation with improved weed control recommendations.
"

notes <- "
	there also is soils data but it is not clear how to join it
"

	uri <- "doi:10.25502/zbqv-k659/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "ACAI",
		carob_effort = NA,
		carob_date = "2025-11-06",
		design = NA,
		data_type = "experiment",
		treatment_vars = "land_prep_method",
		response_vars = "yield;yield_marketable", 
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100	
	)
	

	f <- ff[basename(ff) == "bbp5_harvestdata.csv"]
	#f1 <- ff[basename(ff) == "treatment.csv"]
	#f2 <- ff[basename(ff) == "data_dictionary.csv"]

	r <- read.csv(f)
	#r1 <- read.csv(f2)
	#r2 <- read.csv(f3)

### process
	
	d <- data.frame(
		record_id = r$ID,
		country = r$Country,
		location = r$Site,
		plot_id = as.character(r$Plot_no),
		rep = r$Rep,
		plant_density = r$plants_m2*10000,# plant/ha
		fwy_leaves = r$Leaf_mass_fresh_m2*10000,
		fwy_stems = r$Stem_mass_fresh_m2*10000,
		yield_marketable = r$mass_roots_fresh_m2*10000,
		yield =  rowSums(r[, c("mass_roots_fresh_m2", "mass_bad_roots_fresh_m2")])*10000, 
		yield_isfresh = TRUE,
		latitude = r$Lat,
		longitude = r$Long,
		elevation = r$Altitude,
		trial_id = paste(r$Site, r$ID, sep = "-"), 
		planting_date = "2016", 
		on_farm = TRUE, 
		is_survey = FALSE, 
		crop = "cassava", 
		yield_part = "roots", 
		yield_moisture = as.numeric(NA),
		irrigated = NA, 
		geo_from_source = TRUE,
		#loc = gsub(" 1| 2", "", r$Site),
		trt = trimws(r$Plough)
	)

	t1 <- ifelse(d$trt == "DP", "double ploughing", ifelse(d$trt == "SP", "single ploughing", ""))
	t2 <- gsub("Ridge", "ridge tillage", gsub("Harrow", "harrowing", 
			gsub("/", ";", gsub("No/No|No/|/No", "", r$Sec_tillage))))
	t2[t2 == "harrowing;harrowing"] <- "double harrowing"
	t12 <- apply(cbind(t1, t2), 1, \(x) paste(x, collapse=";"))
	
	t12[t12 == ";"] <- "none"
	t12 <- gsub("^;|;$", "", t12)

	d$land_prep_method <- t12 

### Fixing long and lat 
	
	P <- carobiner::fix_name(d$latitude)	
	P <- gsub("N 7o 34' 30''", 7.575, P)
	P <- gsub("N 7o 34' 22''", 7.572, P)
	P <- gsub("N 8o 37' 4''", 8.617, P)
	P <- gsub("N 8o 35' 44''", 8.585, P)
	d$latitude <- as.numeric(P)

	P <- carobiner::fix_name(d$longitude)	
	P <- gsub("E 2o 51' 27''", 2.85 , P)
	P <- gsub("E 2o 51' 48''", 2.863, P)
	P <- gsub("E 3o 33' 10''", 3.552, P)
	P <- gsub("E 3o 36' 24''", 3.606, P)
	d$longitude <- as.numeric(P)		

	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)
	 
### process soil data from doi:10.25502/dedn-zq96/d
### this is a seperate URI that has the soils data for this experiment
	
	ff1  <- carobiner::get_data("doi:10.25502/dedn-zq96/d", path, group)
	f <- ff1[basename(ff1) == "bpp5_soildata_forckan.csv"]
	
	r1 <- read.csv(f)
	### process
	
	d1 <- data.frame(
	   #record_id = r1$ID,
	   country = r1$Country,
	   rep= r1$REP,
	   loc = r1$Site,
	   trt = r1$TRT,
	   depth_top = as.numeric(gsub("-| ", "", substr(r1$DEPTH_CM, 1, 2))),
	   depth_bottom = as.numeric(gsub("-", "", substr(r1$DEPTH_CM, 2, 5))),
	   soil_pH = r1$pH_H20_1_2_5,
	   soil_SOC = r1$OC_perc,
	   soil_N = r1$N_perc*10000,
	   soil_P = r1$MehP_ppm,
	   soil_P_method = "Mehlich3",
	   soil_K_exch = r1$K_coml_kg,
	   soil_Ca_exch = r1$Ca_coml_kg,
	   soil_Mg_exch = r1$Mg_coml_kg,
	   soil_sand = r1$Sand_perc,
	   soil_silt = r1$Silt_perc,
	   soil_clay = r1$Caly_perc
	)
	
	# we need to keep the two soil depths
	#agg <- aggregate(. ~ trt + rep + loc + country + soil_P_method, d1, 
	#                 function(x) mean(x))
	
	## there are four locations. We need to use them
	# merge soil data and yield data
	#d <- merge(d, agg, by= c("country", "loc", "rep", "trt"), all.x  = TRUE)
   
	d$trt <- d$loc <- NULL
	
	
	carobiner::write_files(path, meta, d, notes = notes)

}


