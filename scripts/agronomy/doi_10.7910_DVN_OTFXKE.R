# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {


"This dataset contains soil health data set from multiple agronomic trials conducted in different regions in Kenya. It captures information on crop yield responses to cropping systems, field management practices, fertilizer regimes, manure, crop residues, and lime, across different agro-ecological conditions, seasons, and years. The data is suitable for soil health related analysis, yield modelling, and evaluation of sustainable land management practices."

issues <- "
	1. Missing data(NA) from raw dataset in fertilizers,yield,longitude,latitude.
	On-farm status is not in the file and the studies are heterogeneous, so on_farm is not set.

	168 rows still have missing adm3, location, and geographic coordinates (longitude and latitude)
"

	uri <- "doi:10.7910/DVN/OTFXKE"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)
	
	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIAT;IITA",
		publication = NA,
		project = NA,
		data_type = "compilation",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield", 
		carob_completion = 100,
		carob_contributor = "Blessing Dzuda",
		carob_effort = NA,
		carob_date = "2025-05-31",
		notes = NA, 
		design = NA
	)
	
	f <- ff[basename(ff) == "02a. Kenya soil health data.csv"]
	r <- read.csv(f, sep = ";")
	r[r == ""] <- NA
	r <- as.data.frame(
		lapply(r, function(x) {
			if (is.character(x)) gsub(",", ".", x) else x
		}))
	
	d <- data.frame(
		country = "Kenya",
		adm3=r$Area,
		location=r$location,
		planting_date=r$planting_date,
		harvest_date=r$harvest_date,
		season=r$Season,
		rep=as.integer(r$rep),
		crop=tolower(r$crop),
		variety=r$variety,
		intercrops=r$intercrops,
		previous_crop=r$previous_crop,
		crop_rotation=r$crop_rotation,
		yield=r$Grain_yield.kg.ha.,
		fertilizer_type=r$fertilizer_type,
		N_fertilizer=as.numeric(r$N_fertilizer),
		P_fertilizer=as.numeric(r$P_fertilizer),
		K_fertilizer=as.numeric(r$K_fertilizer),
		inoculated=r$inoculated,
		irrigated=r$irrigated,
		land_prep_method=r$land_prep_method,
		mulch=r$mulch,
		mulch_type=r$mulch_type,
		soil_texture=r$soil_texture,
		soil_type=r$soil_type,
		previous_crop_residue_management=tolower(r$Residue),
		residue_prevcrop=as.numeric(r$Residue_amount.t.ha.)*1000,
		soil_pH=as.numeric(r$soil_pH),
		reference = r$Study_Source,
		lime = r$lime.t.ha.,
		treatment = trimws(r$treatment)

### the below should have been included in the original script, but they can be omitted 
## as the *new* data (not the data taken from Carob) does not have them; and we remove the Carob data anyway
		#Zn_fertilizer 
		#S_fertilizer 
		#B_fertilizer 
		#Ca_fertilizer 
		#Mg_fertilizer 
		#Fe_fertilizer 
		#Mn_fertilizer 
		#N_organic 
		#P_organic 
		#K_organic 
		#Ca_organic 
		#Mg_organic 
		#OM_used 
		#OM_amount 
		#irrigation_amount 
		#irrigation_dates 
	)

	i <- is.na(d$yield)
	d$yield[i] <- r$fw_yield[i]

	#cleaning location names
	location_lookup <- c(
	  "MachangÂ’a"= "Machang’a",
	  "Kand"= "Kandara",
	  "Sidi"= "Sidindi",
	  "Nai Farm"= "Naivasha",
	  "Bondo (Nyanza)"= "Bondo",
	  "Kakamega (Western)"= "Kakamega",
	  "Migori (Nyanza)"= "Migori",
	  "Teso (Western)"= "Teso",
	  "Bungoma (Western)"= "Bungoma",
	  "Butere (Western)"= "Butere",
	  "Kakamega South (Western)"= "Kakamega South",
	  "Bungoma (Western Kenya)"= "Bungoma",
	  "Butula (Western)"= "Butula",
	  "Rarieda (Nyanza)"= "Rarieda",
	  "Kisumu West (Nyanza)"= "Kisumu West",
	  "Gem (Nyanza)"= "Gem",
	  "Teso North (Western)"= "Teso North",
	  "Bungoma (Bungoma)"= "Bungoma",
	  "Webuye (bungoma)"= "Webuye",
	  "Migori (South Nyanza)"= "Migori",
	  "Mumias (Western)"= "Mumias",
	  "Migori (Western)"= "Migori",
	  "Migori (Rangenya)"= "Migori",
	  "Migori (Uriri)"= "Uriri",
	  "Mumias (Isongo)"= "Mumias",
	  "KALRO. Embu"= "Embu",
	  "Kari"= "Kabete",       
	  "Kyeni-Mweru"= "Kyeni",
	  "Mworoga-Mariani"= "Mariani",
	  "Madeya "= "Madeya"
	)
	
	d$location <- trimws(d$location)
	d$location <- ifelse(d$location %in% names(location_lookup),
	                           location_lookup[d$location],d$location)
	
	loc=data.frame(
	  location= c("Machang’a","Nyabeda","Kirege","Kigogo","Kandara","Chuka","Embu",
	              "Kyeni","Mariani","Kanduyi","Ugunja","Kabete","Asembo","Sidindi",
	              "Bondo","Kakamega","Migori","Teso","Bungoma","Butere","Kakamega South",
	              "Butula","Rarieda","Kisumu West","Gem","Teso North","Webuye","Mumias","Uriri",
	              "Kiboko","Nyamninia","Cox","Davidson","Hulme","Kiminini","Leys","Naivasha",
	              "Russell","Sabwani","Strong","Menengai","Nandi Hills","Tinderet","Chesumei","Madeya"),
	  longitude=c(37.6586, 34.4032, 37.6227, 34.9286, 37.0021, 37.6546, 37.4596, 37.5828, 37.7557, 34.5750, 
	              34.2966, 36.7129, 34.3838, 34.3894, 34.2742, 34.7520, 34.4753, 34.1114, 34.5584, 34.4919, 
	              34.7520, 34.3352, 34.3532, 34.6635, 34.6082, 34.1114, 34.7796, 34.4877, 34.4420, 37.7231, 
	              34.5182, 34.8900, 35.0000, 34.9500, 34.9259, 34.9200, 36.4330, 35.1000, 34.8855, 34.9500, 
	              36.0953, 35.1764, 35.3466, 35.1047, 34.3986 ),
	  latitude=c(-0.7777, 0.1272, -0.3379, 0.7895, -0.8964, -0.3229, -0.5388, -0.4036, -0.3187, 0.5421,  # Kanduyi
	             0.1811, -1.2188, -0.1794, 0.1542, -0.0998, 0.2829, -1.0707, 0.4607, 0.5695, 0.2198, 0.2000,  # Kakamega South (approx)
	             0.3416, -0.1389, -0.0768, -0.6122, 0.4607, 0.5992, 0.3332, -0.9522, -2.2103, 0.1106, 1.0200,  # Cox (approx)*
	             0.9800, 1.0000, 0.8935, 0.9500, -0.7194, 0.5000, 1.0597, 0.9700, -0.2261, 0.1031, -0.0304,  # Tinderet
	             0.2035, 0.1444))
	
	d <- merge(d, loc, by="location", all.x = TRUE)
	
#cleaning the planting date column
	i <- grep("/", d$planting_date)
	d$planting_date[i] <- as.character(as.Date(d$planting_date[i], "%d/%m/%Y"))
	i <- grep("/", d$harvest_date)
	d$harvest_date[i] <- as.character(as.Date(d$harvest_date[i], "%d/%m/%Y"))

	d$lime[d$lime==500] <- 0.5
	d$lime <- as.numeric(d$lime) * 1000

	#adding fertilizer based on treatment names
	# Farmers_Practice NAs are intentionally left as-is (unknown management).
	
	# Parse N, P, K values encoded directly in treatment name e.g. "90N22.5P30K"
	parse_npk <- function(trt, nutrient) {
	  pattern <- paste0("([0-9.]+)", nutrient)
	  m <- regmatches(trt, regexpr(pattern, trt))
	  ifelse(length(m) == 0, NA_real_, as.numeric(sub(nutrient, "", m)))
	}
	npk_pattern <- grepl("^[0-9]+N[0-9.]+P[0-9]+K", d$treatment)
	d$N_fertilizer[npk_pattern & is.na(d$N_fertilizer)] <-
	  sapply(d$treatment[npk_pattern & is.na(d$N_fertilizer)], parse_npk, "N")
	d$P_fertilizer[npk_pattern & is.na(d$P_fertilizer)] <-
	  sapply(d$treatment[npk_pattern & is.na(d$P_fertilizer)], parse_npk, "P")
	d$K_fertilizer[npk_pattern & is.na(d$K_fertilizer)] <-
	  sapply(d$treatment[npk_pattern & is.na(d$K_fertilizer)], parse_npk, "K")
	
	# DAP: supplies N and P only, K and lime are zero
	dap <- !is.na(d$treatment) & grepl("^DAP$", d$treatment, ignore.case = TRUE)
	d$K_fertilizer[dap & is.na(d$K_fertilizer)] <- 0
	d$lime[dap         & is.na(d$lime)]          <- 0
	
	# NPK (exact match only): no lime
	npk <- !is.na(d$treatment) & grepl("^NPK$", d$treatment, ignore.case = TRUE)
	d$lime[npk & is.na(d$lime)] <- 0
	
	# NP, NK, PK: missing nutrient is zero, lime is zero
	d$K_fertilizer[!is.na(d$treatment) & d$treatment == "NP" & is.na(d$K_fertilizer)] <- 0
	d$lime[!is.na(d$treatment)         & d$treatment == "NP" & is.na(d$lime)]          <- 0
	d$P_fertilizer[!is.na(d$treatment) & d$treatment == "NK" & is.na(d$P_fertilizer)] <- 0
	d$lime[!is.na(d$treatment)         & d$treatment == "NK" & is.na(d$lime)]          <- 0
	d$N_fertilizer[!is.na(d$treatment) & d$treatment == "PK" & is.na(d$N_fertilizer)] <- 0
	d$lime[!is.na(d$treatment)         & d$treatment == "PK" & is.na(d$lime)]          <- 0
	
	# Control treatments
	d$N_fertilizer[!is.na(d$treatment) & d$treatment == "Control 0N"   & is.na(d$N_fertilizer)] <- 0
	d$P_fertilizer[!is.na(d$treatment) & d$treatment == "Control 0N"   & is.na(d$P_fertilizer)] <- 0
	d$K_fertilizer[!is.na(d$treatment) & d$treatment == "Control 0N"   & is.na(d$K_fertilizer)] <- 0
	d$lime[!is.na(d$treatment)         & d$treatment == "Control 0N"   & is.na(d$lime)]          <- 0
	d$N_fertilizer[!is.na(d$treatment) & d$treatment == "Control 120N" & is.na(d$N_fertilizer)] <- 120
	d$P_fertilizer[!is.na(d$treatment) & d$treatment == "Control 120N" & is.na(d$P_fertilizer)] <- 0
	d$K_fertilizer[!is.na(d$treatment) & d$treatment == "Control 120N" & is.na(d$K_fertilizer)] <- 0
	d$lime[!is.na(d$treatment)         & d$treatment == "Control 120N" & is.na(d$lime)]          <- 0
  d$N_fertilizer <- as.numeric(d$N_fertilizer)
  d$K_fertilizer <- as.numeric(d$K_fertilizer)
	d$P_fertilizer <- as.numeric(d$P_fertilizer)
  
  d$on_farm <- NA
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE
	d$yield_moisture <- as.numeric(NA)
	d$season <- ifelse(d$season=="SR", "short rains", "long rains")
	d$crop <- gsub("vegetables", "vegetable", d$crop)
	d$crop_rotation[d$crop_rotation == "s"] <- NA
	d$yield <- as.numeric(gsub(",",".",d$yield))
	d$adm3 <- trimws(d$adm3)
	d$soil_pH <- as.numeric(d$soil_pH)
	
	crop_yield_part <- c(
	  "common bean"   = "seed",
	  "soybean"       = "seed",
	  "maize"         = "grain",
	  "wheat"         = "grain",
	  "sweetpotato"   = "tubers",
	  "sorghum"       = "grain",
	  "groundnut"     = "seed",
	  "cassava"       = "roots",
	  "millet"        = "grain",
	  "lablab"        = "seed",
	  "cowpea"        = "seed",
	  "finger millet" = "grain",
	  "sugarcane"     = "stems",
	  "tobacco"       = "leaves",
	  "kale"          = "leaves",
	  "potato"        = "tubers",
	  "vegetables"    = "leaves",
	  "vegetable"     = "leaves"
	)
	
	d$yield_part <- crop_yield_part[d$crop]
	
	# yield_isfresh: TRUE only for fresh-weight crops (tubers, roots, leaves)
	fresh_parts <- c("tubers", "roots", "leaves")
	d$yield_isfresh  <- d$yield_part %in% fresh_parts
  
	d <- unique(d)

	in_carob <- c("doi_10.5061_dryad.fg15tg2", "doi_10.18167_DVN1_DLTQWR", "doi_10.25502_20180814_1446_HJ", "doi_10.25502_6G5B-RM44_D", "doi_10.25502_DGQZ-YP49_D", "doi_10.25502_s0ra-cz37", "doi_10.25502_VMVB-SN23_D", "doi_10.5061_dryad.3692hh9", "doi_10.5061_dryad.j3tx95xhc", "doi_10.5061_dryad.rxwdbrvcj", "doi_10.7910_DVN_8AJQJJ", "doi_10.7910_DVN_GXUNAZ", "doi_10.7910_DVN_SOAWL6")
 
	d <- d[!(d$reference %in% in_carob), ]

	d$trial_id <- substr(d$reference, 1, 12)
	
	### fill missing lon and lat with adm3 available 
	
	geo <- data.frame(
	  adm3 = c("Mosop", "Nandi Hills", "Aldai", "Chesumei", "Tinderet", "Emgwen"),
	  lon = c(35.9225, 35.1655, 34.976, 35.1077, 35.2654,35.1011),
	  lat = c(-0.2658, 0.1150, 0.058, 0.2740, -0.0183, 0.1863),
	  geo_uncertainty = c(15105, 7235, rep(NA, 4)),
	  geo_source = c(rep("GADM 4.1, adm3", 2), rep(NA, 4)),
	  geo_from = FALSE
	)
	
	d <- merge(d, geo, by = "adm3", all.x = TRUE)
	x <- !is.na(d$lon) 
	
	d$longitude[x] <- d$lon[x]
	d$latitude[x] <- d$lat[x]
	d$geo_from_source[x] <- d$geo_from[x]
	d$lon <- d$lat <- d$geo_from <- NULL

	carobiner::write_files(path, meta, d, issues=issues)
}
