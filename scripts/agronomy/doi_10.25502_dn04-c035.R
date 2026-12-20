# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path){

"N2Africa was aimed at increasing biological nitrogen fixation and productivity of grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings which was aimed at increasing soil fertility.The trails were conducted in 11 African countries"

issues <- "
	FM_MOZ0149_IKU_CHITALA and FM_MOZ0149_IKU_MAMANE report harvest_date 2012-01-18 (2 days after planting, before weeding); set to NA.
	FM_MOZ0063_ZAM reports crop_1_area_harvested = 10 m2 (vs plot_size = 100 m2), giving 10,750-13,500 kg/ha soybean; kept as reported.
"

notes <- "
	Merged c_use_of_package_2.csv and e_harvest.csv on farm_id and plot_no.
	Converted mineral fertilizer product weights to elemental nutrients (SSP 10.5% P as stated in raw labels; urea 46% N); handled SSP entered in organic_fert_type on FM_MOZ0471_TEC plot 2.
	Imputed missing GPS coordinates in Gurue and Nametil (Mogovolas) and corrected misplaced Tete/Angonia/Macanga/Tsangano coordinates using GADM 4.1 centroids (geo_from_source = FALSE).
	Missing: yield_moisture is not reported in the dataset.
	Not processed: household demographics, livestock, farmer assessments, and crop spacing/germination tables.
"

	uri <- "doi:10.25502/dn04-c035"
	group <- "agronomy"
	ff <- carobiner::get_data(uri,path,group)
  
	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		project = "N2Africa",
		publication = NA,
		data_type = "on-farm experiment",
		response_vars = "yield",
		treatment_vars = "variety;inoculated;N_fertilizer;P_fertilizer;lime;gypsum",
		data_organization="AfricaRice;IITA;ICRAF;WUR",
		carob_contributor = "Effie Ochieng'",
		carob_effort = NA,
		carob_date="2022-09-09"
	)
	
	#read the data
	f0 <- ff[basename(ff) == "a_general.csv"]
	d0 <- read.csv(f0)
	f1 <- ff[basename(ff)== "b_info_site_2.csv"]
	d1 <- read.csv(f1)
	f2 <- ff[basename(ff) =="c_use_of_package_2.csv" ]
	d2 <- read.csv(f2)
	f3 <- ff[basename(ff) == "d_cropping_calendar.csv"]
	d3 <- read.csv(f3)
	f4 <- ff[basename(ff) == "e_harvest.csv"]
	d4 <- read.csv(f4)
	
	#processing the first dataset
	d0$trial_id <- d0$farm_id
	d0$adm2 <- carobiner::fix_name(d0$district, "title")
	d0$adm3 <- carobiner::fix_name(d0$sector_ward, "title")
	d0$longitude <- d0$gps_latitude
	d0$latitude <- -(d0$gps_longitude)
	d0$geo_from_source <- TRUE
	d0 <- d0[, c("trial_id", "adm2", "adm3", "latitude","longitude", "geo_from_source")]
	# EGB:
	# Completing lat long records...
	# g <- carobiner::geocode(country = "Mozambique",
	#          adm2 = del$adm2,
	#          adm3 = ifelse(is.na(del$adm3), del$adm2, del$adm3),
	#          location = ifelse(is.na(del$adm3), del$adm2, del$adm3))
	g <- data.frame(country = c("Mozambique", "Mozambique"),
	                adm2 = c("Mogovolas", "Gurue"),
	                adm3 = c("Nametil", "Gurue"),
	                location = c("Nametil", "Gurue"),
	                lon = c(39.3379, 36.9875),
	                lat = c(-15.7088, -15.4651),
	                geo_from_source = FALSE)
	i <- is.na(d0$longitude) | is.na(d0$latitude)
	ig <- i & d0$adm2 == "Gurue"
	im <- i & d0$adm2 == "Mogovolas" & d0$adm3 == "Nametil"
	d0$longitude[ig] <- g[g$adm2 == "Gurue" & g$adm3 == "Gurue", "lon"]
	d0$latitude[ig] <- g[g$adm2 == "Gurue" & g$adm3 == "Gurue", "lat"]
	d0$geo_from_source[ig] <- FALSE
	d0$longitude[im] <- g[g$adm2 == "Mogovolas" & g$adm3 == "Nametil", "lon"]
	d0$latitude[im] <- g[g$adm2 == "Mogovolas" & g$adm3 == "Nametil", "lat"]
	d0$geo_from_source[im] <- FALSE
	
	#processing the 2nd dataset
	d1$trial_id <- d1$farm_id
	d1$crop_rotation <- trimws(tolower(d1$main_crop_last_season))
	
	d1$crop_rotation[d1$crop_rotation == "maize, soybean"] <- "maize"
	d1$crop_rotation[d1$crop_rotation %in% c("soya", "soja", "soya bean", "soybean")] <- "soybean"
	d1$crop_rotation[d1$crop_rotation %in% c("ground nut", "ground nuts", "groundnuts")] <- "groundnut"
	d1$crop_rotation[d1$crop_rotation == "beans"] <- "common bean"
	d1$crop_rotation[d1$crop_rotation %in% c("", "no")] <- NA
	
	d1 <- d1[, c("trial_id","crop_rotation")]
	
	d4 <- d4[, c("farm_id","plot_no","crop_1_area_harvested","crop_1_weight_grain")]
	d2 <- merge(d2, d4, by = c("farm_id", "plot_no"))
	d2$trial_id <- d2$farm_id
	d2$plot_id <- as.character(d2$plot_no)
	d2$crop <- d2$crop_1
	d2$variety <- d2$variety_1
	
	d2$inoculated <- ifelse(d2$inoculant_used %in% c("Biagro", "Y", "Yes"), TRUE, 
					ifelse(d2$inoculant_used %in% c("N", "no"), FALSE, NA))
	
	# FM_MOZ0471_TEC plot 2 has SSP (4 kg) entered in organic_fert_type instead of mineral_fert_type
	j <- !is.na(d2$organic_fert_type) & d2$organic_fert_type == "SSP"
	d2$mineral_fert_type[j] <- "SSP"
	d2$mineral_fert_amount[j] <- d2$organic_fert_amount[j]

	#cleaning fertilizer types
	d2$mineral_fert_type <- carobiner::fix_name(d2$mineral_fert_type, "lower")
	
	d2$mineral_fert_type[d2$mineral_fert_type %in% c("urea", "ureia")] <- "urea"
	d2$mineral_fert_type[d2$mineral_fert_type %in% "yes"] <- "ssp"
	
	i <- grep("ssp", d2$mineral_fert_type)
	d2$mineral_fert_type[i] <- "SSP"
	
	i <- grep("no", d2$mineral_fert_type)
	d2$mineral_fert_type[i] <- "none"

	i <- d2$mineral_fert_type %in% c("lime", "cal")
	d2$mineral_fert_type[i] <- "lime"
	
	d2$fertilizer_type <- d2$mineral_fert_type

	d2$fertilizer_type[is.na(d2$fertilizer_type) & d2$mineral_fert_amount == 0] <- "none"

	d2$crop_1_area_harvested <- as.numeric(d2$crop_1_area_harvested)
	d2$crop_1_weight_grain <- as.numeric(d2$crop_1_weight_grain)
	
	d2$gypsum <- ifelse(d2$fertilizer_type == "gypsum", d2$mineral_fert_amount, 0)
	d2$gypsum <- (10000 / d2$crop_1_area_harvested) * d2$gypsum
	
	d2$lime <- ifelse(d2$fertilizer_type == "lime", d2$mineral_fert_amount, 0)
	d2$lime <- (10000 / d2$crop_1_area_harvested) * d2$lime
	
	d2$K_fertilizer <- 0

	# SSP 10.5% elemental P (stated in raw mineral_fert_type labels "SSP 10,5%" / "P-SSP (10,5%)")
	d2$P_fertilizer <- ifelse(d2$fertilizer_type == "SSP", d2$mineral_fert_amount * 0.105, 0) 
	d2$P_fertilizer <- (10000 / d2$crop_1_area_harvested) * d2$P_fertilizer
	
	# Urea 46% elemental N
	d2$N_fertilizer <- ifelse(d2$fertilizer_type == "urea", d2$mineral_fert_amount * 0.46, 0) 
	d2$N_fertilizer <- (10000 / d2$crop_1_area_harvested) * d2$N_fertilizer
	
	d2$yield <- (10000 / d2$crop_1_area_harvested) * d2$crop_1_weight_grain
	
	d2 <- d2[, c("trial_id","plot_id","crop","variety","inoculated","lime","gypsum","P_fertilizer", "K_fertilizer","N_fertilizer","fertilizer_type", "yield")]
	
	d3$trial_id <- d3$farm_id
	d3$planting_date <- ifelse(d3$date_planting_yyyy == 0, NA, paste(d3$date_planting_yyyy, sprintf("%02d", d3$date_planting_mm), sprintf("%02d", d3$date_planting_dd), sep = "-"))
	d3$harvest_date <- ifelse(d3$date_harvest_yyyy == 0, NA, paste(d3$date_harvest_yyyy, sprintf("%02d", d3$date_harvest_mm), sprintf("%02d", d3$date_harvest_dd), sep = "-"))
	# FM_MOZ0149_IKU_CHITALA & FM_MOZ0149_IKU_MAMANE have impossible harvest_date 2012-01-18 (2 days after planting, before weeding 2012-02-15)
	d3$harvest_date[d3$trial_id %in% c("FM_MOZ0149_IKU_CHITALA", "FM_MOZ0149_IKU_MAMANE")] <- NA
	
	d3 <- d3[,c("trial_id","planting_date","harvest_date")]
		
	d <- merge(d0, d1, "trial_id")
	d <- merge(d, d2, "trial_id")
	d <- merge(d, d3, "trial_id")
	
	d$country <- "Mozambique"
	d$crop <- carobiner::fix_name(d$crop, "lower")
	d$crop[grepl("soybean", d$crop)] <- "soybean"
	
	## Fixing incorrect coordinate 
	d$geo_source <-  NA
	i <- which(grepl("Angonia", d$adm2) & (d$longitude %in% c(34.2, 34.3, 34.1, 34.6, 34.8, 34.7)| d$latitude %in% c(-14.4, -14.6, -14.3, -14.8, -14.1)))
	d$longitude[i] <- 34.1603	
	d$latitude[i] <- -14.6728
	d$geo_from_source[i] <- FALSE
	d$geo_source[i] <- "GADM 4.1, adm2"
	  
	i <- which(grepl("Macanga", d$adm2) & (d$longitude %in% c(34.2, 34.3, 34.1, 34.6, 34.8, 34.7)| d$latitude %in% c(-14.4, -14.6, -14.3, -14.8, -14.1)))
	d$longitude[i] <- 33.5349		
	d$latitude[i] <- -14.8015
	d$geo_from_source[i] <-  FALSE
	d$geo_source[i] <- "GADM 4.1, adm2"
	  
	i <- which(grepl("Tsangano", d$adm2) & (d$longitude %in% c(34.2, 34.3, 34.1, 34.6, 34.8, 34.7)| d$latitude %in% c(-14.4, -14.6, -14.3, -14.8, -14.1)))
	d$longitude[i] <- 34.3433	
	d$latitude[i] <- -15.1250
	d$geo_from_source[i] <- FALSE
	d$geo_source[i] <- "GADM 4.1, adm2"
	  
	#standardizing the varieties
	v <- d$variety
	v <- carobiner::fix_name(v, "first")
	v <- gsub("TGX", "Tgx", v)
	v[ grepl("Santa", v, ignore.case=TRUE) ] <- "Santa"
	v[ grepl("Safari", v) ] <- "Safari"
	v[ grepl("Serenade", v) ] <- "Serenade"
	v[ grepl("Storm", v, ignore.case=TRUE) ] <- "Storm"
	v[ grepl("1740-2F", v) ] <- "Tgx-1740-2F"
	v[ grepl("1485", v) ] <- "Tgx-1485-1D"
	v <- gsub("Tgx ", "Tgx-", v)
	v <- gsub("Tgx1", "Tgx-1", v)
	
	d$variety <- v
	
	d$yield_part <- ifelse(d$crop == "groundnut", "pod", "seed")
	
	
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- NA
	
	d$yield_isfresh <- NA

	carobiner::write_files(path=path, meta, d, issues=issues, notes=notes)
}
