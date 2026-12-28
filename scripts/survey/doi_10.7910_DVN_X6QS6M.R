# R script for "carob"

## ISSUES
# "Code" is not a unique identifier (12 codes are used for two farmers); Farmer_ID is unique.
# The plant populations and yields are averages of two harvested plots of 3 x 3 m (codebook), but the description of the dataset says 10 x 10 m.
# Four farmers used fertilizer, but the type and the amount are not reported.
# The quantity of manure per ha is not available if the area of the field is not known (29 farmers).
# The codebook has the definitions of "Kinput" and "Koutput" swapped: Kinput is zero for the farmers without manure.
# The yield estimates by the farmers (for maize, beans and pigeonpea) were not used: the codebook has no units, and
#   the season of the bean and pigeonpea yields is not clear (the codebook contradicts the variable names).
# weed_species has local names (qaliw, qalimi, tesi, garatli, tlambrahamo)
# The description says that the fields were georeferenced, but there are no coordinates in the data.
#   The coordinates were added by the first version of this script; their source was not recorded.
#   The coordinates of "Hayeda" (34.99, -4.2683) were removed, because they are about 50 km from the other sites in the same village (4 farmers).

## NEW VARIABLES
# ear_rot: percentage of the cobs with cob rot
# lodged_plants: number of lodged plants in the field, as a result of termites
# stand_loss_cause: other causes of lodging or plant loss
# thinning_done: were the maize plants thinned?
# slope_class: slope of the field (flat, very gentle, gentle, steep)
# farming_years: number of years since the field was converted to agriculture
# fallow_used: was some form of fallow practiced?
# residue_use: main use of the crop residue after harvest
# residue_use_perc: percentage of the maize stover that is used for residue_use
# previous_crop2, previous_crop3, previous_crop4, previous_crop5: crops grown 2 to 5 seasons ago
# fertilizer_seasons: in how many of the previous five seasons was fertilizer used?
# OM_seasons: in how many of the previous five seasons was manure used?
# N_input: N added with fertilizer, manure and (potential) fixation by pigeonpea, kg/ha, computed by the authors
# N_output: N removed with the harvest and biomass transfers, kg/ha, computed by the authors
# K_input: as N_input, for K
# K_output: as N_output, for K


carob_script <- function(path) {

"This study contains yield data of the two crops from tow representative sections of a field on plots 10m by 10m. Data taken on each of the plots included agronomic practices undertaken including plant spacing, pest and disease control, organic/inorganic fertilizer applications and field history according to a protocol implemented in AfSIS. Each field was geo-referenced"

	uri <- "doi:10.7910/DVN/X6QS6M"
	group <- "survey"

	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0, 
		data_organization = "CIAT;SARI", 
		publication = NA, 
		project = "Africa RISING", 
		data_type = "survey", 
		treatment_vars = "none", 
		response_vars = "none", 
		carob_contributor = "Mitchelle Njukuya", 
		carob_date = "2024-07-18",
		carob_completion = 95,
		carob_effort = NA
	)
	
	f <- ff[basename(ff) == "001_agronomic-surveybabatiyr2013.csv"]
	r <- read.csv(f, na.strings=c("", "NA"))

	# e.g. "Maize, beans,Irish potato" to "common bean;maize;potato"
	fix_crops <- function(x) {
		x <- tolower(trimws(x))
		x <- gsub(" and ", ",", x)
		x <- gsub("pigeonpea|peigeon pea", "pigeon pea", x)
		# "pigeon pea sunflower"
		x <- gsub("pea sunflower", "pea,sunflower", x)
		x <- gsub("irish potato", "potato", x)
		x <- gsub("\\bbeans?\\b", "common bean", x)
		x <- gsub("\\bmize\\b|\\bmai\\b", "maize", x)
		x[x %in% c("0", "nil", "fallow")] <- "none"
		s <- sapply(strsplit(x, ","), \(i) paste(sort(trimws(i)), collapse=";"))
		s[is.na(x)] <- NA
		s
	}

	weeds <- tolower(r$MainWeed)
	weeds[weeds == "-"] <- NA
	weeds <- gsub("wonderingjew|wanderingjew", "wandering jew", weeds)
	weeds <- gsub(", | and ", ";", weeds)
	weeds <- gsub("blackjack", "Bidens pilosa", weeds)
	weeds <- gsub("goat weed", "Ageratum conyzoides", weeds)
	weeds <- gsub("macdonald eye", "Galinsoga parviflora", weeds)

	d <- data.frame(
		hhid = r$Farmer_ID,
		trial_id = r$Farmer_ID,
		country = "Tanzania", 
		adm1 = "Manyara",
		adm2 = "Babati",
		location = r$Village, 
		site = r$Sub_Village, 
		crop = trimws(tolower(r$TCrop)), 
		variety = r$VarietyName,
		variety_type = r$VarietyCategory, 
		# days after the first field was planted
		planting_date = as.character(as.Date("2012-11-01") + r$PlantingDelay),
		thinning_done = tolower(r$Thinning) == "yes",
		weeding_done = r$WeedingFreq > 0,
		weeding_times = r$WeedingFreq, 
		weeding_implement = "hoe",   # always "Hand hoe"
		weed_severity = as.character(r$WeedRating), 
		weed_species = weeds, 
		intercrops = fix_crops(r$CropsInter),
		herbicide_used = r$Herbicides == "Yes",
		fertilizer_used = r$FertAppl == "Yes",
		OM_used = r$ManType == "FYM",
		OM_type = ifelse(r$ManType == "FYM", "farmyard manure", "none"),
		OM_amount = r$ManQtyHa * 1000,   # t/ha to kg/ha
		lodged_plants = r$LodgedPlants,
		stand_loss_cause = tolower(r$OtherLodging),
		landscape_position = tolower(r$Position),
		slope_class = tolower(r$Slope),
		house_distance = r$Dist, # km
		farming_years = r$Conversion,
		fallow_used = r$Fallow == "Yes",
		residue_use = tolower(r$ResideUse),
		residue_use_perc = r$PercentStUse1,
		previous_crop = fix_crops(r$S1crops),
		previous_crop2 = fix_crops(r$S2crops),
		previous_crop3 = fix_crops(r$S3crops),
		previous_crop4 = fix_crops(r$S4crops),
		previous_crop5 = fix_crops(r$S5crops),
		fertilizer_seasons = r$S1Fert + r$S2Fert + r$S3Fert + r$S4Fert + r$S5Fert,
		OM_seasons = r$S1Man + r$S2Man + r$S3Man + r$S4Man + r$S5Man,
		ear_rot = r$PercRot,
		plant_density = r$Density,
		y_residue = r$StoverYld * 1000,
		yield = r$GrainYld * 1000,
		N_input = r$Ninput,
		N_output = r$Noutput,
		K_input = r$Kinput,
		K_output = r$Koutput
	)

	# this farmer has manure, but the amount is missing (and zero per ha)
	d$OM_amount[d$OM_used & is.na(r$ManQty)] <- NA
	d$OM_amount[!d$OM_used] <- 0

	d$stand_loss_cause[d$stand_loss_cause %in% c("nil", "none")] <- "none"
	d$stand_loss_cause <- gsub("poor mgnt", "poor management", d$stand_loss_cause)
	d$stand_loss_cause <- gsub("types? of plantn?i?n?g", "type of planting", d$stand_loss_cause)
	d$stand_loss_cause <- gsub("rootrot", "root rot", d$stand_loss_cause)
	d$stand_loss_cause <- gsub(",| and ", ";", d$stand_loss_cause)

	d$intercropped <- d$intercrops != "none"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$irrigated <- FALSE
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)

	d$fertilizer_type <- ifelse(d$fertilizer_used, NA, "none")
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- ifelse(d$fertilizer_used, NA, 0)

	# source not recorded
	geodata <- data.frame(
		site = c("Bashnet", "Long", "Endaw", "Sabilo", "Dactara B", "Haysam B", "Shamna", "Getalongo",
				"Gidmu B", "Bermi B", "Munmunang", "Bermi A", "Maganjwa", "Dabil", "Maganjwa B", 
				"Maganjwa A", "Backchan", "Semark B", "Loto A", "Dactara A", "Lomuhong Pri School"), 
		longitude = c(35.4272, 35.4, 35.468, 35.4766, 35.4735, 35.4735, 35.4735, 35.4735, 
				35.4735, 35.5182, 35.4735, 35.5182, 35.4754, 35.4921, 35.4754, 
				35.4754, 35.4735, 35.4735, 35.4933, 35.4735, 35.4735), 
		latitude = c(-4.2298, -4.2, -4.2061, -4.3458, -4.2402, -4.2402, -4.2402, -4.2402, 
				-4.2402, -4.2332, -4.2402, -4.2332, -4.2735, -4.2448, -4.2735, 
				-4.2735, -4.2402, -4.2402, -4.2454, -4.2402, -4.2402),
		geo_from_source = FALSE,
		geo_source = "source not recorded"
	)
	# spelling variants
	d$site <- gsub("Magwanjwa", "Maganjwa", d$site)
	d$site <- gsub("Daktara", "Dactara", d$site)
	d <- merge(d, geodata, by="site", all.x = TRUE)
	d <- d[match(r$Farmer_ID, d$hhid), ]

	carobiner::write_files(path, meta, d)
}
