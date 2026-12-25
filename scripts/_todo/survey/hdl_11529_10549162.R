# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Agricultural Lime Profitability in Rwanda (2022)

This was a survey data collected from Rwanda to assess the profitability of agricultural lime use to reduce soil acidity under smallholder cropping system.
"

issues <- "
	The area is in ha according to the labels, but 13 areas are 7 to 45 ha, with low harvests. These are probably in 100 m2 and were set to NA.
	The amounts of lime and manure are the total of the last three cropping seasons, not of one season.
	The column for 'NPK' fertilizer has the label 'NPS boron or zinc'. The composition is not given; N, P and K are NA if it was used.
	The label of the fresh harvest says 'fresh or green (kg) in dry equivalent'. For potato it is assumed to be the fresh harvest.
	'Small livestock' has a cut-off name ('Small livestock (she'); these are recorded as sheep, but may include goats.
	The coordinates of a few households are 5 to 10 km outside their sector (Muganza, Buruhukiro, Nkomane).
"

notes <- "
	Survey of 400 households about the use of lime in Burera, Ngororero, Nyamagabe and Nyaruguru in March 2022. The data are for season 2022A (planted from September 2021).
	Yield is the harvest divided by the area of the sub-plot. The dry harvest is used for cereals and pulses.
	The fresh harvest is used for potato and other roots, banana and cabbage; the dry harvest only if there is no fresh harvest.
	Crops grown together have one record each. Their yields are for the whole sub-plot.
	Harvests of 0 are NA. Yields below 10 kg/ha, and above 15 t/ha for cereals, 5 t/ha for pulses and 60 t/ha for other crops are NA.
	N above 600, P above 300, lime above 10000 and manure above 100000 kg/ha are not possible and were set to NA.
	Coordinates are rounded to 0.01 degree.
	The long data have the number of animals of each household.
	NOT PROCESSED: labor, costs, stresses, credit, assets, knowledge and prices of lime, crop sales.
	MISSING: names of varieties, planting and harvest dates, amounts of seed (kg or number, not separated).
"

	uri <- "hdl:11529/10549162"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT;RAB",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 70
	)

	na <- c("", "NA", "-99", "99999")
	r1 <- read.csv(ff[basename(ff) == "Module_01.csv"], na.strings=na)
	r <- read.csv(ff[basename(ff) == "Module_12.csv"], na.strings=na)
	r21 <- read.csv(ff[basename(ff) == "Module_21.csv"], na.strings=na)

	hh <- data.frame(
		hhid = r1$ACID_LIME_DIC_ID,
		trial_id = r1$ACID_LIME_DIC_ID,
		country = "Rwanda",
		adm1 = c(Northern="Amajyaruguru", Southern="Amajyepfo", Western="Iburengerazuba")[r1$PROVNC],
		adm2 = r1$DISTRICT_WOREDA,
		adm3 = r1$SECTOR_1,
		location = carobiner::fix_name(r1$VILLAGE, "title"),
		latitude = r1$LATITUDE_NORTH_DECIMAL_DEGREES,
		longitude = r1$LONGITUDE_EAST_DECIMAL_DEGREES,
		elevation = ifelse(r1$ALTITUDE_METER_ABOVE_SEA_LEVEL == 0, NA, r1$ALTITUDE_METER_ABOVE_SEA_LEVEL),
		geo_uncertainty = 1000,
		geo_source = as.character(NA),
		geo_from_source = TRUE,
		on_farm = TRUE,
		is_survey = TRUE,
		interview_date = r1$DATE_OF_INTERVIEW_YYYY_MM_DD,
		hh_size = r1$FAMILY_SIZE,
		sex = tolower(r1$SEX_OF_HOUSEHOLD_HEAD),
		season = "first",
		planting_date = "2021"
	)

	## one household in Ruheru without coordinates; center of the sector
	i <- is.na(hh$latitude)
	hh$longitude[i] <- 29.437
	hh$latitude[i] <- -2.774
	hh$geo_uncertainty[i] <- 6000
	hh$geo_source[i] <- "GADM 4.1"
	hh$geo_from_source[i] <- FALSE

	crops <- c("Irish potato"="potato", "Maize"="maize", "Common beans"="common bean", "Wheat"="wheat",
		"Faba/horse bean"="faba bean", "Sweet potato"="sweetpotato", "Field peas"="pea", "Sorghum"="sorghum",
		"Chick-peas"="chickpea", "Banana"="banana", "Cabbage"="cabbage", "Barley"="barley", "Cassava"="cassava")
	fresh_crops <- c("potato", "sweetpotato", "cassava", "banana", "cabbage")

	ha <- ifelse(r$SUB_PLOT_AREA_HA > 5, NA, r$SUB_PLOT_AREA_HA)
	## NPK or a blended fertilizer
	mixed <- r$QUANTITY_OF_FERTILIZER_NPK_USE_O > 0 | r$QUANTITY_OF_BLENDED_FERTILIZER_N > 0
	dap <- r$QUANDAP
	urea <- r$QUANTITY_OF_FERTILIZER_UREA_USED

	fert <- cbind(ifelse(dap > 0, "DAP", NA), ifelse(urea > 0, "urea", NA), ifelse(mixed, "NPK", NA))
	fert <- apply(fert, 1, function(i) paste(stats::na.omit(i), collapse=";"))
	no_fert <- fert == "" & !is.na(dap) & !is.na(urea) & !is.na(mixed)

	plot <- data.frame(
		hhid = r$ACID_LIME_DIC_ID,
		plot_id = paste(r$PLOT_ID_START_WITH_ONE_WITH_LIME, r$SUB_PLOT_ID, sep="_"),
		field_size = ha,
		land_tenure = c("Owned"="owned", "Rented in"="rented in", "Borrowed in"="borrowed", "Shared in"="shared")[r$SUB_PLOT_TENURE],
		soil_texture = c("Clay"="clay", "Loamy"="loam", "Sandy"="sand")[r$WHAT_IS_THE_SOIL_TYPE_OF_THIS_SU],
		previous_crop = c(crops, "Fallow"="none")[r$PREVIOUS_CROP_S_GROWN_1],
		residue_prevcrop_used = tolower(r$WERE_CROP_RESIDUES_LEFT_ON_THIS_) == "yes",
		OM_used = r$WAS_COMPOST_USED_ON_THIS_SUB_PLO == "Yes" | r$QUANTITY_OF_MANUR_APPLIED_IN_201 > 0,
		OM_type = as.character(NA),
		OM_amount = r$QUANTITY_OF_MANUR_APPLIED_IN_201 / ha,
		lime = r$QUANTITY_APPLIED_DURING_THE_LAST / ha,
		lime_used = r$QUANTITY_APPLIED_DURING_THE_LAST > 0,
		fertilizer_used = ifelse(fert != "", TRUE, ifelse(no_fert, FALSE, NA)),
		fertilizer_type = ifelse(fert != "", fert, ifelse(no_fert, "none", NA)),
		N_fertilizer = ifelse(mixed, NA, (dap * 0.18 + urea * 0.46) / ha),
		P_fertilizer = ifelse(mixed, NA, dap * 0.201 / ha),
		K_fertilizer = ifelse(mixed, NA, 0),
		herbicide_used = r$QUANTITY_OF_HERBICIDE_USED_ON_TH > 0,
		biocide_used = r$QUANTITY_OF_OTHER_PESTICIDE_USED > 0,
		planting_method = c("Broadcast"="broadcasting", "Row plant"="line sowing")[r$PLANTING_METHOD],
		weeding_times = ifelse(r$HOW_MANY_TIMES_WAS_THIS_SUB_PLO0 > 10, NA, r$HOW_MANY_TIMES_WAS_THIS_SUB_PLO0),
		harvest_method = ifelse(r$METHOD_OF_HARVESTING == "Manual", "manual", NA)
	)
	manure <- which(r$QUANTITY_OF_MANUR_APPLIED_IN_201 > 0)
	compost <- which(r$WAS_COMPOST_USED_ON_THIS_SUB_PLO == "Yes")
	plot$OM_type[manure] <- "farmyard manure"
	plot$OM_type[compost] <- "compost"
	plot$OM_type[intersect(manure, compost)] <- "compost;farmyard manure"
	plot$OM_type[which(!plot$OM_used)] <- "none"
	plot$OM_amount[plot$OM_amount > 100000] <- NA
	plot$lime[plot$lime > 10000] <- NA
	plot$N_fertilizer[plot$N_fertilizer > 600] <- NA
	plot$P_fertilizer[plot$P_fertilizer > 300] <- NA

	crop1 <- unname(crops[r$MAIN_CROP_GROWN_ON_SUB_PLOT])
	crop2 <- unname(crops[r$CROP_INTERCROPPED_ON_SUB_PLOT])
	crop2[which(crop1 == crop2)] <- NA

	main <- data.frame(plot, crop=crop1, intercrops=crop2,
		variety_type = c("Improved"="improved", "Local"="local")[r$VARIETY_GROWN_ON_SUB_PLOT],
		seed_source = tolower(r$MAIN_SOURCE_OF_SEED),
		fresh = r$TOTAL_HARVESTED_PER_SUB_PLOT_MAJ,
		dry = r$TOTAL_HARVESTED_PER_SUB_PLOT_MA0)
	main$seed_source[grepl("other", main$seed_source)] <- "other"

	second <- data.frame(plot, crop=crop2, intercrops=crop1,
		fresh = r$TOTAL_HARVESTED_PER_SUB_PLOT_IF_,
		dry = r$TOTAL_HARVESTED_PER_SUB_PLOT_IF0)

	d <- carobiner::bindr(main, second)
	d <- d[!is.na(d$crop), ]
	d$intercrops[is.na(d$intercrops)] <- "none"

	is_fresh <- d$crop %in% fresh_crops & !is.na(d$fresh) & d$fresh > 0
	d$yield <- ifelse(is_fresh, d$fresh, d$dry) / d$field_size
	d$yield_isfresh <- TRUE
	d$yield_part <- c(potato="tubers", maize="grain", "common bean"="seed", wheat="grain", "faba bean"="seed",
		sweetpotato="roots", pea="seed", sorghum="grain", chickpea="seed", banana="fruit", cabbage="leaves",
		barley="grain", cassava="roots")[d$crop]
	high <- c(grain=15000, seed=5000, tubers=60000, roots=60000, fruit=60000, leaves=60000)[d$yield_part]
	d$yield[d$yield < 10 | d$yield > high] <- NA
	d$fresh <- d$dry <- NULL

	d <- merge(hh, d, by="hhid")

	type <- tolower(r21$ANIMAL_TYPE)
	animal <- rep(NA, nrow(r21))
	animal[grepl("cow|cross bred|oxen|bulls|heifers|calves", type)] <- "cattle"
	animal[grepl("\\(sh", type)] <- "sheep"
	animal[grepl("\\(goat|\\(gaot", type)] <- "goat"
	animal[grepl("poultry", type)] <- "poultry"
	animal[grepl("pig", type)] <- "pig"
	animal[grepl("donkey", type)] <- "donkey"
	animal[grepl("horse", type)] <- "horse"
	animal[grepl("mule", type)] <- "mule"
	animals <- data.frame(hhid=r21$ACID_LIME_DIC_ID, animal=animal, heads=as.numeric(r21$NO_OWNED1))
	animals <- animals[!is.na(animal) & !is.na(animals$heads) & animals$heads > 0 & animals$hhid %in% d$hhid, ]
	animals <- stats::aggregate(heads ~ hhid + animal, data=animals, FUN=sum)

	carobiner::write_files(path, meta, d, long=animals, issues=issues, notes=notes)
}
