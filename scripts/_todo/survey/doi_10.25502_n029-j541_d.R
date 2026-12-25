# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# still_growing: was the household still growing the variety at the time of the survey?
# first_planted_year: year in which the household first planted the variety
# practices_used: crop management practices that the household was using at the time of the survey
# project_activities: activities of the SIMLEZA project in which the household took part

carob_script <- function(path) {

"Monitoring Adoption of Agriculture Technologies in Eastern Zambia

This data was collected under a project called “Sustainable Intensification of the Maize-Legume Systems of the Eastern Province of Zambia. The objective of the study was to assess the awareness and adoption of agricultural technologies promoted by SIMLEZA Project. The study was conducted by the IITA and CIMMYT in collaboration with the Zambia Agricultural Research Institute (ZARI).
"

issues <- "
	There are no yields or other crop measurements. The only data for a crop are the varieties and their area.
	The district, camp, village and GPS columns of the codebook are not in the data. The coordinates are for the province.
	For 23 records the variety is from another crop (for example, cowpea with the soybean variety Lukanga). Kept as reported.
	The names of the varieties are cut off after 10 characters (for example, TGX 1740-2).
	Variety names 17, 18, 44, 45 and 70 are codes without explanation. They are in variety_code.
	It is reported for some varieties that they are no longer grown, but with a current area. Kept as reported.
"

notes <- "
	There is one row for each variety that a household had ever planted (up to 10 varieties).
	Household 533 was removed: it is a copy of 520, with other answers for only a few questions.
	Ten varieties with an area, but that were never planted according to the household, are not included.
	The area is the current area, in ha, at the end of the 2012-2013 season. An area of 0 is NA.
	The planting date is the year in which that season started. It is only given for varieties that were still grown.
	The crop in slot 7 has wrong labels, and is taken from the crop code (1 maize, 2 soybean, 3 cowpea).
	First planting years of 12, 20 and 99 are NA. Ages of the household head below 12 are NA.
	The survey was in May 2013 (metadata). One interview with year 2012 and one in August were changed to May 2013.
	Sex, age and education are for the household head.
	The codebook is shifted by one column for livestock: MULES_HORSES has the poultry, and TOTAL_NUMBER_OF_DONKEYS the mules and horses.
	Practice code 1 is legume-maize intercropping and 2 is rotation; the names are cut off, and this is the order in question 44.
	Livestock numbers are in the long table.
	NOT PROCESSED
	varieties that the household knew but had never planted, and the reasons
	sources of information, decision makers, and rankings of reasons
	area and first year of the management practices (NAMG), and of the practices and varieties of the demonstrations (PRACTICE, VARIETY)
	composition of the household by age and sex, assets, details of group membership, and opinions (Q39-Q46)
"

	uri <- "doi:10.25502/n029-j541/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;CIMMYT;ZARI",
		publication = NA,
		project = "SIMLEZA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "still_growing",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 45
	)

	f <- ff[basename(ff) == "simleza.csv"]
	# one row for each household
	r <- read.csv(f, na.strings = c("", "NA", "Missing", "Not applic"), fileEncoding = "UTF-8-BOM")

	# copy of 520
	r1 <- r[r$ID != 533, ]

	# if the respondent is not the head, the head has separate columns
	head <- r1$HhHEAD == "Yes"
	age <- ifelse(head, r1$Range, r1$RangeHhHEAD)

	groups <- r1[, c("MEMBER1GROUP", paste0("GROUP_", 2:8))]

	# practices that are still used
	practice <- sapply(1:4, \(i) {
		x <- c("legume-maize intercropping", "legume-maize rotation", "zero tillage", "residue retention")[match(r1[[paste0("CODG_0", i)]], 1:4)]
		ifelse(r1[[paste0("STILL_USING_0", i)]] %in% "Yes", x, NA)
	})
	practice <- apply(practice, 1, \(x) paste(sort(unique(na.omit(x))), collapse = ";"))

	activity <- cbind(
		ifelse(r1$SIMLEZA == "Yes", "hosted demonstration", NA),
		ifelse(r1$INNOVATION == "Yes", "innovation platform", NA),
		ifelse(r1$DEMO == "Yes", "visited demonstration", NA),
		ifelse(r1$FIELDDAYS == "Yes", "field day", NA),
		ifelse(r1$TRAININGS == "Yes", "training", NA),
		ifelse(r1$EXCHANGE == "Yes", "exchange visit", NA)
	)
	activity <- apply(activity, 1, \(x) paste(na.omit(x), collapse = ";"))

	d1 <- data.frame(
		hhid = as.character(r1$ID),
		country = "Zambia",
		adm1 = "Eastern",
		longitude = 31.9029,
		latitude = -13.5758,
		geo_from_source = FALSE,
		geo_uncertainty = 266632,
		geo_source = "GADM 4.1, adm1",
		# August is after the end of the survey
		interview_date = sprintf("2013-%02d-%02d", ifelse(r1$MONTH == "April", 4, 5), r1$DATE),
		survey_year = 2013L,
		sex = tolower(ifelse(head, r1$GENDER, r1$GENDERHhHEAD)),
		age = ifelse(age < 12, NA, age),
		civil_status = gsub("seperated", "separated", tolower(r1$MARITALHhHEAD)),
		education_years = r1$EDUCATION_HEAD,
		hh_size = r1$HhSIZE,
		hh_elders = r1$MALEabove65 + r1$FEMALEabove65,
		farmland_owned = r1$FARM_SIZEHA,
		cropland_used = r1$CULTIVATED_HA,
		cooperative_member = rowSums(groups == "Farmers co", na.rm = TRUE) > 0,
		practices_used = ifelse(practice == "", "none", practice),
		project_activities = ifelse(activity == "", "none", activity)
	)

	# the columns for the ten varieties do not have regular names
	slots <- data.frame(
		crop = sprintf("CROP_%02d", 1:10),
		code = sprintf("CROPCODE_%02d", 1:10),
		variety = c("NAMF_01", "VARNAME_1", sprintf("NAMF_%02d", 3:10)),
		ever = c("EVER_PLANTED_VARIETY_01", "EVER_PLANTED_VARIETY_02", "EVER_PLANTED_03",
			"HAVE_YOU_EVER_PLANTED_VARIETY_04", "HAVE_YOU_EVER_PLANTED_VARIETY_05", "EVER_PLANTED_06",
			sprintf("HAVE_YOU_EVER_PLANTED_VARIETY_%02d", 7:10)),
		still = sprintf("STILL_GROWING_%02d", 1:10),
		year = c("YEAR__01", "YEAR_F_02", sprintf("YEAR_FIRST_PLANTED_%02d", 3:10)),
		area = c("CURRENT_AREA_01", "CURRENT_AREA_02", "CURRENT_LEVEL_OF_PLANTING_AREA",
			paste0("CURRENT_LEVEL_OF_PLANTING_AREA_", 0:1), paste0("CURRENT_LEVEL_OF_PLANTING__AREA", 2:6))
	)

	d2 <- lapply(1:10, \(i) {
		s <- slots[i, ]
		crop <- tolower(r1[[s$crop]])
		if (i == 7) crop <- c("maize", "soybean", "cowpea")[match(r1[[s$code]], 1:3)]
		x <- data.frame(
			hhid = as.character(r1$ID),
			crop = crop,
			variety = r1[[s$variety]],
			field_size = r1[[s$area]],
			still_growing = r1[[s$still]] == "Yes",
			first_planted_year = r1[[s$year]]
		)
		x[r1[[s$ever]] %in% "Yes", ]
	})
	d2 <- do.call(rbind, d2)

	d2$field_size[which(d2$field_size == 0)] <- NA
	d2$first_planted_year[which(d2$first_planted_year < 1900)] <- NA
	d2$planting_date <- ifelse(d2$still_growing, "2012", NA)
	i <- d2$variety %in% c("17", "18", "44", "45", "70")
	d2$variety_code <- ifelse(i, d2$variety, NA)
	d2$variety[i] <- NA

	d <- merge(d1, d2, by = "hhid")
	# the household is the unit of the survey
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d3 <- data.frame(
		cattle = r1$COWS_OWNED + r1$OXEN_OWNED + r1$BULLS_AND_HEIFER,
		"sheep;goat" = r1$SHEEP_AND_GOATS,
		donkey = r1$DONKEYS,
		"mule;horse" = r1$TOTAL_NUMBER_OF_DONKEYS,
		poultry = r1$MULES_HORSES,
		check.names = FALSE
	)
	dlong <- data.frame(
		hhid = rep(as.character(r1$ID), ncol(d3)),
		animal = rep(names(d3), each = nrow(d3)),
		heads = unlist(d3, use.names = FALSE)
	)
	dlong <- dlong[!is.na(dlong$heads) & (dlong$hhid %in% d$hhid), ]

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
