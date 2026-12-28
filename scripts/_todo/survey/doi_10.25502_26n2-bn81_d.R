# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weeding_dap (integer): days after planting of the first weeding

carob_script <- function(path) {

"
Baseline and Needs Assessment of BATN Farmers

British America Tobacco Nigeria Limited (BATNL) wish to mitigate their former leaf farmers from hardship and ensure a thriving and sustainable future for them. A letter from BATNL to IITA presented BATNL’s intention for 365 farmers in Oke-Ogun area of Oyo State. The plan is to support the farmers develop profitable and sustainable cassava/maize intercrop business without recourse to BAT.
"

	issues <- "
	The unit of the reported yields is not given; tonnes/ha (cassava) and bags/ha (maize) fit the data best.
	There is no date in the data; the year of the survey is not known.
	GPS points are for villages; many households have the same point.
"

	notes <- "
	One record for each household and crop (cassava and maize).
	The questionnaire asks for amounts per plot, but the data are per ha. Herbicide (C32) is in 'L/HA' in the data.
	Also, the yields and amounts of fertilizer, herbicide and labor do not increase with plot size.
	Cassava yield is in tonnes/ha. Maize yield is in bags of 100 or 50 kg per ha; other units (4 records) give NA.
	Fertilizer is in bags, taken to be 50 kg.
	N, P and K were computed for urea and for NPK with a stated grade, if it was the only fertilizer.
	field_size is the average size of the plots of a crop. It is NA if only a number of plots was given.
	A maize plot of 360x120 is one acre; the numbers are in feet.
	The Lat and Long columns were swapped. Two points with a missing digit were corrected with the other households.
	NOT PROCESSED: needs and preferences (N01 to N41), share sold, buyers, stem sales, labor cost, storage pesticides.
	NOT PROCESSED: price of cassava (C40); the unit is not given.
	NOT PROCESSED: amount of herbicide (liter of product per ha).
	MISSING: names of the villages, planting and harvest dates.
"

	uri <- "doi:10.25502/26n2-bn81/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "BATN",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "batn-baseline-needs-assess-data-all-excel.csv"]

	r <- read.csv(f, na.strings = c("", " ", "NA", "N/A", "N/A "), fileEncoding = "CP1252")

	## degrees and decimal minutes, e.g. "N08 51.427'". The column names are swapped
	lat <- gsub("O", "0", gsub("[^0-9.O]", "", r$Long))
	lon <- gsub("O", "0", gsub("[^0-9.O]", "", r$Lat))
	## typing errors
	lat[lat == "07559.432"] <- "0759.432"
	lat <- sub("^0+([78])", "0\\1", lat)
	lat <- sub("^080([0-9]{2}[.])", "08\\1", lat)
	lon[lon == "003431"] <- "00325.431"
	lon[lon == "345.327"] <- "00345.327"

	hh <- data.frame(
		hhid = as.character(r$ID),
		country = "Nigeria",
		adm1 = "Oyo",
		adm2 = carobiner::fix_name(r$LGA, "title"),
		latitude = as.numeric(substr(lat, 1, 2)) + as.numeric(substr(lat, 3, 9)) / 60,
		longitude = as.numeric(substr(lon, 1, 3)) + as.numeric(substr(lon, 4, 9)) / 60,
		geo_from_source = TRUE,
		geo_source = "GPS",
		geo_uncertainty = 5000,
		sex = tolower(r$Gend),
		civil_status = tolower(r$Mart),
		education = tolower(r$Educ),
		education_years = ifelse(r$Educ == "No formal education", 0, r$Ysch),
		farming_experience = r$Yfarm,
		is_head = r$Shh == "Household head",
		occupation = tolower(r$Pinc)
	)

	## these 22 households have the coordinates of the IITA campus in Ibadan
	i <- hh$latitude < 7.6
	hh$latitude[i] <- median(hh$latitude[hh$adm2 == "Itesiwaju" & !i])
	hh$longitude[i] <- median(hh$longitude[hh$adm2 == "Itesiwaju" & !i])
	hh$geo_source[i] <- "median of the district"
	hh$geo_from_source[i] <- FALSE
	hh$geo_uncertainty[i] <- 30000

	## area in ha; the text has the unit
	csize <- r$Pcassz
	csize[is.na(r$Pcass) | grepl("plot|pot", r$Pcass, ignore.case=TRUE)] <- NA

	mtext <- tolower(gsub(" ", "", r$M03))
	msize <- rep(NA, nrow(r))
	i <- grepl("^[0-9.]+(ha|acres?)$", mtext)
	msize[i] <- as.numeric(gsub("[a-z]", "", mtext[i]))
	i <- grepl("acre", mtext)
	msize[i] <- msize[i] * 0.4046863
	msize[grepl("^360m?x120", mtext)] <- 0.4046863

	cspacing <- gsub(" |m", "", r$C24)
	mspacing <- gsub(" |m", "", r$M10)
	bag <- c("100 kg bags"=100, "50 kg bags"=50)[r$M28]

	other_crop <- tolower(trimws(r$N38))
	other_crop <- gsub("water melon", "watermelon", gsub(", ?", ";", other_crop))
	other_crop[!(r$N37 %in% "Yes")] <- NA

	d1 <- data.frame(
		hhid = as.character(r$ID),
		crop = "cassava",
		intercropped = r$N37 == "Yes",
		intercrops = other_crop,
		variety = r$C20,
		variety_type = r$casvar,
		seed_source = r$cassed,
		field_size = csize,
		yield = r$C35 * 1000,
		yield_part = "roots",
		crop_price = NA,
		harvest_days = r$C34 * 30,
		land_prep_method = r$C22,
		land_prep_traction = r$C23,
		plant_spacing = 100 * as.numeric(sub("x.*", "", cspacing)),
		row_spacing = 100 * as.numeric(sub(".*x", "", cspacing)),
		fertilizer = r$C26,
		fertilizer_amount = r$C27 * 50,
		fertilizer_dap = as.character(r$C28),
		weeding_method = r$C29,
		weeding_dap = as.integer(r$C25),
		weeding_labour = r$C30,
		insecticide_used = NA,
		stress = r$C42
	)

	d2 <- data.frame(
		hhid = as.character(r$ID),
		crop = "maize",
		intercropped = ifelse(grepl("maize", other_crop), TRUE, NA),
		intercrops = ifelse(grepl("maize", other_crop), "cassava", NA),
		variety = r$M06,
		variety_type = r$M05,
		seed_source = r$M04,
		field_size = msize,
		yield = r$M29 * bag,
		yield_part = "grain",
		crop_price = r$M34b / bag,
		harvest_days = r$M24,
		land_prep_method = r$M08,
		land_prep_traction = r$M09,
		plant_spacing = 100 * as.numeric(sub("x.*", "", mspacing)),
		row_spacing = 100 * as.numeric(sub(".*x", "", mspacing)),
		fertilizer = r$M12,
		fertilizer_amount = r$M13 * 50,
		fertilizer_dap = as.character(r$M14),
		weeding_method = r$M15,
		weeding_dap = as.integer(r$M11),
		weeding_labour = r$M16,
		insecticide_used = c(Yes=TRUE, No=FALSE)[r$M20],
		stress = r$M35
	)

	d <- rbind(d1, d2)
	d <- d[!(is.na(d$yield) & is.na(d$field_size) & is.na(d$fertilizer) & is.na(d$variety_type)), ]

	d$variety[d$variety %in% c("Market", "IITA", "Agric")] <- NA
	d$variety_type <- c("Improved"="improved", "Local"="local")[d$variety_type]
	d$seed_source <- tolower(d$seed_source)

	d$land_prep_method <- c("Ridge"="ridge tillage", "Ridges"="ridge tillage", "Minimum Tillage"="minimum tillage", "Mound"="hilling", "Zero tillage"="none",
		"Mound/Ridge"="ridge tillage;hilling", "Ridge/Minimum tillage"="ridge tillage;minimum tillage")[d$land_prep_method]
	d$land_prep_traction <- c("Manual"="manual", "Mechanical"="tractor", "Both manual and mechanical"="manual;tractor")[d$land_prep_traction]
	d$plant_spacing[d$plant_spacing > 200] <- NA
	d$row_spacing[d$row_spacing > 200] <- NA

	## fertilizer
	fert <- toupper(gsub(" ", "", d$fertilizer))
	d$fertilizer_type <- paste0(ifelse(grepl("NPK", fert), "NPK;", ""), ifelse(grepl("UREA", fert), "urea;", ""), ifelse(grepl("KNO3", fert), "KNO;", ""))
	d$fertilizer_type <- gsub(";$", "", d$fertilizer_type)
	d$fertilizer_type[d$fertilizer_type == ""] <- "unknown"
	d$fertilizer_type[is.na(d$fertilizer)] <- NA
	d$fertilizer_used <- ifelse(is.na(d$fertilizer), NA, TRUE)
	i <- match(fert, c("NPK15-15-15", "NPK20-10-10", "NPK20-20-10", "UREA"))
	d$N_fertilizer <- d$fertilizer_amount * c(0.15, 0.20, 0.20, 0.46)[i]
	d$P_fertilizer <- d$fertilizer_amount * c(0.15, 0.10, 0.20, 0)[i] * 0.4364
	d$K_fertilizer <- d$fertilizer_amount * c(0.15, 0.10, 0.10, 0)[i] * 0.8302
	d$fertilizer <- NULL

	d$herbicide_used <- grepl("chemical", d$weeding_method, ignore.case=TRUE)
	d$herbicide_used[is.na(d$weeding_method)] <- NA
	d$weeding_method <- c("manual"="manual", "chemical"="herbicide", "both manual and chemical"="manual;herbicide")[tolower(d$weeding_method)]

	threat <- tolower(d$stress)
	d$stress <- paste0(
		ifelse(grepl("cattle|cattel|catte", threat), "farm animals;", ""),
		ifelse(grepl("fire", threat), "fire;", ""),
		ifelse(grepl("water|rainfall", threat), "drought;", ""),
		ifelse(grepl("pest|insect|weevil|termite|borer", threat), "pests;", ""),
		ifelse(grepl("bush animals", threat), "wild animals;", ""))
	d$stress <- gsub(";$", "", d$stress)
	d$stress[d$stress == ""] <- NA

	d$currency <- "NGN"
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)

	d <- merge(hh, d, by="hhid")
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
