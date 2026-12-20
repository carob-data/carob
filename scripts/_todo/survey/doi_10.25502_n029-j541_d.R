# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# fallow_area: uncultivated farm area owned by household, ha (checked farmland, cropland, cropland_used)
# still_growing: whether the household was still growing the adopted variety at survey time, logical (checked variety)
# first_planted_year: year the household first planted the variety, year (checked planting_date, variety_release_year)

carob_script <- function(path) {

"Monitoring Adoption of Agriculture Technologies in Eastern Zambia

This data was collected under a project called “Sustainable Intensification of the Maize-Legume Systems of the Eastern Province of Zambia. The objective of the study was to assess the awareness and adoption of agricultural technologies promoted by SIMLEZA Project. The study was conducted by the IITA and CIMMYT in collaboration with the Zambia Agricultural Research Institute (ZARI).
"

	issues <- "
	Province-only georeference (Eastern Province centroid, geo_uncertainty 267 km) and no yield column; potential reject candidate for low spatial resolution.
	Five numeric-only variety entries (17, 18, 44, 45, 70) placed in variety_code rather than variety; 3 corrupt first-planted years (12, 20, 99) set to NA.
	One household (interviewed in 2012) has YEAR = 2012 while 1,022 have YEAR = 2013; kept as reported.
	Management-practice adoption slots (NAMG_01-08) and SIMLEZA demo expansion blocks (PRACTICE_*, VARIETY_1-5) are separate household modules and not stacked.
	"

	notes <- "
	SIMLEZA variety-adoption household survey in Eastern Province, Zambia (1,023 households, mainly May 2013); 10 crop-variety slots per household.
	Filtered to varieties ever planted (EVER_PLANTED == \"Yes\" or current planted area > 0); slot 7 crop recovered from CROPCODE_07 (CROP_07 has corrupted labels).
	Household head demographics combined from respondent fields (when HhHEAD == \"Yes\") and HH-head fields; 9 impossible head ages (< 12 yr) set to NA.
	Herd counts stored in long (cattle summed from cows/oxen/bulls; TOTAL_NUMBER_OF_DONKEYS and MULES_HORSES follow metadata_simleza.csv column-shift descriptions).
	Province centroid and radius from GADM v4.1 adm1 used because district, camp, village, and GPS columns were stripped from simleza.csv.
	Missing: Sub-province location names, GPS coordinates, yield, yield_moisture, and fertilizer/management inputs per crop are unavailable.
	Not processed: Non-adopted awareness-only crop slots (EVER_PLANTED != \"Yes\" and area == 0), information sources, decision makers, and preference rankings.
	Not processed: Management-practice adoption slots (NAMG_01-08) and SIMLEZA demonstration-plot expansion blocks (PRACTICE_1-5, VARIETY_1-5).
	Not processed: Household age-sex brackets, durable assets (TV/radio/phone), detailed group history (MEMBER_2-8), and open-ended feedback (Q39-Q46).
	Not processed: metadata_simleza.csv: codebook, not an observation table.
	"

	uri <- "doi:10.25502/n029-j541/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; CIMMYT; ZARI",
		publication = NA,
		project = "SIMLEZA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "field_size;still_growing",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 45,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "simleza.csv"]

	# Household adoption survey table (1,023 households)
	r1 <- utils::read.csv(f1, check.names=FALSE, na.strings=c("", "NA", "Missing", "Not applic"))

	# Household-level table from r1
	mnum <- match(trimws(as.character(r1$MONTH)), month.name)
	idate <- ifelse(
		!is.na(r1$YEAR) & !is.na(mnum) & !is.na(r1$DATE),
		sprintf("%04d-%02d-%02d", as.integer(r1$YEAR), mnum, as.integer(r1$DATE)),
		as.character(r1$YEAR)
	)

	is_hd <- r1$HhHEAD == "Yes"
	hd_sex <- tolower(trimws(ifelse(is_hd, as.character(r1$GENDER), as.character(r1$GENDERHhHEAD))))
	hd_age <- ifelse(is_hd, as.numeric(r1$Range), as.numeric(r1$RangeHhHEAD))
	# 9 non-head interviews record head age < 12 yr (0, 1, 2) as missing/data-entry sentinels
	hd_age[!is.na(hd_age) & hd_age < 12] <- NA_real_

	mstat <- tolower(trimws(as.character(r1$MARITALHhHEAD)))
	mstat[mstat == "seperated"] <- "separated"

	grp_cols <- c("MEMBER1GROUP", paste0("GROUP_", 2:8))
	coop <- apply(r1[, grp_cols], 1, function(z) any(trimws(as.character(z)) == "Farmers co", na.rm=TRUE))

	d_hh <- data.frame(
		hhid = as.character(r1$ID),
		country = "Zambia",
		# Eastern Province from dataset title/project; district/camp/village/GPS omitted from public CSV
		adm1 = "Eastern",
		longitude = 31.9029,
		latitude = -13.5758,
		geo_from_source = FALSE,
		geo_uncertainty = 266632,
		geo_source = "GADM 4.1, adm1",
		interview_date = idate,
		survey_year = as.integer(r1$YEAR),
		is_head = TRUE,
		sex = hd_sex,
		age = hd_age,
		civil_status = mstat,
		education_years = as.numeric(r1$EDUCATION_HEAD),
		hh_size = as.numeric(r1$HhSIZE),
		farmland = as.numeric(r1$FARM_SIZEHA),
		cropland_used = as.numeric(r1$CULTIVATED_HA),
		fallow_area = as.numeric(r1$UNCULTIVATED_HA),
		cooperative_member = coop
	)
	stopifnot(!anyDuplicated(d_hh$hhid))

	# Crop-variety adoption slots 1-10 from r1
	slots <- data.frame(
		crop = sprintf("CROP_%02d", 1:10),
		code = sprintf("CROPCODE_%02d", 1:10),
		variety = c("NAMF_01", "VARNAME_1", sprintf("NAMF_%02d", 3:10)),
		ever = c(
			"EVER_PLANTED_VARIETY_01", "EVER_PLANTED_VARIETY_02", "EVER_PLANTED_03",
			"HAVE_YOU_EVER_PLANTED_VARIETY_04", "HAVE_YOU_EVER_PLANTED_VARIETY_05", "EVER_PLANTED_06",
			"HAVE_YOU_EVER_PLANTED_VARIETY_07", "HAVE_YOU_EVER_PLANTED_VARIETY_08",
			"HAVE_YOU_EVER_PLANTED_VARIETY_09", "HAVE_YOU_EVER_PLANTED_VARIETY_10"
		),
		still = sprintf("STILL_GROWING_%02d", 1:10),
		year1 = c("YEAR__01", "YEAR_F_02", sprintf("YEAR_FIRST_PLANTED_%02d", 3:10)),
		area = c(
			"CURRENT_AREA_01", "CURRENT_AREA_02", "CURRENT_LEVEL_OF_PLANTING_AREA",
			"CURRENT_LEVEL_OF_PLANTING_AREA_0", "CURRENT_LEVEL_OF_PLANTING_AREA_1",
			"CURRENT_LEVEL_OF_PLANTING__AREA2", "CURRENT_LEVEL_OF_PLANTING__AREA3",
			"CURRENT_LEVEL_OF_PLANTING__AREA4", "CURRENT_LEVEL_OF_PLANTING__AREA5",
			"CURRENT_LEVEL_OF_PLANTING__AREA6"
		)
	)

	code_map <- c("1"="maize", "2"="soybean", "3"="cowpea")
	yp_map <- c(maize="grain", soybean="seed", cowpea="seed")

	parts <- list()
	for (i in seq_len(nrow(slots))) {
		ev <- trimws(as.character(r1[[slots$ever[i]]]))
		ar <- as.numeric(r1[[slots$area[i]]])
		keep <- (!is.na(ev) & ev == "Yes") | (!is.na(ar) & ar > 0)
		if (!any(keep)) next
		crp_txt <- tolower(trimws(as.character(r1[[slots$crop[i]]])))
		crp_txt[!(crp_txt %in% c("maize", "soybean", "cowpea"))] <- NA_character_
		# Slot 7 CROP_07 has corrupted SPSS labels; recover crop from CROPCODE_07 (1=maize, 2=soybean, 3=cowpea)
		crp_cd <- unname(code_map[as.character(r1[[slots$code[i]]])])
		crp <- ifelse(!is.na(crp_txt), crp_txt, crp_cd)
		keep <- keep & !is.na(crp)
		if (!any(keep)) next

		vraw <- trimws(as.character(r1[[slots$variety[i]]]))
		is_vcode <- !is.na(vraw) & vraw %in% c("17", "18", "44", "45", "70")
		vname <- ifelse(is_vcode, NA_character_, vraw)
		vcode <- ifelse(is_vcode, vraw, NA_character_)

		st_raw <- trimws(as.character(r1[[slots$still[i]]]))
		st <- ifelse(st_raw == "Yes", TRUE, ifelse(st_raw == "No", FALSE, NA))
		yr1 <- as.integer(r1[[slots$year1[i]]])
		# Corrupt/sentinel first-planted years (12, 20, 99) set to NA
		yr1[!is.na(yr1) & yr1 < 1900L] <- NA_integer_

		parts[[length(parts) + 1L]] <- data.frame(
			hhid = as.character(r1$ID)[keep],
			plot_id = as.character(i),
			crop = crp[keep],
			yield_part = unname(yp_map[crp[keep]]),
			variety = vname[keep],
			variety_code = vcode[keep],
			field_size = ar[keep],
			still_growing = st[keep],
			first_planted_year = yr1[keep],
			planting_date = ifelse(
				(!is.na(st[keep]) & st[keep]) | (!is.na(ar[keep]) & ar[keep] > 0),
				as.character(r1$YEAR[keep]),
				NA_character_
			)
		)
	}

	d1 <- do.call(rbind, parts)
	rownames(d1) <- NULL

	# Household livestock herd counts in long (note 1-column header shift in metadata_simleza.csv)
	cattle <- r1$COWS_OWNED + r1$OXEN_OWNED + r1$BULLS_AND_HEIFER
	dlong <- rbind(
		data.frame(hhid=as.character(r1$ID), animal="cattle", heads=as.numeric(cattle)),
		data.frame(hhid=as.character(r1$ID), animal="sheep; goat", heads=as.numeric(r1$SHEEP_AND_GOATS)),
		data.frame(hhid=as.character(r1$ID), animal="donkey", heads=as.numeric(r1$DONKEYS)),
		# Per metadata_simleza.csv: TOTAL_NUMBER_OF_DONKEYS = mules and horses; MULES_HORSES = poultry and chicken
		data.frame(hhid=as.character(r1$ID), animal="mule; horse", heads=as.numeric(r1$TOTAL_NUMBER_OF_DONKEYS)),
		data.frame(hhid=as.character(r1$ID), animal="poultry", heads=as.numeric(r1$MULES_HORSES))
	)
	dlong <- dlong[!is.na(dlong$heads) & dlong$hhid %in% d1$hhid, ]
	rownames(dlong) <- NULL
	stopifnot(!anyDuplicated(dlong[, c("hhid", "animal")]))

	d <- merge(d1, d_hh, by="hhid", all.x=TRUE, sort=FALSE)
	stopifnot(nrow(d) == nrow(d1))
	d$trial_id <- paste(d$hhid, d$plot_id, sep="_")
	stopifnot(!anyDuplicated(d$trial_id))
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
