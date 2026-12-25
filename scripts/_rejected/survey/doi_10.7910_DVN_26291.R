# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Duplicate of doi:10.7910/DVN/EA8PTP. Same survey, households and parcels; that dataset has the corrected data
# Only this dataset has the numbers of insecticide and fungicide sprays (SPRDAS) and the pesticides used (PESTUSE), by household.

## NEW VARIABLES
# yield_loss: crop loss reported by the farmer (kg/ha)
# loss_reason: reason for the crop loss, as reported

carob_script <- function(path) {

"
Survey on Rice Cultivar Diversity and Yield Losses from Pests

A survey covering 19 major rice-producing provinces in the Philippines was conducted to determine rice yield loss caused by major insect pests, diseases and other biotic and abiotic stresses.  Analysis was done at the national and at the provincial level, the latter will determine the 'hot spots' for major pests.
"

	issues <- "
	Duplicate of doi:10.7910/DVN/EA8PTP, which has the same 769 households and corrected crop areas.
	Some parcels are listed under the number of another household (compare with doi:10.7910/DVN/EA8PTP).
"

	notes <- "
	The areas of the dry season crop (CPAREA2) were sorted and are not those of the parcels; dry season yields are NA.
	Wet season yields above 14 t/ha are NA.
	Yield is the harvest in cavans times the weight of a cavan reported by the farmer.
	Coordinates are centroids of the municipalities.
	NOT PROCESSED
	Pesticide use, sprays, yields and losses in earlier years, perceptions, seeds and credit.
"

	uri <- "doi:10.7910/DVN/26291"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=1,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		related_to = "overlaps:doi_10.7910_DVN_EA8PTP",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6;Claude Opus 5.6",
		carob_completion = 40
	)

	f <- ff[basename(ff) == "allfiles-as of dec905.xls"]
	r <- carobiner::read.excel(f, sheet="LANDHOLDING", col_types="text")
	rHh <- carobiner::read.excel(f, sheet="BASICNFO", col_types="text")
	r <- r[!is.na(r$RECNO), 1:51]

	num <- function(x) {
		x <- as.numeric(x)
		x[x %in% c(-99, -999)] <- NA
		x
	}

	prov <- c("Ilocos Norte", "Pangasinan", "Isabela", "Nueva Vizcaya", "Nueva Ecija", "Bulacan", "Camarines Sur", "Albay", "Oriental Mindoro", "Palawan", "Capiz", "Iloilo", "Antique", "Bohol", "Leyte", "Zamboanga del Sur", "Bukidnon", "North Cotabato", "Davao del Sur")
	mun <- gsub("^Sn ", "San ", r$MUNPLTY)
	mun <- carobiner::replace_values(mun, c("San Idlefonso", "Brookes Point", "Zaragosa"), c("San Ildefonso", "Brooke's Point", "Zaragoza"))
	vil <- gsub("^Sn ", "San ", r$VILLAGE)

	tcode <- num(r$TENCODE)
	tenure <- c("owned", "certificate of land transfer", "share tenant", "leasehold", "mortgaged in")[tcode]
	tenure[tcode %in% 6:7] <- tolower(r$TENURE[tcode %in% 6:7])
	icode <- num(r$IRRCODE)
	irsrc <- c("1"="canal", "2"="unknown", "3"="canal", "4"="groundwater", "5"="none")[as.character(icode)]
	irsrc[is.na(irsrc) & !is.na(icode)] <- "unknown"
	irlift <- c("1"="gravity", "2"="motorized pump", "3"="gravity", "4"="motorized pump")[as.character(icode)]

	ssn <- function(seas, area, crop, var, prod, loss, kgcav, reason) {
		kg <- num(r[[kgcav]])
		kg[kg %in% 0] <- NA
		a <- num(r[[area]])
		a[a %in% 0] <- NA
		# the areas in this column were sorted
		if (seas == "dry") a[] <- NA
		data.frame(
			hhid = r$RECNO,
			field_id = r$SERIALNO,
			adm1 = prov[num(r$PCODE)],
			adm2 = mun,
			location = vil,
			field_size = num(r$PARAREA),
			landscape_position = c("upland", "medium land", "lowland", "rolling", "combined")[num(r$ELEV)],
			land_tenure = tenure,
			irrigated = ifelse(icode %in% 1:4, TRUE, ifelse(icode %in% 5, FALSE, NA)),
			irrigation_source = as.vector(irsrc),
			irrigation_lifting = as.vector(irlift),
			season = seas,
			crop_ = toupper(r[[crop]]),
			variety = r[[var]],
			yield = num(r[[prod]]) * kg / a,
			yield_loss = num(r[[loss]]) * kg / a,
			loss_reason = r[[reason]]
		)
	}
	d <- rbind(
		ssn("wet", "CPAREA1", "CROP1", "WSVAR", "PROD1", "LOSS1", "KGCAV1", "REASON1"),
		ssn("dry", "CPAREA2", "CROP2", "DSVAR", "PROD2", "LOSS2", "KGCAV2", "REASON2")
	)
	d <- d[d$crop_ %in% "RICE" & !(d$variety %in% c("FALLOW", "Fallow")), ]
	d$crop_ <- NULL
	d$loss_reason[d$loss_reason %in% c("NA", "0", "-99")] <- NA

	rs <- toupper(d$loss_reason)
	st <- cbind(
		ifelse(grepl("INSUFF|DROUGHT|LACK OF WATER|WATER SHORTAGE|NO WATER", rs), "drought", NA),
		ifelse(grepl("STEM ?BORER|BLA?CK +BUG|RICE BUG|SNAIL|ARMY|GLH|BPH|HOPPER|HARABAS|WORM|INSECT", rs), "pests", NA),
		ifelse(grepl("\\bRATS?\\b", rs), "rodents", NA),
		ifelse(grepl("TUNGRO|BLB|BLAST|NECK ROT|FUNGUS|SHEATH", rs), "disease", NA),
		ifelse(grepl("TYPHOON|WIND", rs), "wind", NA),
		ifelse(grepl("FLOOD|SUBMERG", rs), "flood", NA),
		ifelse(grepl("WEED", rs), "weeds", NA),
		ifelse(grepl("COLD", rs), "cold", NA),
		ifelse(grepl("HEAT", rs), "heat", NA)
	)
	d$stress <- apply(st, 1, function(x) if (all(is.na(x))) NA else paste(x[!is.na(x)], collapse=";"))

	d$yield[d$yield > 14000] <- NA

	d$country <- "Philippines"
	# Fill missing adm1 from adm2 lookup where PCODE was missing
	m2p <- unique(d[!is.na(d$adm1) & !is.na(d$adm2), c("adm2", "adm1")])
	miss <- is.na(d$adm1) & !is.na(d$adm2)
	d$adm1[miss] <- m2p$adm1[match(d$adm2[miss], m2p$adm2)]
	geo <- data.frame(
		adm1 = prov,
		longitude = c(120.6653, 119.9599, 121.821, 121.1858, 120.7969, 120.9886, 123.3345, 123.6402, 121.161, 117.8198, 122.7462, 123.0792, 122.0782, 124.3221, 124.9747, 123.437, 125.0563, 124.8397, 125.2078),
		latitude = c(17.9647, 15.8668, 16.8616, 16.5459, 15.4386, 15.0636, 13.3958, 13.1501, 13.2181, 8.8468, 11.2491, 11.4508, 10.7678, 9.9756, 11.164, 8.1454, 7.914, 7.1354, 6.8644),
		geo_uncertainty = c(7700, 17870, 19872, 9577, 7568, 9900, 7733, 12336, 29505, 23658, 14356, 7983, 13314, 9896, 7589, 10717, 30025, 11875, 15719)
	)
	d <- merge(d, geo, by="adm1", all.x=TRUE)
	d$geo_from_source <- FALSE
	d$geo_source <- "https://github.com/faeldon/philippines-json-maps"
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$trial_id <- paste(d$hhid, d$season, sep="_")
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	# Retain a household-level value only when the source has one distinct head record.
	rHead <- rHh[rHh$RELHEAD %in% "1", ]
	# Record schooling descriptions without converting them to guessed years.
	school <- trimws(rHead$EDUC)
	school_text <- tolower(school) %in% c("hs grad", "elem", "theology", "jr sec", "hs lev", "col lev")
	school[school %in% c("-", "-99", "99", "do not know")] <- NA_character_
	dHh <- data.frame(
		hhid = trimws(rHead$RECNO),
		age = num(rHead$AGE),
		sex = unname(c("1"="male", "2"="female")[trimws(rHead$SEX)]),
		education = ifelse(school_text, school, NA_character_),
		education_years = as.numeric(replace(school, school_text, NA_character_))
	)
	dHh <- unique(dHh[!is.na(dHh$hhid), ])
	repeated <- duplicated(dHh$hhid) | duplicated(dHh$hhid, fromLast=TRUE)
	dHh <- dHh[!repeated, ]
	d <- merge(d, dHh, by="hhid", all.x=TRUE, sort=FALSE)

	d$harvest_date <- ifelse(d$season == "wet", "2003", "2004")
	d$record_id <- as.integer(1:nrow(d))

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
