# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_rainfed: rain-fed land holding, ha
# soil_tested: whether the farmer has the soil tested (logical)
# aflatoxin_aware: whether the farmer has heard of aflatoxin contamination (logical)
# kernels_seen: whether the farmer has seen contaminated groundnut kernels or pods (logical)
# kernel_appearance: reported colour of contaminated kernels
# drought_timing: crop growth stage most affected in drought years
# drought_management: strategy used to manage drought risk
# variety_preference: trait used to choose the seed variety
# pest_control_method: how pests and diseases are controlled in the field
# pest_where: whether the reported pest occurs in the field or in storage
# stripping_method: how pods are stripped from the plants
# drying_place: where harvested pods are dried
# drying_days: duration of pod drying, days
# storage_days: duration of storage after harvest, days
# storage_method: structure or container used to store the pods
# storage_pest_control: precautions taken against storage pests and diseases
# sale_month: month in which the produce is normally sold

## NEW VALUES
# disease: bud necrosis
# disease: stem necrosis

carob_script <- function(path) {

"
Aflatoxin contamination problem in Anantapur district

Aflatoxin contamination problem studies  in Anantapur district of Andhra Pradesh of South India
"

issues <- "
	No coordinates in the data; the 12 villages have the point of their mandal headquarters.
	Most fertilizer entries list alternative products, so N, P and K and usually also fertilizer_type are NA.
	Land holdings in \"Agricultural information\" do not add up for hhid 47 (total missing) and hhid 55 (0 irrigated + 6 rain-fed against a total of 5); the values are kept as recorded.
	Four records answer \"No\" to applying farmyard manure, fertilizer or gypsum but give an application rate (3 for fertilizer, 1 for gypsum); for these the use and the amount are set to NA.
	The shares sold and consumed do not add up to 100% for 5 records; percentage_sold is NA for those.
	In \"Biotic constraints\", hhid 123 entered \"Helicoverpa\" under the 1st disease (used as a pest instead) and one storage pest is truncated (\"Groundnut bru\", read as groundnut bruchid).
	The currency of \"Yearly Income\" is not stated; INR is assumed from the Indian comma notation (2,00,000) and the location.
	Dharmavaram mandal was moved from Anantapur to the new Sri Sathya Sai district in 2022; adm2 is \"Anantapur\" as at the time of the survey.
"

notes <- "
	Household survey of 280 groundnut farmers in 12 villages of 4 mandals (Atmakur, Dharmavaram, Kuderu, Raptadu) of Anantapur district, Andhra Pradesh, India. There are no aflatoxin measurements; the survey records what farmers know and do.
	The six sheets hold the same 280 serial numbers and were matched on that number.
	Land holdings (acres) and application rates (tons or kg per acre) were converted with 1 acre = 0.4046863 ha.
	Regional Telugu crop names were standardized: chini -> orange, korra -> foxtail millet, kurbuja -> muskmelon, paddy -> rice, vegetables -> vegetable.
	The disease groups of the questionnaire were split into the diseases they name, joined with \";\".
	Crop is groundnut for all records; the crops of 2011-2013 are in crop_rotation, without their year and season.
	The long table holds, by hhid, the ranked field and storage pests, the ranked diseases, and the livestock numbers; order is the rank of the pest or disease, or the sequence of the animals.
	NOT PROCESSED, Personal information: name of the farmer and mobile number (personal data); No.Children (no age limit to map it to hh_child_18, and the column mixes counts with \"NoChildren\", \"N0\" and \"Nil\").
	NOT PROCESSED, Agricultural information: \"Other (specify)\" livestock, which is empty for all records.
	Stress is drought (278 records) with zinc deficiency where reported (122); 2 answers of \"Rainfall\" are left out.
	NOT PROCESSED, GAP's: the \"who does this work\" columns, the questions with one answer only, and the reasons given.
	NOT PROCESSED, Market: who sells, and whether the crop is sold immediately after harvest (all Yes, reason \"Lack of money in hand\").
"

	uri <- "doi:10.21421/D2/CEARED"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 4,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "Aflatoxin problem Anantapur AP India.xlsx"]
	r1 <- carobiner::read.excel(f, sheet = "Personal information", skip = 1, na = c("NA", ""))
	r2 <- carobiner::read.excel(f, sheet = "Agricultural information", skip = 4, col_names = FALSE, na = c("NA", ""))
	r3 <- carobiner::read.excel(f, sheet = "Biotic constraints", skip = 1, na = c("NA", ""))
	r4 <- carobiner::read.excel(f, sheet = "Abiotic constraints ", skip = 1, na = c("NA", ""))
	r5 <- carobiner::read.excel(f, sheet = "Awareness on aflatoxin conta", skip = 2, na = c("NA", ""))
	r6 <- carobiner::read.excel(f, sheet = "GAP's", skip = 2, na = c("NA", ""), col_types = "text")
	r7 <- carobiner::read.excel(f, sheet = "Market ", skip = 1, na = c("NA", ""))

	# the sheets hold the same 280 serial numbers, but with blank and repeated header rows in between
	hhid <- as.character(r1[["S.No"]])
	stopifnot(!any(duplicated(hhid)))
	r2 <- r2[match(hhid, trimws(as.character(r2[[1]]))), ]
	r3 <- r3[match(hhid, trimws(as.character(r3[[1]]))), ]
	r4 <- r4[match(hhid, trimws(as.character(r4[[1]]))), ]
	r5 <- r5[match(hhid, trimws(as.character(r5[[1]]))), ]
	r6 <- r6[match(hhid, trimws(as.character(r6[[1]]))), ]
	r7 <- r7[match(hhid, trimws(as.character(r7[[1]]))), ]
	stopifnot(!any(is.na(r2[[1]]), is.na(r3[[1]]), is.na(r4[[1]]), is.na(r5[[1]]), is.na(r6[[1]]), is.na(r7[[1]])))

	acre <- 0.4046863

	yesno <- function(x) {
		z <- tolower(trimws(as.character(x)))
		z[z == "n0"] <- "no"
		out <- rep(NA, length(z))
		out[z == "yes"] <- TRUE
		out[z == "no"] <- FALSE
		out
	}

	# rates are given per acre, as a weight of product, sometimes in tons
	rate_per_ha <- function(x) {
		z <- tolower(trimws(as.character(x)))
		z[is.na(z)] <- ""
		m <- regexpr("[0-9]+\\.?[0-9]*(?=[^0-9]*(kg|ton))", z, perl = TRUE)
		ok <- m > 0
		val <- rep(NA_real_, length(z))
		val[ok] <- as.numeric(regmatches(z, m)) * ifelse(grepl("ton", z[ok]), 1000, 1) / acre
		val
	}

	om_used <- yesno(r6[[7]])
	om_amount <- rate_per_ha(r6[[8]])
	fert_used <- yesno(r6[[15]])
	fert_amount <- rate_per_ha(r6[[16]])
	gyp_used <- yesno(r6[[18]])
	gyp_amount <- rate_per_ha(r6[[19]])
	# "no" without a rate means nothing was applied; "no" with a rate is contradictory
	om_amount[!is.na(om_used) & !om_used & is.na(om_amount)] <- 0
	fert_amount[!is.na(fert_used) & !fert_used & is.na(fert_amount)] <- 0
	gyp_amount[!is.na(gyp_used) & !gyp_used & is.na(gyp_amount)] <- 0
	om_used[!is.na(om_used) & !om_used & om_amount > 0] <- NA
	fert_used[!is.na(fert_used) & !fert_used & fert_amount > 0] <- NA
	gyp_used[!is.na(gyp_used) & !gyp_used & gyp_amount > 0] <- NA
	om_amount[is.na(om_used)] <- NA
	fert_amount[is.na(fert_used)] <- NA
	gyp_amount[is.na(gyp_used)] <- NA

	# only two records name a single fertilizer product; the others list alternatives
	fert_raw <- trimws(as.character(r6[[16]]))
	fert_type <- rep(NA_character_, length(fert_raw))
	fert_type[!is.na(fert_used) & !fert_used] <- "none"
	fert_type[grepl("^DAP[ ]+[0-9]", fert_raw)] <- "DAP"
	fert_type[grepl("^17:17:17[ ]+[0-9]", fert_raw)] <- "NPK"

	education <- gsub("([0-9](st|nd|rd|th))class", "\\1 class", trimws(as.character(r1[["Educational level"]])), ignore.case = TRUE)
	education[toupper(education) == "NIL"] <- "none"
	education[education %in% c("BA", "BSC", "Degree")] <- "degree"
	education <- tolower(education)

	appear <- tolower(gsub("[[:space:]]+", " ", as.character(r5[[5]])))
	kernel <- rep(NA_character_, length(appear))
	kernel[grepl("yellow[ -]*green|green yellow", appear)] <- "yellow-green"
	kernel[is.na(kernel) & grepl("yellow", appear)] <- "yellow"
	kernel[is.na(kernel) & grepl("black", appear)] <- "black"
	kernel[is.na(kernel) & grepl("green", appear)] <- "green"

	# drought is the major constraint for all but two records; zinc deficiency is reported separately
	drought <- tolower(trimws(as.character(r4[[2]]))) == "drought"
	zinc <- tolower(trimws(as.character(r4[[5]]))) == "zinc"
	drought[is.na(drought)] <- FALSE
	zinc[is.na(zinc)] <- FALSE
	stress <- rep(NA_character_, length(hhid))
	stress[drought] <- "drought"
	stress[zinc] <- "zinc deficiency"
	stress[drought & zinc] <- "drought;zinc deficiency"

	# the shares of produce sold and consumed are given as percentages, or as proportions for two records
	sold <- as.numeric(r6[[41]])
	kept <- as.numeric(r6[[42]])
	sold[!is.na(sold) & sold <= 1] <- sold[!is.na(sold) & sold <= 1] * 100
	kept[!is.na(kept) & kept <= 1] <- kept[!is.na(kept) & kept <= 1] * 100
	sold[!is.na(sold) & !is.na(kept) & abs(sold + kept - 100) > 1] <- NA

	strip <- tolower(gsub("[[:space:]]+", " ", trimws(as.character(r6[[26]]))))
	strip[grepl("macc?hine", strip)] <- "stripper machine"
	strip[grepl("fingers", strip)] <- "manual"

	variety_pref <- tolower(gsub("[[:space:]]+", " ", trimws(as.character(r6[[6]]))))
	variety_pref[grepl("^high.?y", variety_pref)] <- "high yielding"
	variety_pref[grepl("^low cost", variety_pref)] <- "low seed cost or subsidy"

	# columns 5 to 10 of the agricultural sheet are the kharif and rabi crops of 2013, 2012 and 2011
	cc <- do.call(rbind, lapply(5:10, function(i) {
		parts <- strsplit(gsub("&| and ", ",", as.character(r2[[i]]), ignore.case = TRUE), ",")
		data.frame(hhid = rep(hhid, lengths(parts)), crop = tolower(gsub("[[:space:]]+", " ", trimws(unlist(parts)))))
	}))
	cc <- cc[!is.na(cc$crop) & nzchar(cc$crop), ]
	cc$crop[cc$crop == "grpoundnut"] <- "groundnut"
	cc$crop[cc$crop == "paddy"] <- "rice"
	cc$crop[cc$crop == "pigeonpea"] <- "pigeon pea"
	cc$crop[cc$crop == "chilli"] <- "chili pepper"
	cc$crop[cc$crop == "castor"] <- "castor bean"
	cc$crop[cc$crop == "water melon"] <- "watermelon"
	cc$crop[cc$crop == "chini"] <- "orange"
	cc$crop[cc$crop == "korra"] <- "foxtail millet"
	cc$crop[cc$crop == "kurbuja"] <- "muskmelon"
	cc$crop[cc$crop == "vegetables"] <- "vegetable"
	rotation <- tapply(cc$crop, cc$hhid, function(i) paste(unique(i), collapse = ";"))[hhid]

	mandal <- carobiner::fix_name(trimws(r1[["Name of the mandal"]]), "title")
	mandal[mandal == "Kudaeru"] <- "Kuderu"
	mandal[mandal == "Rapthadu"] <- "Raptadu"

	d <- data.frame(
		hhid = hhid,
		trial_id = hhid,
		country = "India",
		adm1 = "Andhra Pradesh",
		adm2 = "Anantapur",
		adm3 = mandal,
		location = carobiner::fix_name(trimws(r1[["Name of the village"]]), "title"),
		crop = "groundnut",
		crop_rotation = unname(rotation),
		sex = tolower(trimws(r1$Gender)),
		age = as.numeric(r1$Age),
		education = education,
		civil_status = tolower(trimws(r1[["Mariatal status"]])),
		hh_income = as.numeric(gsub(",", "", as.character(r1[["Yearly Income"]]))),
		currency = "INR",
		farmland = as.numeric(r2[[4]]) * acre,
		land_irrigated = as.numeric(r2[[2]]) * acre,
		land_rainfed = as.numeric(r2[[3]]) * acre,
		soil_tested = yesno(r6[[2]]),
		variety_preference = variety_pref,
		OM_used = om_used,
		OM_type = ifelse(is.na(om_used), NA_character_, ifelse(om_used, "farmyard manure", "none")),
		OM_amount = om_amount,
		residue_prevcrop_used = FALSE,
		fertilizer_used = fert_used,
		fertilizer_type = fert_type,
		fertilizer_amount = fert_amount,
		soil_amendment_type = ifelse(is.na(gyp_used), NA_character_, ifelse(gyp_used, "gypsum or lime", "none")),
		soil_amendment = gyp_amount,
		stress = stress,
		drought_timing = tolower(trimws(as.character(r4[[3]]))),
		drought_management = tolower(trimws(as.character(r4[[4]]))),
		pest_control_method = tolower(trimws(as.character(r3[[12]]))),
		aflatoxin_aware = yesno(r5[[2]]),
		kernels_seen = yesno(r5[[4]]),
		kernel_appearance = kernel,
		harvest_method = "manual",
		stripping_method = strip,
		drying_place = tolower(trimws(as.character(r6[[31]]))),
		drying_days = as.numeric(r6[[32]]),
		storage_days = as.numeric(r6[[37]]),
		storage_method = tolower(trimws(as.character(r6[[38]]))),
		storage_pest_control = tolower(trimws(gsub("[[:space:]]+", " ", as.character(r6[[40]])))),
		percentage_sold = sold,
		market_type = tolower(trimws(as.character(r7[[2]]))),
		sale_month = trimws(as.character(r7[[7]])),
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)

	# village coordinates are not available; the four mandal headquarters are used instead
	# https://en.wikipedia.org/wiki/Atmakur_mandal,_Anantapur_district
	# https://en.wikipedia.org/wiki/Dharmavaram,_Sri_Sathya_Sai_district
	# https://en.wikipedia.org/wiki/Kudair
	# https://en.wikipedia.org/wiki/Raptadu
	geo <- data.frame(
		adm3 = c("Atmakur", "Dharmavaram", "Kuderu", "Raptadu"),
		latitude = c(14.64583, 14.43, 14.73333, 14.61778),
		longitude = c(77.35639, 77.72, 77.43333, 77.60528)
	)
	i <- match(d$adm3, geo$adm3)
	d$latitude <- geo$latitude[i]
	d$longitude <- geo$longitude[i]
	d$geo_uncertainty <- 15000
	d$geo_source <- "Wikipedia; mandal headquarters"

	# hhid 123 entered a pest under the 1st disease
	dis1 <- trimws(gsub("[[:space:]]+", " ", as.character(r3[[7]])))
	extra_pest <- ifelse(tolower(dis1) == "helicoverpa", "Helicoverpa", NA_character_)
	dis1[tolower(dis1) == "helicoverpa"] <- NA_character_

	pest_rows <- function(x, where, rank) {
		z <- tolower(gsub("[[:space:]]+", " ", trimws(as.character(x))))
		z[grepl("leaf fo?l?oder|leaf folder", z)] <- "leaf folder"
		z[grepl("helico ?verpa", z)] <- "Helicoverpa"
		z[grepl("spodoptera", z)] <- "Spodoptera"
		z[grepl("red ?h[ai]+ry cater", z)] <- "red hairy caterpillar"
		z[grepl("jassid", z)] <- "jassid"
		z[grepl("redweevil|red weevil", z)] <- "red weevil"
		z[grepl("^groundnut bru", z)] <- "groundnut bruchid"
		z[grepl("groundnut bruchid& red flour", z)] <- "groundnut bruchid;red flour beetle"
		data.frame(hhid = hhid, pest_species = z, pest_where = where, order = rank)[!is.na(z), ]
	}
	pests <- rbind(
		pest_rows(r3[[2]], "field", 1L),
		pest_rows(r3[[3]], "field", 2L),
		pest_rows(r3[[4]], "field", 3L),
		pest_rows(r3[[5]], "field", 4L),
		pest_rows(extra_pest, "field", 5L),
		pest_rows(r3[[11]], "storage", 1L)
	)

	dis_rows <- function(x, rank) {
		z <- tolower(gsub("[[:space:]]+", " ", trimws(as.character(x))))
		v <- rep(NA_character_, length(z))
		v[grepl("^viral", z)] <- "bud necrosis;stem necrosis"
		v[grepl("^soil borne", z) & grepl("root rot", z)] <- "stem rot;root rot"
		v[grepl("^soil borne", z) & !grepl("root rot", z)] <- "stem rot;pod rot"
		v[grepl("^foliar", z) & grepl("leaf spot", z)] <- "leaf spot;rust"
		v[grepl("^foliar", z) & !grepl("leaf spot", z)] <- "leaf diseases"
		data.frame(hhid = hhid, disease = v, order = rank)[!is.na(v), ]
	}
	diseases <- rbind(dis_rows(dis1, 1L), dis_rows(r3[[8]], 2L), dis_rows(r3[[9]], 3L))

	animal_rows <- function(x, animal, rank) {
		n <- as.numeric(x)
		data.frame(hhid = hhid, animal = animal, heads = n, order = rank)[!is.na(n), ]
	}
	livestock <- rbind(
		animal_rows(r2[[11]], "cattle", 1L),
		animal_rows(r2[[12]], "buffalo", 2L),
		animal_rows(r2[[13]], "sheep", 3L),
		animal_rows(r2[[14]], "goat", 4L)
	)

	long <- carobiner::bindr(pests, diseases, livestock)

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
