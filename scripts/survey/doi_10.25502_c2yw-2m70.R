# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farm_income_perc: part of the household income that comes from crops and livestock (%)
# production_use: main use of the farm production (home consumption or sale)
# most_important_crop: most important crop(s) for the household
# wealth_class: wealth category of the household
# hh_assets: goods owned by the household
# food_shortage_months: months in which the household struggles to get sufficient food

carob_script <- function(path) {

"N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. This dataset covers a Uganda baseline survey of crop management practices in Kapchorwa district (Chema sub-county), covering household demographics, livestock composition, and per-plot crop/fertilizer management."

issues <- "
	The unit of the fertilizer amounts is not given. They were used as kg per field.
	With that, most rates are 25 to 500 kg/ha. They would be too low for fields of 0.02 to 0.1 ha if they were kg/ha.
	Household BL_UG### codes are also used in doi:10.25502/RMSE-1711/D, but for other households.
"

notes <- "
	There is one row for each crop in a field. This survey has no production data.
	A field without a fertilizer type and with an amount of zero is unfertilized.
	The amount is missing if there is a fertilizer type and the amount is zero.
	NPK is 17-17-17; this is given for one field. 'Chapa milli' ('Chapa Mbili') was considered to be NPK.
	The GPS coordinates are rounded to 0.1 degree. They are the same for all 52 households that have them.
	These coordinates were also used for the other 23 households, that are in the same sub-county.
	Trees are eucalyptus or unknown; grass bunds are pasture.
	Livestock numbers are in the long table. Poultry was not split into species.
	NOT PROCESSED
	a_general_2.csv: phone numbers (private)
	a_general_2.csv: age and education of the household head if that is not the respondent
	c_other_information.csv: opinions on climbing beans, and questions of the farmers
"

	uri <- "doi:10.25502/c2yw-2m70"
	group <- "survey"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group,
		major = NA, minor = NA,
		data_organization = "IITA",
		publication = NA,
		project = "N2Africa",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_completion = 95,
		carob_LLM = "Claude Opus 5.6",
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-07-13",
		carob_effort = 3,
		design = NA
	)

	f1 <- ff[basename(ff) == "a_general_1.csv"]
	f2 <- ff[basename(ff) == "a_general_2.csv"]
	f3 <- ff[basename(ff) == "a_livestock_composition.csv"]
	f4 <- ff[basename(ff) == "b_crop_management.csv"]
	f5 <- ff[basename(ff) == "a_general_3.csv"]
	f6 <- ff[basename(ff) == "a_importance_agriculture.csv"]
	f7 <- ff[basename(ff) == "a_nutrition.csv"]
	f8 <- ff[basename(ff) == "a_possessed_items.csv"]
	f9 <- ff[basename(ff) == "c_other_information.csv"]

	r1 <- read.csv(f1, na.strings = c("", "NA"), colClasses = c(date_interview = "character"))
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	r6 <- read.csv(f6, na.strings = c("", "NA"))
	r7 <- read.csv(f7, na.strings = c("", "NA"))
	r8 <- read.csv(f8, na.strings = c("", "NA"))
	r9 <- read.csv(f9, na.strings = c("", "NA"))

	# a_general_1.csv
	d1 <- data.frame(
		hhid = r1$farm_id,
		country = "Uganda",
		adm1 = r1$district,
		location = paste0(trimws(r1$village), ", ", trimws(r1$parish), " parish, ", trimws(r1$sub_county)),
		latitude = 1.4,
		longitude = 34.4,
		elevation = as.numeric(r1$gps_altitude),
		geo_from_source = !is.na(r1$gps_latitude),
		geo_uncertainty = 8000,
		geo_source = ifelse(is.na(r1$gps_latitude), "coordinates of the other households in this dataset", NA),
		interview_date = as.character(as.Date(r1$date_interview, "%d%m%Y")),
		survey_year = 2014L,
		# all farm sizes are in acres
		farmland = as.numeric(r1$farm_size) * 0.4046863
	)

	# a_general_2.csv
	d2 <- data.frame(
		hhid = r2$farm_id,
		sex = carobiner::replace_values(r2$sex_farmer, c("M", "F"), c("male", "female")),
		age = as.numeric(r2$age_farmer),
		is_head = r2$respondent_head_hh == "Y",
		hh_size = as.numeric(r2$total_number_hh),
		hh_adult_women = r2$females_17_35 + r2$females_36_60,
		hh_adult_men = r2$males_17_35 + r2$males_36_60,
		hh_child_18 = r2$females_0_16 + r2$males_0_16,
		hh_elders = r2$females_over_60 + r2$males_over_60,
		education = tolower(r2$highest_education_hh)
	)
	d2$hh_size[which(d2$hh_size == 0)] <- NA
	i <- which(rowSums(d2[, c("hh_adult_women", "hh_adult_men", "hh_child_18", "hh_elders")]) == 0)
	d2[i, c("hh_adult_women", "hh_adult_men", "hh_child_18", "hh_elders")] <- NA

	# a_general_3.csv
	d5 <- data.frame(
		hhid = r5$farm_id,
		hired_labour = !grepl("^No", r5$labour_hired),
		production_use = tolower(gsub(",.*", "", r5$farm_production_use)),
		most_important_crop = gsub(" (&|and) ", ";", tolower(r5$most_important_crop)),
		wealth_class = tolower(r5$wealth_category_hh)
	)
	d5$most_important_crop <- gsub("beans?", "common bean", d5$most_important_crop)

	# a_importance_agriculture.csv
	r6$item <- gsub("remitttances", "remittances", tolower(r6$item))
	# these are cut off in the source
	r6$item <- gsub("off-fa$", "off-farm", r6$item)
	r6$item <- gsub("in agr[a-z]*$", "in agriculture", r6$item)
	src <- aggregate(item ~ farm_id, r6, \(x) paste(x, collapse = ";"))
	r6$farm <- ifelse(r6$item %in% c("cropping", "livestock"), r6$percentage, 0)
	inc <- aggregate(cbind(farm, percentage) ~ farm_id, r6, sum)
	d6 <- merge(src, inc, by = "farm_id")
	d6 <- data.frame(hhid = d6$farm_id, hh_income_source = d6$item, farm_income_perc = round(100 * d6$farm / d6$percentage, 1))

	# a_nutrition.csv
	mnt <- c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec")
	d7 <- data.frame(
		hhid = r7$farm_id,
		food_shortage_months = apply(r7[, mnt], 1, \(x) {
			if (any(x == "Y")) paste(mnt[x == "Y"], collapse = ";") else "none"
		})
	)

	# a_possessed_items.csv
	r8 <- r8[r8$no > 0, ]
	d8 <- aggregate(item ~ farm_id, r8, \(x) paste(trimws(tolower(x)), collapse = ";"))
	names(d8) <- c("hhid", "hh_assets")

	# c_other_information.csv
	d9 <- data.frame(hhid = r9$farm_id, cooperative_member = r9$member_farmer_group_cooperative == "Y")

	# a_livestock_composition.csv: long table
	animal <- tolower(gsub(" .*", "", trimws(r3$livestock_type)))
	dlong <- data.frame(
		hhid = r3$farm_id,
		animal = carobiner::replace_values(animal, c("goats", "pigs"), c("goat", "pig")),
		heads = as.numeric(r3$livestock_number)
	)
	dlong <- dlong[!is.na(dlong$animal), ]
	dlong <- aggregate(heads ~ hhid + animal, dlong, sum)

	# b_crop_management.csv
	# amounts are kg per field
	ft1 <- tolower(trimws(r4$min_fert_type_1))
	ft2 <- tolower(trimws(r4$min_fert_type_2))
	ft1[which(ft1 == "chapa milli")] <- "npk"
	ft2[which(ft2 == "17-17-17")] <- "npk"
	ft2[which(ft2 == "can+urea")] <- "can;urea"
	a1 <- ifelse(!is.na(ft1) & r4$amount_1 == 0, NA, r4$amount_1)
	a2 <- ifelse(!is.na(ft2) & r4$amount_2 == 0, NA, r4$amount_2)
	fused <- !is.na(ft1) | !is.na(ft2)

	# fraction of N, P and K. The composition of the CAN and urea mixture is unknown
	fert <- data.frame(
		type = c("dap", "npk", "can", "urea", "can;urea"),
		N = c(0.18, 0.17, 0.26, 0.46, NA),
		P = c(0.46 / 2.29, 0.17 / 2.29, 0, 0, 0),
		K = c(0, 0.17 / 1.2051, 0, 0, 0)
	)
	rate <- function(nutrient) {
		x1 <- ifelse(is.na(ft1), 0, a1 * fert[match(ft1, fert$type), nutrient])
		x2 <- ifelse(is.na(ft2), 0, a2 * fert[match(ft2, fert$type), nutrient])
		(x1 + x2) / r4$size_ha
	}
	ftype <- apply(cbind(ft1, ft2), 1, \(x) paste(na.omit(x), collapse = ";"))
	ftype <- gsub("dap", "DAP", gsub("npk", "NPK", gsub("can", "CAN", ftype)))
	ftype[!fused] <- "none"

	fields <- data.frame(
		hhid = r4$farm_id,
		field_id = as.character(r4$field),
		field_size = r4$size_ha,
		field_distance = r4$walking_distance_min,
		fertilizer_used = fused,
		fertilizer_type = ftype,
		fertilizer_amount = (a1 + a2) / r4$size_ha,
		N_fertilizer = rate("N"),
		P_fertilizer = rate("P"),
		K_fertilizer = rate("K"),
		OM_used = r4$organic_input_applied == "Y",
		inoculated = r4$inoculant_applied == "Y",
		soil_quality = tolower(r4$fertility_field)
	)

	# one row for each crop in a field
	d4 <- lapply(1:5, \(i) {
		data.frame(fields, rec = 1:nrow(r4),
			crop = tolower(trimws(r4[[paste0("crop_", i)]])),
			variety = tolower(trimws(r4[[paste0("variety_", i)]])),
			share = r4[[paste0("crop_", i, "_rel_share")]])
	})
	d4 <- do.call(rbind, d4)
	d4 <- d4[!is.na(d4$crop), ]
	d4$variety_type <- ifelse(grepl("bush bean", d4$crop), "bush", ifelse(grepl("climbing bean", d4$crop), "climbing", NA))
	i <- d4$crop == "trees"
	d4$crop[i] <- ifelse(grepl("^eucal", d4$variety[i]), "eucalyptus", "unknown")
	i <- d4$crop %in% c("eucalyptus", "unknown", "pasture", "grass bunds")
	d4$variety[i] <- NA
	d4$crop <- carobiner::replace_values(d4$crop,
		c("bananan", "bean", "beans", "bush bean", "bush beans", "climbing bean", "climbing beans", "casava", "irish potato", "sweet potato", "grass bunds"),
		c("banana", rep("common bean", 6), "cassava", "potato", "sweetpotato", "pasture"), must_have = FALSE)
	d4$variety <- carobiner::replace_values(d4$variety,
		c("imporved", "imporved&local", "tanzania&tasau", "6-14 hybrid", "unkwon", "unknown", "hybrid longa 10 & 5-13"),
		c("improved", "improved;local", "tanzania;tasau", "hybrid 6-14", NA, NA, "hybrid longe 10;hybrid 5-13"), must_have = FALSE)

	# bush and climbing beans in the same field
	d4 <- d4[!duplicated(d4[, c("rec", "crop", "variety_type", "variety")]), ]
	all_crops <- split(d4$crop, d4$rec)
	d4$intercrops <- mapply(\(crop, rec) paste(setdiff(all_crops[[rec]], crop), collapse = ";"), d4$crop, as.character(d4$rec))
	d4$intercropped <- d4$intercrops != ""
	d4$intercrops[!d4$intercropped] <- NA
	d4$intercrop_fraction <- ifelse(d4$intercropped, d4$share / 100, NA)
	d4$share <- d4$rec <- NULL

	d <- merge(d1, d4, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = "hhid", all.x = TRUE)
	d <- merge(d, d7, by = "hhid", all.x = TRUE)
	d <- merge(d, d8, by = "hhid", all.x = TRUE)
	d <- merge(d, d9, by = "hhid", all.x = TRUE)

	# the household is the unit of the survey
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
