# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# irrigation_method: "bottle" (bottle/"Museveni" irrigation) not in terminag values_irrigation.

carob_script <- function(path) {

"
Enhancing Resilient and Adaptive Agricultural Livelihoods In Uganda—Scaling of Successful Technologies - 2024 Annual Outcome Survey Dataset.

The Activity aims to improve smallholder farmers’ livelihoods through increased incomes resulting from increased yields, better organization, and coordination of farmers, improved post-harvest handling, and improved business models. The scaling will encompass the targeting of a broader geographical coverage, a more significant number of beneficiaries adopting and utilizing the successful technologies, tools, approaches, and lessons, and in engaging with more private and public stakeholders, thereby enhancing the resilience of agricultural livelihoods. The activity covers 18 districts in six regions of Uganda, which were selected based on the USAID GFSS ZOI.These include districts in Central Uganda (Luweero and Nakaseke); Northern Uganda (Gulu, Oyam, Lira, and Apac); Eastern Uganda (Mbale, Manafwa, Sironko, and Iganga); Karamoja (Abim); Southwestern Uganda (Rakai, Isingiro, Ntungamo, and Bushenyi); and Western Uganda (Kabarole, Kamwenge, and Bundibugyo). v
"

	issues <- "
	~15 extreme 2024 yields (up to 7.7e6 kg/ha) match UGX on-farm income entries; kept as recorded.
	Some GPS points fall in neighboring GADM districts (e.g. 40 Bushenyi rows in Kabarole); kept as recorded.
	Yield moisture and fresh/dry basis are not stated in the questionnaire; yield_isfresh left NA.
	No publication DOI in the deposit.
	"

	notes <- "
	USAID ERAAL / IITA-NARO 2024 annual outcome survey, Uganda (n = 756 households).
	Questionnaire PDF confirms land areas are in acres (x 0.4046863 -> ha) and harvests in kg.
	Reshaped to household x crop x season for coffee, common bean, and maize (Jul-Dec 2023 = second, Jan-May 2024 = first).
	Coffee is perennial; one cultivated area covers both seasons (not to be summed across seasons).
	Elevation 0 m (186 households) is a GPS altitude sentinel in highland Uganda and set to NA.
	3 missing and 2 corrupted GPS points (ID 407, 471) imputed from peer parish/sub-county/district centroids.
	District mapped to adm1 (Luweero -> Luwero for GADM), sub-county to adm3, parish to adm4.
	Beneficiary age (ERAAL29) is completely empty in the raw file.
	Not processed: Practice-specific adoption areas and intra-household decision-maker columns (ERAAL4142-ERAAL433251).
	Not processed: Post-harvest handling details (sorting, grading, storage, drying) and shock food-security perception items (ERAAL52-ERAAL55).
	Not processed: Free-text other soil fertility and cultural practices, shade tree species/counts, and GPS precision.
	Not processed: data_dictionary.csv and questionnaire PDF: documentation used for units and column mapping.
	"

	uri <- "doi:10.25502/1bst-0536/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; NARO",
		publication = NA,
		project = "ERAAL",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 60,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "usaid_eraal_activity_iita-naro_annual_outcome_survey.csv"]

	# Household-level annual outcome survey (756 rows)
	r <- read.csv(f, na.strings = c("", "NA", "N/A"), fileEncoding = "CP1252")

	# Household-level table; land areas converted from acres to ha (questionnaire PDF)
	ha <- 0.4046863
	po <- tolower(trimws(as.character(r$ERAAL26)))
	inc <- rowSums(cbind(
		as.numeric(r$ERAAL36), as.numeric(r$ERAAL37),
		as.numeric(r$ERAAL38), as.numeric(r$ERAAL39)
	), na.rm = TRUE)
	inc[is.na(r$ERAAL36) & is.na(r$ERAAL37) & is.na(r$ERAAL38) & is.na(r$ERAAL39)] <- NA_real_

	# Household 12-month crop-related shocks mapped to terminag stress vocabulary
	st_list <- list(
		ifelse(!is.na(r$ERAAL51k) & r$ERAAL51k == 1, "excess water", NA_character_),
		ifelse(!is.na(r$ERAAL51l) & r$ERAAL51l == 1, "drought", NA_character_),
		ifelse(!is.na(r$ERAAL51o) & r$ERAAL51o == 1, "disease", NA_character_),
		ifelse(!is.na(r$ERAAL51p) & r$ERAAL51p == 1, "pests", NA_character_),
		ifelse(!is.na(r$ERAAL51d) & r$ERAAL51d == 1, "theft", NA_character_)
	)
	stress <- apply(do.call(cbind, st_list), 1, function(z) {
		z <- z[!is.na(z)]
		if (length(z) == 0) NA_character_ else paste(z, collapse = "; ")
	})
	stress[!is.na(r$ERAAL51j) & r$ERAAL51j == 1 & is.na(stress)] <- "none"

	d_hh <- data.frame(
		hhid = as.character(r$ID),
		interview_date = substr(as.character(r$ERAAL11), 1, 10),
		survey_year = 2024L,
		country = "Uganda",
		adm1 = carobiner::fix_name(trimws(r$ERAAL22), "title"),
		adm3 = carobiner::fix_name(trimws(r$ERAAL23), "title"),
		adm4 = carobiner::fix_name(trimws(r$ERAAL24), "title"),
		location = carobiner::fix_name(trimws(r$ERAAL25), "title"),
		latitude = as.numeric(r$latitude),
		longitude = as.numeric(r$longitude),
		elevation = as.numeric(r$altitude),
		sex = tolower(trimws(r$ERAAL28)),
		civil_status = tolower(trimws(r$ERAAL210)),
		education_years = as.numeric(r$ERAAL211),
		is_head = ifelse(r$ERAAL212 == "Yes", TRUE, ifelse(r$ERAAL212 == "No", FALSE, NA)),
		cooperative_member = ifelse(is.na(po), NA, !(po %in% c("none", "no", "nil"))),
		farmland_owned = as.numeric(r$ERAAL31) * ha,
		farmland_rentedin = as.numeric(r$ERAAL32) * ha,
		farmland_rentedout = as.numeric(r$ERAAL33) * ha,
		cropland = as.numeric(r$ERAAL34) * ha,
		hh_income = inc,
		currency = "UGX",
		stress = stress
	)
	d_hh$adm1[d_hh$adm1 == "Luweero"] <- "Luwero"
	# Altitude 0 m is a missing-GPS-elevation sentinel in highland Uganda
	d_hh$elevation[!is.na(d_hh$elevation) & d_hh$elevation == 0] <- NA_real_

	# Impute 3 missing and 2 corrupted GPS readings (outside Uganda) from peer centroids
	d_hh$geo_from_source <- !is.na(d_hh$latitude) & !is.na(d_hh$longitude) &
		d_hh$longitude >= 29.5 & d_hh$longitude <= 35.1
	d_hh$geo_uncertainty <- ifelse(d_hh$geo_from_source, as.numeric(r$precision), NA_real_)
	d_hh$geo_source <- ifelse(d_hh$geo_from_source, "GPS", NA_character_)
	d_geo <- data.frame(
		hhid = c("78", "378", "407", "471", "677"),
		lat_imp = c(0.6537, 1.1913, 0.4299, -0.5835, 1.1945),
		lon_imp = c(32.7062, 34.3405, 30.2790, 30.2876, 34.3163),
		unc_imp = c(5000, 15000, 5000, 5000, 5000),
		src_imp = c(
			"parish peer median GPS", "district peer median GPS",
			"sub-county peer median GPS", "parish peer median GPS",
			"parish peer median GPS"
		)
	)
	d_hh <- merge(d_hh, d_geo, by = "hhid", all.x = TRUE)
	imp <- !d_hh$geo_from_source
	d_hh$latitude[imp] <- d_hh$lat_imp[imp]
	d_hh$longitude[imp] <- d_hh$lon_imp[imp]
	d_hh$geo_uncertainty[imp] <- d_hh$unc_imp[imp]
	d_hh$geo_source[imp] <- d_hh$src_imp[imp]
	d_hh$lat_imp <- d_hh$lon_imp <- d_hh$unc_imp <- d_hh$src_imp <- NULL

	# Helper to build one crop x season table (6 uniform crop-season blocks)
	make_crop <- function(crop, season, pdate, ypart, area_ac, harv_kg, imp_yn, var_txt,
		bio_yn, bio_txt, mech_yn, herb_yn, om_yn, fert_yn, line_yn,
		irr_bottle, irr_drip, irr_sprink) {
		area_ac <- as.numeric(area_ac)
		harv_kg <- as.numeric(harv_kg)
		# Drop households not growing this crop or with 0 area and 0 harvest in this season
		keep <- (!is.na(area_ac) & area_ac > 0) | (!is.na(harv_kg) & harv_kg > 0)
		area_ha <- ifelse(!is.na(area_ac[keep]) & area_ac[keep] > 0, area_ac[keep] * ha, NA_real_)
		yld <- ifelse(!is.na(area_ha) & !is.na(harv_kg[keep]), harv_kg[keep] / area_ha, NA_real_)

		v <- trimws(gsub("\\s*[,;]\\s*", "; ", as.character(var_txt[keep])))
		v <- trimws(gsub("(;\\s*)+$", "", v))
		v[v == ""] <- NA_character_

		bp <- trimws(gsub("\\s*[,;]\\s*", "; ", as.character(bio_txt[keep])))
		bp <- trimws(gsub("(;\\s*)+$", "", bp))
		bp[bp == ""] <- NA_character_

		m_yes <- !is.na(mech_yn[keep]) & mech_yn[keep] == "Yes"
		m_no <- !is.na(mech_yn[keep]) & mech_yn[keep] == "No"
		h_yes <- !is.na(herb_yn[keep]) & herb_yn[keep] == "Yes"
		h_no <- !is.na(herb_yn[keep]) & herb_yn[keep] == "No"
		w_done <- ifelse(m_yes | h_yes, TRUE, ifelse(m_no & h_no, FALSE, NA))
		w_meth <- ifelse(m_yes & h_yes, "mechanical; chemical",
			ifelse(m_yes, "mechanical", ifelse(h_yes, "chemical", NA_character_)))

		ib <- !is.na(irr_bottle[keep]) & irr_bottle[keep] == "Yes"
		id <- !is.na(irr_drip[keep]) & irr_drip[keep] == "Yes"
		is_ <- !is.na(irr_sprink[keep]) & irr_sprink[keep] == "Yes"
		any_irr_known <- !is.na(irr_bottle[keep]) | !is.na(irr_drip[keep]) | !is.na(irr_sprink[keep])
		irr <- ifelse(ib | id | is_, TRUE, ifelse(any_irr_known, FALSE, NA))
		irr_m <- apply(cbind(
			ifelse(ib, "bottle", NA_character_),
			ifelse(id, "drip", NA_character_),
			ifelse(is_, "sprinkler", NA_character_)
		), 1, function(z) {
			z <- z[!is.na(z)]
			if (length(z) == 0) NA_character_ else paste(z, collapse = "; ")
		})

		om_u <- ifelse(om_yn[keep] == "Yes", TRUE, ifelse(om_yn[keep] == "No", FALSE, NA))

		data.frame(
			hhid = as.character(r$ID[keep]),
			crop = crop,
			season = season,
			planting_date = pdate,
			variety = v,
			variety_type = ifelse(!is.na(imp_yn[keep]) & imp_yn[keep] == "Yes", "improved", NA_character_),
			field_size = area_ha,
			yield = yld,
			yield_part = ypart,
			yield_isfresh = as.logical(NA),
			OM_used = om_u,
			OM_type = ifelse(!is.na(om_u) & om_u, "farmyard manure", NA_character_),
			fertilizer_used = ifelse(fert_yn[keep] == "Yes", TRUE, ifelse(fert_yn[keep] == "No", FALSE, NA)),
			herbicide_used = ifelse(herb_yn[keep] == "Yes", TRUE, ifelse(herb_yn[keep] == "No", FALSE, NA)),
			biocide_used = ifelse(bio_yn[keep] == "Yes", TRUE, ifelse(bio_yn[keep] == "No", FALSE, NA)),
			biocide_product = bp,
			weeding_done = w_done,
			weeding_method = w_meth,
			planting_method = ifelse(!is.na(line_yn[keep]) & line_yn[keep] == "Yes", "line sowing", NA_character_),
			irrigated = irr,
			irrigation_method = irr_m
		)
	}

	na_col <- rep(NA_character_, nrow(r))
	d1 <- make_crop("coffee", "second", "2023", "seed", r$ERAAL411, r$ERAAL412,
		r$ERAAL414, r$ERAAL4141, r$ERAAL417, r$ERAAL4171, r$ERAAL419, r$ERAAL4110,
		r$ERAAL4111, r$ERAAL4112, na_col, r$ERAAL4120, r$ERAAL4121, r$ERAAL4122)
	d2 <- make_crop("coffee", "first", "2024", "seed", r$ERAAL411, r$ERAAL413,
		r$ERAAL414, r$ERAAL4141, r$ERAAL417, r$ERAAL4171, r$ERAAL419, r$ERAAL4110,
		r$ERAAL4111, r$ERAAL4112, na_col, r$ERAAL4120, r$ERAAL4121, r$ERAAL4122)
	d3 <- make_crop("common bean", "second", "2023", "seed", r$ERAAL421, r$ERAAL423,
		r$ERAAL425, r$ERAAL4251, r$ERAAL427, r$ERAAL4271, r$ERAAL429, r$ERAAL4211,
		r$ERAAL4213, r$ERAAL4215, r$ERAAL4219, na_col, na_col, na_col)
	d4 <- make_crop("common bean", "first", "2024", "seed", r$ERAAL422, r$ERAAL424,
		r$ERAAL426, r$ERAAL4261, r$ERAAL428, r$ERAAL4281, r$ERAAL4210, r$ERAAL4212,
		r$ERAAL4214, r$ERAAL4216, r$ERAAL4220, na_col, na_col, na_col)
	d5 <- make_crop("maize", "second", "2023", "grain", r$ERAAL431, r$ERAAL433,
		r$ERAAL435, r$ERAAL4351, r$ERAAL437, r$ERAAL4371, r$ERAAL439, r$ERAAL4311,
		r$ERAAL4313, r$ERAAL4315, r$ERAAL4321, na_col, r$ERAAL4323, r$ERAAL4325)
	d6 <- make_crop("maize", "first", "2024", "grain", r$ERAAL432, r$ERAAL434,
		r$ERAAL436, r$ERAAL4361, r$ERAAL438, r$ERAAL4381, r$ERAAL4310, r$ERAAL4312,
		r$ERAAL4314, r$ERAAL4317, r$ERAAL4322, na_col, r$ERAAL4324, r$ERAAL4327)

	d_crop <- rbind(d1, d2, d3, d4, d5, d6)
	d <- merge(d_hh, d_crop, by = "hhid", all = FALSE)
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$trial_id <- as.character(seq_len(nrow(d)))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
