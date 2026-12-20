# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# irrigation_method: "bottle" (bottle/"Museveni" irrigation) not in terminag values_irrigation.

carob_script <- function(path) {

"
Enhancing Resilient and Adaptive Agricultural Livelihoods In Uganda—Scaling of Successful Technologies - Annual Outcome Survey Dataset

The Activity aims to improve smallholder farmers’ livelihoods through increased incomes resulting from increased yields, better organization, and coordination of farmers, improved post-harvest handling, and improved business models. The scaling will encompass the targeting of a broader geographical coverage, a more significant number of beneficiaries adopting and utilizing the successful technologies, tools, approaches, and lessons, and in engaging with more private and public stakeholders, thereby enhancing the resilience of agricultural livelihoods. The activity covers 18 districts in six regions of Uganda, which were selected based on the USAID GFSS ZOI.These include districts in Central Uganda (Luweero and Nakaseke); Northern Uganda (Gulu, Oyam, Lira, and Apac); Eastern Uganda (Mbale, Manafwa, Sironko, and Iganga); Karamoja (Abim); Southwestern Uganda (Rakai, Isingiro, Ntungamo, and Bushenyi); and Western Uganda (Kabarole, Kamwenge, and Bundibugyo).
"

	issues <- "
	Duplicate of doi:10.25502/2fxj-4240/d (same 531 households, identical GPS; this file retains producer organization names); reject one.
	Yield moisture and fresh/dry basis are not stated; yield_isfresh left NA.
	Some interview_date entries show 2023 dates despite 2022 survey; kept as recorded.
	No publication DOI in the deposit.
	"

	notes <- "
	USAID ERAAL / IITA-NARO 2022 annual outcome survey, Uganda (n = 531 households, interviewed Aug-Oct 2022).
	Uses the same KoboToolbox instrument as 2024 ERAAL (doi:10.25502/1bst-0536/d): areas in acres (x 0.4046863 -> ha), harvests in kg.
	CSV has duplicate column names; columns are indexed by position matching the data dictionary.
	Reshaped to household x crop x season for coffee, common bean, and maize (Jul-Dec 2021 = second, Jan-May 2022 = first).
	Coffee is perennial; one cultivated area covers both seasons (not to be summed across seasons).
	Elevation 0 m (145 households) is a GPS altitude sentinel in highland Uganda and set to NA.
	District mapped to adm1 (Luweero -> Luwero for GADM), sub-county to adm3, parish to adm4.
	Not processed: Practice-specific adoption areas, intra-household decision-maker columns, and summary scores (Crop_ha, SFM, CA, WM, PHM).
	Not processed: Post-harvest handling details, shock food-security perception items, and empty Actual_landsize_using_GPS.
	Not processed: Free-text other soil fertility/cultural practices, shade tree species/counts, and GPS precision.
	Not processed: data_dictionary_eraal-annual-outcome-survey.csv: column dictionary used to index duplicate CSV headers.
	"

	uri <- "doi:10.25502/jwb9-3t24/d"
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

	f1 <- ff[basename(ff) == "eraal-annual-outcome-survey_2022.csv"]
	f2 <- ff[basename(ff) == "data_dictionary_eraal-annual-outcome-survey.csv"]

	# Household-level 2022 annual outcome survey (531 rows, duplicate column names) and column dictionary
	r1 <- read.csv(f1, check.names = FALSE, na.strings = c("", "NA", "N/A"), fileEncoding = "CP1252")
	r2 <- read.csv(f2, check.names = FALSE)

	# Helper to retrieve column from r1 by unique description_abstract in r2
	desc <- r2$description_abstract[nzchar(r2$Column)]
	col_of <- function(name) {
		i <- which(desc == name)
		if (length(i) != 1) stop("Expected 1 match for ", name, ", got ", length(i))
		r1[[i]]
	}

	# Household-level table; land areas converted from acres to ha (ERAAL questionnaire)
	ha <- 0.4046863
	po <- tolower(trimws(as.character(col_of("PO_name_group_cooperative_name"))))
	inc_on1 <- as.numeric(col_of("What_was_your_on_farm_income_from_seasons_July_December_2021"))
	inc_on2 <- as.numeric(col_of("What_was_your_on_farm_income_from_seasons_January_to_May_2022"))
	inc_off1 <- as.numeric(col_of("What_was_your_off_farm_income_from_seasons_July_December_2021"))
	inc_off2 <- as.numeric(col_of("What_was_your_off_farm_income_from_seasons_January_to_May_2022"))
	inc <- rowSums(cbind(inc_on1, inc_on2, inc_off1, inc_off2), na.rm = TRUE)
	inc[is.na(inc_on1) & is.na(inc_on2) & is.na(inc_off1) & is.na(inc_off2)] <- NA_real_

	# Household 12-month crop-related shocks mapped to terminag stress vocabulary
	sh_rain_hi <- col_of("Did_you_experience_any_of_these_16_shocks_during_the_past_12_months_Too_much_rain")
	sh_rain_lo <- col_of("Did_you_experience_any_of_these_16_shocks_during_the_past_12_months_Too_little_rain")
	sh_dis <- col_of("Did_you_experience_any_of_these_16_shocks_during_the_past_12_months_Disease_affecting_crops")
	sh_pest <- col_of("Did_you_experience_any_of_these_16_shocks_during_the_past_12_months_Pests_affecting_crops")
	sh_theft <- col_of("Did_you_experience_any_of_these_16_shocks_during_the_past_12_months_Theft_of_crops")
	stress <- apply(cbind(
		ifelse(!is.na(sh_rain_hi) & sh_rain_hi == 1, "excess water", NA_character_),
		ifelse(!is.na(sh_rain_lo) & sh_rain_lo == 1, "drought", NA_character_),
		ifelse(!is.na(sh_dis) & sh_dis == 1, "disease", NA_character_),
		ifelse(!is.na(sh_pest) & sh_pest == 1, "pests", NA_character_),
		ifelse(!is.na(sh_theft) & sh_theft == 1, "theft", NA_character_)
	), 1, function(z) {
		z <- z[!is.na(z)]
		if (length(z) == 0) NA_character_ else paste(z, collapse = "; ")
	})

	head_yn <- col_of("Are_you_the_head_of_the_household")
	d_hh <- data.frame(
		hhid = as.character(r1$ID),
		interview_date = substr(as.character(col_of("Date_of_interview")), 1, 10),
		survey_year = 2022L,
		country = "Uganda",
		adm1 = carobiner::fix_name(trimws(r1$District), "title"),
		adm3 = carobiner::fix_name(trimws(r1$Subcounty), "title"),
		adm4 = carobiner::fix_name(trimws(r1$Parish), "title"),
		location = carobiner::fix_name(trimws(r1$Village), "title"),
		latitude = as.numeric(r1$GPS_latitude),
		longitude = as.numeric(r1$GPS_longitude),
		elevation = as.numeric(r1$GPS_altitude),
		geo_from_source = TRUE,
		geo_uncertainty = as.numeric(r1$GPS_precision),
		geo_source = "GPS",
		sex = tolower(trimws(col_of("Beneficiary_sex"))),
		age = as.numeric(col_of("Beneficiary_age")),
		civil_status = tolower(trimws(col_of("Beneficiary_Marital_status"))),
		education_years = as.numeric(col_of("Number_of_years_spent_in_formal_education_of_the_respondent")),
		is_head = ifelse(head_yn == "Yes", TRUE, ifelse(head_yn == "No", FALSE, NA)),
		cooperative_member = ifelse(is.na(po), NA, !(po %in% c("none", "no", "nil"))),
		farmland_owned = as.numeric(col_of("Total_land_owned")) * ha,
		farmland_rentedin = as.numeric(col_of("Total_land_leased_in")) * ha,
		farmland_rentedout = as.numeric(col_of("Total_land_leased_out")) * ha,
		cropland = as.numeric(col_of("Total_land_cultivated")) * ha,
		hh_income = inc,
		currency = "UGX",
		stress = stress
	)
	d_hh$adm1[d_hh$adm1 == "Luweero"] <- "Luwero"
	# Altitude 0 m is a missing-GPS-elevation sentinel in highland Uganda
	d_hh$elevation[!is.na(d_hh$elevation) & d_hh$elevation == 0] <- NA_real_

	# Helper to build one crop x season table (6 uniform crop-season blocks)
	make_crop <- function(crop, season, pdate, ypart, area_ac, harv_kg, imp_yn, var_txt,
		bio_yn, bio_txt, mech_yn, herb_yn, om_yn, fert_yn, line_yn,
		irr_bottle, irr_drip, irr_sprink) {
		area_ac <- as.numeric(area_ac)
		harv_kg <- as.numeric(harv_kg)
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
			hhid = as.character(r1$ID[keep]),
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

	na_col <- rep(NA_character_, nrow(r1))
	c_area <- col_of("Area_cultivated_with_coffee")
	c_imp <- col_of("Do_you_have_any_improved_coffee_varieties_on_your_farm")
	c_var <- col_of("Which_improved_coffee_varieties_do_you_grow_on_your_farm")
	c_bio <- col_of("Did_you_apply_pesticides_fungicides_in_coffee")
	c_biot <- col_of("Specify_other_pesticides_fungicidesapplied_in_coffee")
	c_mech <- col_of("Did_you_apply_mechanical_weeding_in_coffee")
	c_herb <- col_of("Did_you_apply_chemical_weed_control_herbicide_application_in_coffee")
	c_om <- col_of("Did_you_apply_manure_in_coffee")
	c_fert <- col_of("Did_you_apply_inorganic_fertilizers_in_coffee")
	c_ib <- col_of("Did_you_apply_bottle_irrigation_in_coffee")
	c_id <- col_of("Did_you_apply_drip_irrigation_in_coffee")
	c_is <- col_of("Did_you_apply_sprinkler_irrigation_in_coffee")

	d1 <- make_crop("coffee", "second", "2021", "seed", c_area,
		col_of("What_was_your_coffee_yield_from_the_season_of_July_to_December_2021"),
		c_imp, c_var, c_bio, c_biot, c_mech, c_herb, c_om, c_fert, na_col, c_ib, c_id, c_is)
	d2 <- make_crop("coffee", "first", "2022", "seed", c_area,
		col_of("What_was_your_coffee_yield_from_the_season_of_Janaury_to_May_2022"),
		c_imp, c_var, c_bio, c_biot, c_mech, c_herb, c_om, c_fert, na_col, c_ib, c_id, c_is)
	d3 <- make_crop("common bean", "second", "2021", "seed",
		col_of("What_area_of_land_that_was_cultivated_with_beans_from_the_season_of_July_to_December_2021"),
		col_of("What_was_your_bean_yield_from_the_season_of_July_to_December_2021"),
		col_of("Did_you_plant_improved_bean_varieties_on_your_farm_in_the_season_of_July_to_December_2021"),
		col_of("Which_improved_bean_varieties_did_you_grow_on_your_farm_in_the_season_of_July_to_December_2021"),
		col_of("Did_you_apply_pesticides_fungicides_in_beans_in_the_season_of_July_to_Decemebr_2021"),
		col_of("Which_pesticides_fungicides_did_you_apply_in_beans_in_the_season_ofJuly_to_Decemebr_2021"),
		col_of("Did_you_apply_mechanical_weeding_in_beans_of_in_the_season_of_July_to_December_2021"),
		col_of("Did_you_apply_herbicides_in_beans_in_the_season_of_July_to_December_2021"),
		col_of("Did_you_apply_manure_in_beans_in_the_season_of_July_to_Decemeber_2021"),
		col_of("Did_you_apply_inorganic_fertilizers_in_beans_in_the_season_of_July_to_December_2021"),
		col_of("Did_you_practice_line_planting_to_maintain_the_recommended_beans_densities_in_the_season_of_July_to_December_2021"),
		na_col, na_col, na_col)
	d4 <- make_crop("common bean", "first", "2022", "seed",
		col_of("What_area_of_land_that_was_cultivated_with_beans_from_the_season_of_January_to_May_2022"),
		col_of("What_was_your_bean_yield_from_the_season_of_January_to_May_2022"),
		col_of("Did_you_plant_improved_bean_varieties_on_your_farm_in_the_season_of_January_to_May_2022"),
		col_of("Which_improved_bean_varieties_did_you_grow_on_your_farm_in_the_season_of_January_to_May_2022"),
		col_of("Did_you_apply_pesticides_fungicides_in_beans_in_the_season_of_January_to_May_2022"),
		col_of("Which_pesticides_fungicides_did_you_apply_in_beans_in_the_season_of_January_to_May_2022"),
		col_of("Did_you_apply_mechanical_weeding_in_beans_in_the_season_of_January_to_May_of_2022"),
		col_of("Did_you_apply_herbicides_in_beans_in_the_season_of_January_to_May_2022"),
		col_of("Did_you_apply_manure_in_beans_in_the_season_of_January_to_May_2022"),
		col_of("Did_you_apply_inorganic_fertilizers_in_beans_in_the_season_of_January_to_May_2022"),
		col_of("Did_you_practice_line_planting_to_maintain_the_recommended_beans_densities_in_the_season_of_January_to_July_2022"),
		na_col, na_col, na_col)
	d5 <- make_crop("maize", "second", "2021", "grain",
		col_of("What_area_of_land_that_was_cultivated_with_maize_from_the_season_of_July_to_December_2021"),
		col_of("What_was_your_maize_yield_from_the_season_of_July_to_December_2021"),
		col_of("Did_did_you_plant_improved_maize_varieties_on_your_farm_from_the_season_of_July_to_December_2021"),
		col_of("Which_improved_maize_varieties_Did_you_grow_on_your_farm_from_the_season_of_July_to_December_2021"),
		col_of("Did_you_apply_pesticides_fungicides_in_maize_from_the_season_of_July_to_December_2021"),
		col_of("Specify_other_pesticides_fungicides_used_in_maize_from_the_season_of_July_to_December_2021"),
		col_of("Did_you_apply_mechanical_weeding_in_maize_from_the_season_of_July_to_December_2021"),
		col_of("Did_you_apply_herbicides_in_maize_from_the_season_of_July_to_December_2021"),
		col_of("Did_you_apply_manure_in_maize_from_the_season_of_July_to_December_2021"),
		col_of("Did_you_apply_inorganic_fertilizers_in_maize_from_the_season_of_July_to_December_2021"),
		col_of("Did_you_practice_line_planting_to_maintain_the_recommended_densities_in_maize_from_the_season_of_July_to_December_2021"),
		na_col,
		col_of("Did_you_apply_drip_irrigation_in_maize_from_the_season_of_July_to_December_2021"),
		col_of("Did_you_apply_sprinkler_irrigation_in_maize_from_the_season_of_July_to_December_2021"))
	d6 <- make_crop("maize", "first", "2022", "grain",
		col_of("What_area_of_land_that_was_cultivated_with_maize_from_the_season_of_January_to_May_2022"),
		col_of("What_was_your_maize_yield_from_the_season_of_January_to_May_2022"),
		col_of("Did_did_you_plant_improved_maize_varieties_on_your_farm_from_the_season_of_January_to_May2022"),
		col_of("Which_improved_maize_varieties_Did_you_grow_on_your_farm_from_the_season_of_January_to_May2022"),
		col_of("Did_you_apply_pesticides_fungicides_in_maize_from_the_season_of_January_to_May_2022"),
		col_of("Specify_other_pesticides_fungicides_used_in_maize_from_the_season_of_January_to_May_2022"),
		col_of("Did_you_apply_mechanical_weeding_in_maize_from_the_season_of_January_to_May_2022"),
		col_of("Did_you_apply_herbicides_in_maize_from_the_season_of_January_to_May_2022"),
		col_of("Did_you_apply_manure_in_maize_from_the_season_of_January_to_May_2022"),
		col_of("Did_you_apply_inorganic_fertilizers_in_maize_from_the_season_of_January_to_May_2022"),
		col_of("Did_you_practice_line_planting_to_maintain_the_recommended_densities_in_maize_from_the_season_of_January_to_May_2022"),
		na_col,
		col_of("Did_you_apply_drip_irrigation_in_maize_from_the_season_of_January_to_May_2022"),
		col_of("Did_you_apply_sprinkler_irrigation_in_maize_from_the_season_of_January_to_May_2022"))

	d_crop <- rbind(d1, d2, d3, d4, d5, d6)
	d <- merge(d_hh, d_crop, by = "hhid", all = FALSE)
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$trial_id <- as.character(seq_len(nrow(d)))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
