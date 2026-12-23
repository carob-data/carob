# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Household Survey Data on Cost Benefit Analysis of Climate-Smart Soil Practices in Western Kenya

This household survey was conducted among 88 respondents by CIAT in three counties of western Kenya (Bungoma, Kakamega, and Siaya) in 2016. The main aim of the project was to conduct a cost benefit analysis of eight climate-smart soil (CSS) practices, as a step toward understanding whether they were beneficial or not both from a private and social point of view. This knowledge could then be potentially used to enlighten farmers, policy makers and development practitioners about soil protection and rehabilitation practices that are most cost-effective when implemented on farms. Such knowledge also provides a rationale that can be used as a basis for promoting selected CSS practices. Farm practices were considered as 'climate smart' if they could improve the soil-nitrogen cycle, enhance soil fertility, improve crop productivity, improve soil biodiversity, promote soil conservation, increase soil biomass, reduce soil erosion, reduce volatility in crop and livestock production, and reduce water pollution. These practices could, in turn, boost food production, income, and households' ability to adapt to climate change. Variables collected include: 1) general information about each site, 2) household age, gender, education level, and farming experience, 3) farm activities (without intervention), 4) implemented CSS practices such as the use of improved seeds, agroforestry, inorganic fertilisers, liming, and organic manure socio economic characteristics, and farm output, 5) crop and livestock yields, prices for farm inputs and outputs, the cost of implementing farm activities (both before and after intervention), 7) household financial information and, 8) environmental effects. Identifying variables such household head information, contact details and geographical locations of the households have not been provided in the data but they can be availed upon request.
"

issues <- "
	Multi-year yields (Table 2_3) and CSS input modules (Tables 6, 7, 9_1) lack plot IDs and crop keys and are joined at household level, creating approximate per-ha rates.
	Some plots have very small areas paired with large harvests, producing extreme per-ha yields; kept as reported.
	Local units without documented kg weights (other than Gorogoro 2 kg, Debe 20 kg, and 25/50/90 kg bags) are left NA.
"

notes <- "
	County centroid coordinates (Kakamega, Bungoma, Siaya) were assigned externally because household locations are redacted (geo_from_source = FALSE).
	Arrow root is mapped to taro (Colocasia esculenta, Kenyan arrowroot); Both Seasons is mapped to 'long rains; short rains'.
	P_fertilizer is omitted because phosphate fertilizer grade (% P2O5) is not specified in Table 9_1.
	Not processed: 02.04-02.05 (Table 4-5), 02.08-02.09 (Table 8), 02.11-02.17 (Tables 9_2-12 and Q26-32 socio-economic/financial/perception modules).
"

	uri <- "doi:10.7910/DVN/K6JQXC"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=8,
		data_organization = "CIAT",
		publication = NA,
		project = NA,
		carob_date = "2026-03-13",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 70
	)

	f18 <- ff[basename(ff) == "02.01 Question 1_8.dta"]
	f19 <- ff[basename(ff) == "02.02 Question 9 _Table 1.dta"]
	f20 <- ff[basename(ff) == "02.03 Question 10_11 _Table 2_3.dta"]
	f23 <- ff[basename(ff) == "02.06 Question 15 Table 6.dta"]
	f24 <- ff[basename(ff) == "02.07 Question 15_17 Table 71_72.dta"]
	f27 <- ff[basename(ff) == "02.10 Question 20 Table 9_1.dta"]

	r18 <- carobiner::read.dta(f18)
	r19 <- carobiner::read.dta(f19)
	r20 <- carobiner::read.dta(f20)
	r23 <- carobiner::read.dta(f23)
	r24 <- carobiner::read.dta(f24)
	r27 <- carobiner::read.dta(f27)

	# Helper to convert standard Kenyan weight units to kg per unit
	u_wt <- function(u) {
		u <- as.character(u)
		ifelse(grepl("Gorogoro", u), 2,
		ifelse(grepl("Grams", u), 0.001,
		ifelse(grepl("Dbe of 20|Debe", u), 20,
		ifelse(grepl("Bag of 90", u), 90,
		ifelse(grepl("Bag of 50", u), 50,
		ifelse(grepl("Bag of 25", u), 25,
		ifelse(grepl("Kg|Kilogram", u, ignore.case = TRUE), 1, NA_real_)))))))
	}
	clean_num <- function(x) {
		v <- as.numeric(x)
		v[!is.na(v) & (v %in% c(-99, -88) | v < 0)] <- NA_real_
		v
	}
	mean_na <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
	first_na <- function(x) { x <- x[!is.na(x) & nzchar(trimws(x))]; if (length(x) == 0) NA_character_ else x[1] }

	# Household demographics and total farm size (02.01 Question 1_8.dta)
	ac_to_ha <- 0.404686
	d1 <- data.frame(
		hhid = as.character(r18$unique_hhqid),
		adm1 = trimws(as.character(r18$county)),
		education = tolower(trimws(as.character(r18$q3_2))),
		sex = tolower(trimws(as.character(r18$q3_3))),
		farmland_owned = clean_num(r18$q_8owned) * ac_to_ha,
		farmland = clean_num(r18$q_8total) * ac_to_ha
	)
	d1 <- d1[!duplicated(d1$hhid), ]

	# Plot characteristics (02.02 Question 9 _Table 1.dta)
	slp <- tolower(trimws(as.character(r19$q9_slope)))
	slp[slp %in% c("", "-88", "-99")] <- NA_character_
	scol <- tolower(trimws(as.character(r19$q9_soil_type)))
	scol[scol %in% c("", "-88", "-99", "others")] <- NA_character_
	ssn <- carobiner::replace_values(trimws(as.character(r19$q9_ssn_utilization)),
		c("Short rain (season 2)", "Long rain (season 1)", "Both Seasons", "-88"),
		c("short rains", "long rains", "long rains; short rains", NA_character_),
		must_have = FALSE
	)
	crp <- tolower(trimws(as.character(r19$q9_crops_ssn_1)))
	crp[crp %in% c("", "-88", "-99")] <- NA_character_
	crp <- carobiner::replace_values(crp,
		c("beans", "traditional vegetables", "other vegetable", "butternut", "soya bean",
		  "tomatoes", "plantain (cooking banana)", "eucalyptus", "other", "other tree",
		  "other cereal", "other fruit", "other fodder crop", "arrow root", "sugar cane",
		  "cow pea", "sweet potato", "kales", "green gram (moong bean)"),
		c("common bean", "vegetable", "vegetable", "winter squash", "soybean",
		  "tomato", "plantain", "eucalyptus", "unknown", "unknown",
		  "cereal", "fruit", "forage crop", "taro", "sugarcane",
		  "cowpea", "sweetpotato", "kale", "mung bean"),
		must_have = FALSE
	)

	d2 <- data.frame(
		hhid = as.character(r19$unique_hhqid),
		plot_id = as.character(r19$q9_plot_number),
		field_size = clean_num(r19$q9_area) * ac_to_ha,
		land_form = slp,
		soil_color = scol,
		season = ssn,
		crop = crp
	)
	d2 <- d2[!is.na(d2$field_size) & d2$field_size > 0 & !is.na(d2$crop), ]

	# Multi-year harvest and unit prices (02.03 Question 10_11 _Table 2_3.dta; fix year 4 unit column q10_unit_y4)
	mk_yr <- function(yr_col, yld_col, unit_col, pr_col) {
		w <- u_wt(r20[[unit_col]])
		q <- clean_num(r20[[yld_col]])
		p <- clean_num(r20[[pr_col]])
		yr <- trimws(as.character(r20[[yr_col]]))
		yr[yr %in% c("", "-88", "-99")] <- NA_character_
		data.frame(
			hhid = as.character(r20$unique_hhqid),
			planting_date = yr,
			harv_kg = ifelse(!is.na(q) & !is.na(w), q * w, NA_real_),
			crop_price = ifelse(!is.na(p) & !is.na(w) & w > 0, p / w, NA_real_)
		)
	}
	d3_all <- rbind(
		mk_yr("q10_yr1", "q10_yield_y1", "q10_unit_yr1", "q10_pric_yr1"),
		mk_yr("q10_yr2", "q10_yield_y2", "q10_unit_a_y2", "q10_price_y2"),
		mk_yr("q10_yr3", "q10_yield_yr3", "q10_unit_yr3", "q10_price_y3"),
		mk_yr("q10_yr4", "q10_yield_y4", "q10_unit_y4", "q10_price_y4"),
		mk_yr("q10_yr5", "q10_yield_yr5", "q10_unit_yr5", "q10_price_yr5")
	)
	d3_all <- d3_all[!is.na(d3_all$planting_date) & (!is.na(d3_all$harv_kg) | !is.na(d3_all$crop_price)), ]
	d3 <- aggregate(cbind(harv_kg, crop_price) ~ hhid + planting_date, data = d3_all, FUN = mean_na, na.action = na.pass)

	# Herbicide and mulch adoption (02.06 Question 15 Table 6.dta)
	r23_h <- data.frame(
		hhid = as.character(r23$unique_hhqid),
		herbicide_used = !is.na(clean_num(r23$q15_herb_bau)) & clean_num(r23$q15_herb_bau) > 0,
		herbicide_price = clean_num(r23$q15_price_adop),
		mulch_flag = grepl("Yes", as.character(r23$q15_mulch_adopt), ignore.case = TRUE)
	)
	d4 <- merge(
		aggregate(cbind(herbicide_used, mulch_flag) ~ hhid, data = r23_h, FUN = any),
		aggregate(herbicide_price ~ hhid, data = r23_h, FUN = mean_na, na.action = na.pass),
		by = "hhid", all = TRUE
	)
	d4$mulch_type <- ifelse(d4$mulch_flag, "unknown", "none")
	d4$mulch_flag <- NULL

	# Seed adoption (02.07 Question 15_17 Table 71_72.dta)
	sw <- u_wt(r24$q16_adopt_unit_of_seed)
	sq <- clean_num(r24$q16_adopt_how_much_seed)
	sp <- clean_num(r24$q16_adopt_price_per_unit)
	r24_h <- data.frame(
		hhid = as.character(r24$unique_hhqid),
		variety_type = tolower(trimws(as.character(r24$q16_adopt_type_of_seed))),
		seed_source = tolower(trimws(as.character(r24$q16_on_adoption_origin))),
		seed_kg = ifelse(!is.na(sq) & !is.na(sw), sq * sw, NA_real_),
		seed_price = ifelse(!is.na(sp) & !is.na(sw) & sw > 0, sp / sw, NA_real_)
	)
	r24_h$variety_type[r24_h$variety_type %in% c("", "-88", "-99")] <- NA_character_
	r24_h$seed_source[r24_h$seed_source %in% c("", "-88", "-99")] <- NA_character_
	d5 <- merge(
		aggregate(cbind(seed_kg, seed_price) ~ hhid, data = r24_h, FUN = mean_na, na.action = na.pass),
		aggregate(cbind(variety_type, seed_source) ~ hhid, data = r24_h, FUN = first_na, na.action = na.pass),
		by = "hhid", all = TRUE
	)

	# Fertilizer and organic manure adoption (02.10 Question 20 Table 9_1.dta)
	u_kg <- clean_num(r27$q9_1_adqtty_urea_9_1)
	p_kg <- clean_num(r27$q9_1_adqtty_phosphate9_1)
	o_kg <- clean_num(r27$q9_1_adqtty_other_fert9_1)
	f_mat <- cbind(u_kg, p_kg, o_kg)
	f_kg <- ifelse(rowSums(!is.na(f_mat)) == 0, NA_real_, rowSums(f_mat, na.rm = TRUE))
	fp_u <- clean_num(r27$q9_1_adprice_per_uniu9_1)
	fp_p <- clean_num(r27$q9_1_adper_unit_phosphate9_1)
	fp_mean <- ifelse(is.na(fp_u) & is.na(fp_p), NA_real_, rowMeans(cbind(fp_u, fp_p), na.rm = TRUE))
	om_kg <- clean_num(r27$q9_1_adqtty_organic_9_1)
	om_pr <- clean_num(r27$q9_1_adprice_organic9_1)

	r27_h <- data.frame(
		hhid = as.character(r27$unique_hhqid),
		fert_kg = f_kg,
		n_kg = u_kg * 0.46,
		fertilizer_price = fp_mean,
		om_kg = om_kg,
		OM_used = !is.na(om_kg) & om_kg > 0,
		OM_price = om_pr
	)
	d6 <- merge(
		aggregate(cbind(fert_kg, n_kg, fertilizer_price, om_kg, OM_price) ~ hhid, data = r27_h, FUN = mean_na, na.action = na.pass),
		aggregate(OM_used ~ hhid, data = r27_h, FUN = any),
		by = "hhid", all = TRUE
	)

	# Assemble final table
	d <- merge(d2, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d3, by = "hhid", all.x = TRUE)
	d <- merge(d, d4, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = "hhid", all.x = TRUE)

	ok_a <- !is.na(d$field_size) & d$field_size > 0
	d$yield <- ifelse(ok_a & !is.na(d$harv_kg), d$harv_kg / d$field_size, NA_real_)
	d$seed_rate <- ifelse(ok_a & !is.na(d$seed_kg), d$seed_kg / d$field_size, NA_real_)
	d$fertilizer_amount <- ifelse(ok_a & !is.na(d$fert_kg), d$fert_kg / d$field_size, NA_real_)
	d$N_fertilizer <- ifelse(ok_a & !is.na(d$n_kg), d$n_kg / d$field_size, NA_real_)
	d$OM_amount <- ifelse(ok_a & !is.na(d$om_kg), d$om_kg / d$field_size, NA_real_)
	d$harv_kg <- d$seed_kg <- d$fert_kg <- d$n_kg <- d$om_kg <- NULL

	# County centroids (geo_from_source = FALSE)
	geo <- data.frame(
		adm1 = c("Kakamega", "Bungoma", "Siaya"),
		longitude = c(34.7514, 34.5590, 34.2869),
		latitude = c(0.2826, 0.5842, 0.0629)
	)
	d <- merge(d, geo, by = "adm1", all.x = TRUE)

	# Assign yield_part by crop
	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "sorghum", "millet", "cereal")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "cowpea", "soybean", "groundnut", "mung bean", "sunflower", "coffee")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
	d$yield_part[d$crop == "taro"] <- "tubers"
	d$yield_part[d$crop %in% c("banana", "plantain", "tomato", "winter squash", "avocado", "papaya", "mango", "melon", "fruit")] <- "fruit"
	d$yield_part[d$crop %in% c("kale", "cabbage", "vegetable", "tea")] <- "leaves"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop %in% c("napier grass", "rhodes grass", "guatemala grass", "lucerne", "sesbania", "calliandra", "forage crop")] <- "aboveground biomass"
	d$yield_part[d$crop == "eucalyptus"] <- "wood"
	d$yield_part[is.na(d$yield_part)] <- "none"

	d$country <- "Kenya"
	d$currency <- "KES"
	d$survey_year <- 2016L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$yield_isfresh <- ifelse(!is.na(d$yield), TRUE, NA)
	d$trial_id <- paste(d$hhid, d$plot_id, ifelse(is.na(d$planting_date), "na", d$planting_date), sep = "_")
	d <- unique(d)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
