# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
   
" In the Sahel, crop production is dominated by pearl millet [Pennisetum glaucum (L.) R. Br.] cropping systems including intercropping with cowpea [Vigna unguiculata (L.) Walp]. The research objectives were to determine pearl millet sole crop (PMSC) and intercrop nutrient response functions, profit opportunities from fertilizer use, and a means of relating intercrop to PMSC response. Pearl millet–cowpea trials were conducted in Niger and Mali. The treatment structure was an incomplete factorial with five, four, and four levels of P, N, and K, respectively. Response functions were determined for intercropping with cowpea yield converted to a pearl millet grain yield equivalent for ratios of cowpea to pearl millet grain value (CpPm) ranging from 1 to 5 kg kg–1. Response functions were also determined in consideration of fodder value. A method of adjusting PMSC response coefficients with CpPm as the independent variable was developed for determination of intercrop response functions. Yields and responses to nutrients were low but adequate for profitable N and P use. Value of intercrop production ranged from 50 to 125% more compared with PMSC for CpPm of 2 and 4, and the respective response to 10 kg ha–1 P was 28 and 135% more with intercrop. Consideration of fodder added 23% to the yield value. Application of N and P for intercrop compared with PMSC production has much more profit potential. The ability to apply PMSC functions in determination of pearl millet–cowpea responses to applied nutrients offers a means to improve fertilizer use for the intercrop. "

issues <- "
	Location Sark (NigerOFT) has no known coordinates (latitude and longitude are NA).
	Diagnostic treatments (Trt 16 in Niger, Trt 17 in Mali and Burkina Faso) received Mg-S-Zn-B in addition to NPK, but exact Mg/S/Zn/B rates are not in the workbook; verify from doi:10.2134/agronj2017.03.0139.
"

notes <- "
	Per Readme sheet: NigerOST Trt 1-16 (intercrop, 2.5 t/ha manure), 17-21 (sole, 2.5 t/ha manure), 22-26 (intercrop, 0 manure); NigerOFT Trt 1-16 (intercrop, 2.5 t/ha manure), 17-18 (sole, 2.5 t/ha manure), 19-22 (intercrop, 0 manure; cowpea yield not recorded); Mali Trt 1-17 (sole, 0 manure), 18-22 (intercrop, 0 manure); BurkinaFasoDori all sole pearl millet with 0 or 5 t/ha manure.
	Soil properties from publication (doi:10.2134/agronj2017.03.0139): SOC converted from g/kg to % (/10), total N from g/kg to mg/kg (*1000, soil_N_total), Mehlich P mapped to soil_P (var_meta method = Mehlich), and Ca/Mg (cmol/kg) mapped to soil_Ca_exch and soil_Mg_exch.
	Coordinates assigned from publication/geocoding (geo_from_source = FALSE).
	Not processed: PMPlCount, CPPlCou (plant counts per plot without plot area), yield_moisture, irrigated.
"

	uri <- "doi:10.5061/dryad.4t0v127"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=NA,
		data_organization = "INRAN;IER;UNL",
		publication = "doi:10.2134/agronj2017.03.0139",
		project = NA,
		data_type = "compilation",
		response_vars = "yield;fwy_total",
		treatment_vars = "intercrops;N_fertilizer;P_fertilizer;K_fertilizer;OM_amount",
		carob_contributor = "Cedric Ngakou",
		carob_effort = NA,
		carob_date = "2024-08-31"
	)

	f <- ff[basename(ff) == "W Africa Pearl Millet data set.xlsx"]

	d <- lapply(c("NigerOST", "NigerOFT", "Mali", "BurkinaFasoDori"), \(i) {
		r <- carobiner::read.excel(f, sheet = i)

		names(r) <- gsub("Year", "Y", names(r))
		names(r) <- gsub("PMGrYld", "PMGrYd", names(r))
		names(r) <- gsub("Soil", "Site", names(r))
		if (is.null(r$CPGrYd)) r$CPGrYd <- NA_real_
		if (is.null(r$PMFoYd)) r$PMFoYd <- NA_real_
		if (is.null(r$CPFoYd)) r$CPFoYd <- NA_real_
		if (is.null(r$Site)) r$Site <- NA_character_

		# Intercropping and manure rates by sheet and treatment number (from Readme)
		if (i == "NigerOST") {
			is_ic <- !(r$Trt %in% 17:21)
			om <- ifelse(r$Trt %in% 22:26, 0, 2500)
			diag_trt <- r$Trt == 16
		} else if (i == "NigerOFT") {
			is_ic <- !(r$Trt %in% 17:18)
			om <- ifelse(r$Trt %in% 19:22, 0, 2500)
			diag_trt <- r$Trt == 16
		} else if (i == "Mali") {
			is_ic <- r$Trt %in% 18:22
			om <- rep(0, nrow(r))
			diag_trt <- r$Trt == 17
		} else {
			is_ic <- rep(FALSE, nrow(r))
			om <- r$`Manure rate, Mg ha-1` * 1000
			diag_trt <- r$Trt == 17
		}

		trt_str <- paste0("N", r$Nrate, "P", r$Prate, "K", r$Krate,
			ifelse(diag_trt, "+MgSZnB", ""),
			ifelse(!is.na(om) & om > 0, paste0("+OM", om), ""),
			ifelse(is_ic, "_IC", "_SC"))

		### pearl millet
		d1 <- data.frame(
			location = r$Site,
			planting_date = as.character(r$Y),
			rep = as.integer(r$Rep),
			treatment = trt_str,
			N_fertilizer = r$Nrate,
			P_fertilizer = r$Prate,
			K_fertilizer = r$Krate,
			OM_used = om > 0,
			OM_amount = om,
			OM_type = ifelse(!is.na(om) & om > 0, "farmyard manure", NA_character_),
			yield = r$PMGrYd * 1000,
			fwy_total = r$PMFoYd * 1000,
			crop = "pearl millet",
			intercrops = ifelse(is_ic, "cowpea", "none"),
			trial_id = i,
			on_farm = grepl("OFT|Burkina", i)
		)

		## cowpea component (only where cowpea yields/fodder were measured)
		has_cp <- !is.na(r$CPGrYd) | !is.na(r$CPFoYd)
		if (any(has_cp)) {
			d2 <- data.frame(
				location = r$Site[has_cp],
				planting_date = as.character(r$Y[has_cp]),
				rep = as.integer(r$Rep[has_cp]),
				treatment = trt_str[has_cp],
				N_fertilizer = r$Nrate[has_cp],
				P_fertilizer = r$Prate[has_cp],
				K_fertilizer = r$Krate[has_cp],
				OM_used = om[has_cp] > 0,
				OM_amount = om[has_cp],
				OM_type = ifelse(!is.na(om[has_cp]) & om[has_cp] > 0, "farmyard manure", NA_character_),
				yield = r$CPGrYd[has_cp] * 1000,
				fwy_total = r$CPFoYd[has_cp] * 1000,
				crop = "cowpea",
				intercrops = "pearl millet",
				trial_id = i,
				on_farm = grepl("OFT|Burkina", i)
			)
			carobiner::bindr(d1, d2)
		} else {
			d1
		}
	})

	d <- do.call(rbind, d)

	d$country <- ifelse(grepl("Mali", d$trial_id), "Mali",
		ifelse(grepl("Burkina", d$trial_id), "Burkina Faso", "Niger"))

	d$trial_id <- paste0(d$trial_id, "_", d$location)
	d$location[d$country == "Burkina Faso"] <- "Dori"
	d$location[d$country == "Mali"] <- "Segou-Cinzana"

	### Longitude, latitude, and soil properties from publication (doi:10.2134/agronj2017.03.0139)
	geo <- data.frame(
		location = c("Bengou", "Konni", "Magaria", "Maradi", "Kagara", "Mir", "Sark", "Dori", "Segou-Cinzana"),
		latitude = c(11.9905, 13.7916, 13.00094, 13.5012, 13.3748, 14.0809, NA, 14.0327651, 13.2500014),
		longitude = c(3.5932, 5.24779, 8.90867, 7.1025, 7.00994, 12.00276, NA, -0.0348286, -5.9670277),
		soil_pH = c(5.69, 5.81, 5.75, 5.84, rep(NA, 4), 5.26),
		soil_SOC = c(2.97, 1.54, 1.08, 1.22, rep(NA, 4), 5.04) / 10, # g/kg -> %
		soil_N_total = c(0.175, 0.065, 0.45, 0.05, rep(NA, 4), 0.38) * 1000, # g/kg -> mg/kg
		soil_P = c(57.8, 22.45, 11.3, 13.1, rep(NA, 4), 4.6655),
		soil_K = c(69.45, 56.10, 37.05, 42.50, rep(NA, 4), 70.35),
		soil_Ca_exch = c(2.515, 1.380, 1.000, 1.160, rep(NA, 4), 2.655),
		soil_Mg_exch = c(0.750, 0.475, 0.350, 0.405, rep(NA, 4), 1.085),
		soil_sand = c(609.0, 836.0, 876.0, 872.0, rep(NA, 4), 395.5) * 0.1,
		soil_silt = c(58.55, 64.50, 51.00, 66.50, rep(NA, 4), 136.00) * 0.1,
		soil_clay = c(138.7, 99.0, 70.0, 61.0, rep(NA, 4), 467.5) * 0.1
	)

	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)

	d$is_survey <- FALSE
	d$inoculated <- FALSE
	d$geo_from_source <- FALSE
	d$yield_part <- ifelse(d$crop == "cowpea", "seed", "grain")

	d <- unique(d)

	soilmeta <- data.frame(variable = "soil_P", method = "Mehlich")

	carobiner::write_files(path, meta, d, var_meta=soilmeta, issues=issues, notes=notes)
}

