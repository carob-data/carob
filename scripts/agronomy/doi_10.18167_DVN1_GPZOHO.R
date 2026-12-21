# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Data of a long-term experiment on mineral and organic fertilization and crop productivity of a three-years cotton based rotation in N'Tarla - Mali

Dataset of agronomic and climate variables over the 1965-1990 period of experiment in N'Tarla, Mali. Cotton/Soghum/Groundnut rotation. 4 treatments were compared: control without fertilization, mineral fertilization, organic fertilization and combination of both. Agronomic variables : yield of cotton, sorghum and groundnut; C,N,K, P soil content, pH; description of organic manure - nutrients content and moisture. Climate variables :  rainfall, temperature, wind, radiation.
"

issues <- "
	ITK_ferti ends in 1989; N/P/K/Ca/Mg/OM are NA for the 80 yield rows in 1990-1991.
	Climat vent (range 1-611, likely km/day) omitted because source metadata states unit is uncertain.
"

notes <- "
	DataNTarla_1965_90_dataversev1.xlsx duplicates all standalone *_LTE_NTarla.xlsx files.
	Soil properties averaged across 00-20 and 20-40 cm to match 00-40 cm profiles and joined by year, treatment, and serie.
	Zero sentinels in unmeasured soil year-serie blocks (P_TOT, P_0_D, AL, MN, H) recoded to NA; soil_P is Olsen-Dabin.
	Cotton had 2-3 harvest pickings per year in OpeCulturales; harvest_date uses the final picking date.
	Climat Rg (MJ/m2) converted to srad (kJ/m2); -999 and negative Rg recoded to NA.
	Missing: yield_moisture (not reported).
	Not processed: DataFumier (9 periodic manure composition samples, 1971-1992), Climat vent (uncertain unit), OpeCulturales Ressemis (re-sowing dates).
"

	uri <- "doi:10.18167/DVN1/GPZOHO"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIRAD; IER",
		publication = "doi:10.1016/j.fcr.2015.02.013",
		project = NA,
		carob_effort = NA,
		carob_date = "2025-10-07",
		design = NA,
		data_type = "experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;OM_amount",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "DataNTarla_1965_90_dataversev1.xlsx"]

	r1 <- carobiner::read.excel(f, sheet="ITK_ferti")
	r2 <- carobiner::read.excel(f, sheet="OpeCulturales")
	r3 <- carobiner::read.excel(f, sheet="Climat")
	r4 <- carobiner::read.excel(f, sheet="AnalysesSol_granulo")
	r5 <- carobiner::read.excel(f, sheet="AnalysesSol_chimie")
	r6 <- carobiner::read.excel(f, sheet="Rendements_Culture")

	#### process fertilizer (1965-1989)
	d1 <- data.frame(
		location = r1$Essai,
		treatment = r1$Traitement,
		crop = tolower(r1$Culture),
		year = as.character(r1$Annee),
		N_fertilizer = as.numeric(r1$N),
		P_fertilizer = as.numeric(r1$P),
		K_fertilizer = as.numeric(r1$K),
		Ca_fertilizer = as.numeric(r1$Ca),
		Mg_fertilizer = as.numeric(r1$Mg),
		OM_amount = as.numeric(r1$Fumier) * 1000
	)

	#### process dates (Semis = primary sowing; final Recolte = harvest)
	# NumSerie is only recorded when sorghum appears in two series; NA applies to all series of that crop-year
	r2_ser <- r2$NumSerie
	r2_ser[r2_ser == "NA"] <- NA
	d2_all <- data.frame(
		location = r2$Essai,
		year = paste0("19", r2$Année),
		crop = tolower(r2$Culture),
		serie = as.numeric(r2_ser),
		op = r2$Operation,
		date = as.character(as.Date(r2$Date))
	)
	dp <- d2_all[d2_all$op == "Semis", c("location", "year", "crop", "serie", "date")]
	names(dp)[5] <- "planting_date"
	dh <- d2_all[d2_all$op == "Recolte", c("location", "year", "crop", "serie", "date")]

	dp_ser <- dp[!is.na(dp$serie), ]
	dp_all <- dp[is.na(dp$serie), c("location", "year", "crop", "planting_date")]
	# cotton has multiple pickings per year; keep the final picking date
	dh_ser <- aggregate(date ~ location + year + crop + serie, data = dh[!is.na(dh$serie), ], FUN = max)
	names(dh_ser)[5] <- "harvest_date"
	dh_all <- aggregate(date ~ location + year + crop, data = dh[is.na(dh$serie), ], FUN = max)
	names(dh_all)[4] <- "harvest_date"

	#### process weather data
	d3 <- data.frame(
		date = as.character(as.Date(r3$date)),
		tmax = as.numeric(r3$temp_max),
		tmin = as.numeric(r3$temp_min),
		prec = as.numeric(r3$pluviometrie),
		srad = as.numeric(r3$Rg),
		country = "Mali",
		location = "NTarla",
		longitude = -5.688,
		latitude = 12.619,
		geo_from_source = TRUE # from paper
	)
	d3[d3 == -999] <- NA
	d3$srad[!is.na(d3$srad) & d3$srad < 0] <- NA
	d3$srad <- d3$srad * 1000 # MJ/m2 -> kJ/m2

	#### process soil
	d4 <- data.frame(
		location = r4$Essai,
		treatment = ifelse(r4$traitement == "C", "Control", r4$traitement),
		serie = as.numeric(r4$serie),
		year = paste0("19", r4$annee),
		deph = r4$horizon,
		soil_clay = as.numeric(r4$argiles),
		soil_silt_coarse = as.numeric(r4$limons_grossiers),
		soil_silt_fine = as.numeric(r4$limons_fins),
		soil_sand_coarse = as.numeric(r4$sables_grossiers),
		soil_sand_fine = as.numeric(r4$sables_fins)
	)

	# recode 0 sentinels to NA in year-serie blocks where a lab variable was not measured
	blk <- paste(r5$annee, r5$serie, sep = "_")
	zero_blk_na <- function(x, b) {
		x <- as.numeric(x)
		all_z <- tapply(x, b, function(v) all(v == 0, na.rm = TRUE))
		x[b %in% names(all_z)[all_z] & x == 0] <- NA
		x
	}

	d5 <- data.frame(
		location = r5$Essai,
		treatment = ifelse(r5$traitement == "C", "Control", r5$traitement),
		serie = as.numeric(r5$serie),
		year = paste0("19", r5$annee),
		deph = r5$horizon,
		soil_SOM = as.numeric(r5$MO),
		soil_SOC = as.numeric(r5$C_ORG),
		soil_N_total = as.numeric(r5$N_TOT) * 1000, # g/kg -> mg/kg
		soil_P_total = zero_blk_na(r5$P_TOT, blk),
		soil_P = zero_blk_na(r5$P_0_D, blk), # Olsen-Dabin P (ppm)
		# meq/100g is numerically equal to cmol(+)/kg
		soil_Ca_exch = as.numeric(r5$CA),
		soil_Mg_exch = as.numeric(r5$MG),
		soil_K_exch = as.numeric(r5$K),
		soil_Na_exch = as.numeric(r5$`NA`),
		soil_Al_exch = zero_blk_na(r5$AL, blk),
		soil_Mn_exch = zero_blk_na(r5$MN, blk),
		soil_H_exch = zero_blk_na(r5$H, blk),
		soil_exch_bases = as.numeric(r5$S_BASES),
		soil_CEC = as.numeric(r5$CEC),
		soil_pH = as.numeric(r5$PH)
	)

	### merge soil granulometry and chemistry and average across 00-20 / 20-40 cm to 0-40 cm
	dd <- merge(d4, d5, by = c("year", "treatment", "deph", "serie", "location"), all.y = TRUE)
	soil_cols <- c("soil_clay", "soil_silt_coarse", "soil_silt_fine", "soil_sand_coarse", "soil_sand_fine",
		"soil_SOM", "soil_SOC", "soil_N_total", "soil_P_total", "soil_P", "soil_Ca_exch", "soil_Mg_exch",
		"soil_K_exch", "soil_Na_exch", "soil_Al_exch", "soil_Mn_exch", "soil_H_exch", "soil_exch_bases",
		"soil_CEC", "soil_pH")
	dd <- aggregate(dd[, soil_cols], by = list(year = dd$year, treatment = dd$treatment, serie = dd$serie),
		FUN = function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE))
	dd$depth_top <- 0
	dd$depth_bottom <- 40

	#### process yield data
	d6 <- data.frame(
		location = r6$Essai,
		treatment = ifelse(r6$traitement == "C", "Control", r6$traitement),
		crop = tolower(r6$culture),
		year = paste0("19", r6$annee),
		serie = as.numeric(r6$serie),
		rep = as.integer(r6$bloc),
		yield = as.numeric(r6$rdt),
		trial_id = paste(r6$Essai, r6$serie, paste0("19", r6$annee), sep = "-"),
		country = "Mali",
		longitude = -5.688,
		latitude = 12.619,
		geo_from_source = TRUE # from paper
	)

	### merge fertilizer, soil, and dates onto yield
	d <- merge(d6, d1, by = c("location", "treatment", "crop", "year"), all.x = TRUE)
	d <- merge(d, dd, by = c("treatment", "year", "serie"), all.x = TRUE)

	d <- merge(d, dp_ser, by = c("location", "year", "crop", "serie"), all.x = TRUE)
	d <- merge(d, dp_all, by = c("location", "year", "crop"), all.x = TRUE, suffixes = c("", "_all"))
	d$planting_date <- ifelse(is.na(d$planting_date), d$planting_date_all, d$planting_date)
	d$planting_date_all <- NULL

	d <- merge(d, dh_ser, by = c("location", "year", "crop", "serie"), all.x = TRUE)
	d <- merge(d, dh_all, by = c("location", "year", "crop"), all.x = TRUE, suffixes = c("", "_all"))
	d$harvest_date <- ifelse(is.na(d$harvest_date), d$harvest_date_all, d$harvest_date)
	d$harvest_date_all <- NULL

	d$planting_date[is.na(d$planting_date)] <- d$year[is.na(d$planting_date)]
	d$year <- d$serie <- NULL

	### standardize crop names
	d$crop <- carobiner::replace_values(d$crop, c("arachide", "coton", "sorgho"), c("groundnut", "cotton", "sorghum"))
	d$crop_rotation <- ifelse(d$crop == "sorghum", "sorghum;groundnut;cotton",
		ifelse(d$crop == "cotton", "cotton;sorghum;groundnut", "groundnut;cotton;sorghum"))

	d$fertilizer_used <- (d$N_fertilizer > 0) | (d$P_fertilizer > 0) | (d$K_fertilizer > 0)
	d$OM_used <- d$OM_amount > 0
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- NA
	d$yield_part <- "grain"
	d$yield_part[d$crop == "cotton"] <- "seed"
	d$yield_part[d$crop == "groundnut"] <- "pod"
	d$yield_isfresh <- NA

	soilmeta <- data.frame(variable = "soil_P", method = "Olsen-Dabin")

	carobiner::write_files(path, meta, d, wth = d3, var_meta = soilmeta, issues = issues, notes = notes)
}



