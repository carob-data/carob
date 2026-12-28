# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Wheat (Triticum æstivum L.) is an important East Africa highland crop but yields are low. Information is scarce for optimization of fertilizer use. Research was conducted to determine yield response functions for N, P and K, and to diagnose Mg–S–Zn–B deficiencies. The average grain yield increase in Rwanda due to N application was 1.5 Mg ha−1 with a mean economically optimal rate (EOR) of 68 kg ha−1 N. In Kenya and Tanzania, yield was increased by 29% with EOR N for two SY but unaffected by N rate for four other SY which on average had 50% of the soil organic C (SOC) as the N-responsive SY. Yield was increased, on average, with application of P and K by 0.47 and 0.23 Mg ha−1, respectively, at EOR in Rwanda but effects were inconsistent for other SY where soil test K was higher than in Rwanda. Application of Mg–S–Zn–B resulted in 0.46 Mg ha−1 more yield in Rwanda but did not affect yield at other SY where the average soil test values for these nutrients was 35% higher than in Rwanda. If the financially constrained farmer opts to apply the affordable fertilizer to twice as much land at 50% EOR compared with 100% EOR, the mean yield increase is reduced by 27% but production and PCR are increased by 43 and 72%, respectively. Nutrient effects were relatively consistent and positive in Rwanda, but less and less inconsistent elsewhere with generally less SOC, more K–Mg–S–Zn–B availability, and often lower yields."

issues <- "
	One Rwanda plot (SNyamAka14b, rep 6, Diagnostic) has missing grain yield (GY = NA) in the source workbook; kept as reported.
	Exact planting and harvest dates are missing for some site-years (Kenya and several 2014b Rwanda trials); only year is recorded there.
"

notes <- "
	Merged site coordinates, elevation, dates, and 0-20 cm soil properties (SOC converted g/kg -> %) from the Readme sheet onto Rwanda and Tanzania trials.
	Assigned Rwanda site NBurRuh15b (Ruhunde, Burera) coordinates from GeoNames (geo_from_source = FALSE); mapped NMusGata14b to Musanze/Gataraga and NBurKiv2015A to Kivuye.
	Diagnostic treatment micronutrient rates (10 Mg, 15 S, 2.5 Zn, 0.5 B kg/ha) come from publication Table 3; non-diagnostic plots set to 0 for S, Mg, Zn, and B.
	Tanzania Uyole 2016 rep 3 treatment 13 had N = NA in the sheet; filled as 90 kg/ha matching reps 1-2 of treatment 13.
	Tanzania stover yield moisture basis is unstated, so stored as y_residue.
	Missing: yield_moisture, on_farm, irrigated.
	Not Processed: Tanzania sheet: BootStage (days to booting, Uyole only; no terminag variable).
	duplicate_in: 85 records from Kenya are also in doi:10.7910/DVN/OTFXKE, a compilation that took 85 records from this dataset.
"

	uri <- "doi:10.5061/dryad.3692hh9"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=NA,
		data_organization = "RAB;IITA;TARI;KALRO;ICRAF;NARL;UNL",
		publication = "doi:10.1007/s10705-018-9912-z",
		related_to = "overlaps:doi_10.7910_DVN_OTFXKE",
		project = NA,
		data_type = "experiment",
		response_vars = "yield;y_residue",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;S_fertilizer;Mg_fertilizer;Zn_fertilizer;B_fertilizer",
		carob_contributor = "Robert Hijmans",
		carob_effort = NA,
		carob_date = "2024-06-29"
	)

	f <- ff[basename(ff) == "EA wheat database.xlsx"]

	r1 <- carobiner::read.excel(f, sheet="Rwanda")
	r2 <- carobiner::read.excel(f, sheet="Kenya", fix_name=TRUE)
	r3 <- carobiner::read.excel(f, sheet="Tanzania")
	r0 <- carobiner::read.excel(f, sheet="Readme", skip=29, fix=TRUE)

	# Parse Readme geo and soil tables (0-20 cm)
	i_gap <- which(is.na(r0[, 1]))
	geo_rm <- r0[1:(i_gap[1] - 1), 1:7]
	names(geo_rm) <- c("site_yr", "latitude", "longitude", "elevation", "soil_class", "plant_raw", "harvest_raw")
	geo_rm$latitude <- as.numeric(geo_rm$latitude)
	geo_rm$longitude <- as.numeric(geo_rm$longitude)
	geo_rm$elevation <- as.numeric(geo_rm$elevation)

	soil_rm <- r0[(i_gap[3] + 1):(nrow(r0) - 1), 1:11]
	names(soil_rm) <- c("site_yr", "soil_texture", "soil_pH", "soil_SOC", "soil_P", "soil_K", "soil_Ca", "soil_Mg", "soil_S", "soil_Zn", "soil_B")
	# Expand combined site-year rows in Readme soil table
	i_rus <- soil_rm$site_yr == "RW_Rusarabuye14b,15b"
	soil_rm$site_yr[i_rus] <- "RW_Rusarabuye14b"
	soil_rm <- rbind(soil_rm, transform(soil_rm[i_rus, ], site_yr="RW_Rusarabuye15b"))
	i_tar <- soil_rm$site_yr == "RW_Tare14a,15a,b"
	soil_rm$site_yr[i_tar] <- "RW_Tare14a"
	soil_rm <- rbind(soil_rm, transform(soil_rm[i_tar, ], site_yr="RW_Tare15a"), transform(soil_rm[i_tar, ], site_yr="RW_Tare15b"))
	for (v in c("soil_pH", "soil_SOC", "soil_P", "soil_K", "soil_Ca", "soil_Mg", "soil_S", "soil_Zn", "soil_B")) {
		soil_rm[[v]] <- as.numeric(soil_rm[[v]])
	}
	# SOC is g/kg in Readme -> %
	soil_rm$soil_SOC <- soil_rm$soil_SOC / 10
	soil_rm$soil_texture <- ifelse(soil_rm$soil_texture == "C", "clay", NA_character_)
	soil_rm$depth_top <- 0
	soil_rm$depth_bottom <- 20
	geosoil <- merge(geo_rm[, c("site_yr", "latitude", "longitude", "elevation")], soil_rm, by="site_yr", all=TRUE)

	# 1. Rwanda
	k1 <- r1$K
	k1[k1 == "d"] <- "20"
	d1 <- data.frame(
		country = "Rwanda",
		trial_id = r1$SiteYr,
		treatment = ifelse(is.na(r1$Treatment), paste0("T", r1$t), r1$Treatment),
		N_fertilizer = as.numeric(r1$N),
		P_fertilizer = as.numeric(r1$P),
		K_fertilizer = as.numeric(k1),
		S_fertilizer = ifelse(is.na(r1$S), 0, as.numeric(r1$S)),
		Mg_fertilizer = ifelse(is.na(r1$Mg), 0, as.numeric(r1$Mg)),
		Zn_fertilizer = ifelse(is.na(r1$Zn), 0, as.numeric(r1$Zn)),
		B_fertilizer = ifelse(is.na(r1$B), 0, as.numeric(r1$B)),
		OM_used = FALSE,
		yield = as.numeric(r1$GY) * 1000,
		rep = as.integer(r1$r)
	)
	i_diag1 <- d1$treatment == "Diagnostic"
	d1$N_fertilizer[i_diag1] <- 90
	d1$P_fertilizer[i_diag1] <- 15
	d1$K_fertilizer[i_diag1] <- 20
	d1$Mg_fertilizer[i_diag1] <- 10
	d1$S_fertilizer[i_diag1] <- 15
	d1$Zn_fertilizer[i_diag1] <- 2.5
	d1$B_fertilizer[i_diag1] <- 0.5

	# 2. Kenya (sheet also contains Selian15 in Tanzania)
	is_diag2 <- grepl("diag", r2$Trtcode, ignore.case=TRUE) | r2$N == "Diagnostic package"
	is_sel_diag <- r2$N == "Diagnostic package"
	d2 <- data.frame(
		country = ifelse(r2$Tt == "Selian15", "Tanzania", "Kenya"),
		trial_id = r2$Tt,
		treatment = ifelse(is.na(r2$Trtcode), paste0("T", r2$T), r2$Trtcode),
		N_fertilizer = as.numeric(ifelse(is_sel_diag, 90, r2$N)),
		P_fertilizer = as.numeric(ifelse(is_sel_diag, 15, r2$P)),
		K_fertilizer = as.numeric(ifelse(is_sel_diag, 20, r2$K)),
		S_fertilizer = ifelse(is_diag2, 15, 0),
		Mg_fertilizer = ifelse(is_diag2, 10, 0),
		Zn_fertilizer = ifelse(is_diag2, 2.5, 0),
		B_fertilizer = ifelse(is_diag2, 0.5, 0),
		OM_used = grepl("man", r2$Trtcode, ignore.case=TRUE),
		yield = as.numeric(r2$GY) * 1000,
		rep = as.integer(r2$R)
	)

	# 3. Tanzania
	is_diag3 <- !is.na(r3$N) & r3$N == "Diagnostic package"
	n3 <- r3$N
	# Uyole 2016 rep 3 treatment 13 has N = NA; reps 1-2 of treatment 13 are 90N-15P-10K
	n3[r3$S == "Uyole" & r3$Y == 2016 & r3$T == 13 & is.na(n3)] <- "90"
	d3 <- data.frame(
		country = "Tanzania",
		trial_id = paste0(r3$S, r3$Y),
		treatment = ifelse(is_diag3, "Diagnostic package", paste0("T", r3$T)),
		N_fertilizer = as.numeric(ifelse(is_diag3, 90, n3)),
		P_fertilizer = as.numeric(ifelse(is_diag3, 15, r3$P)),
		K_fertilizer = as.numeric(ifelse(is_diag3, 20, r3$K)),
		S_fertilizer = ifelse(is_diag3, 15, 0),
		Mg_fertilizer = ifelse(is_diag3, 10, 0),
		Zn_fertilizer = ifelse(is_diag3, 2.5, 0),
		B_fertilizer = ifelse(is_diag3, 0.5, 0),
		OM_used = FALSE,
		yield = as.numeric(r3$`GraYldHa (kg)`),
		y_residue = as.numeric(r3$`StoYldHa (kg)`),
		rep = as.integer(r3$Rep)
	)

	d <- carobiner::bindr(d1, d2, d3)

	# Map trial_id to Readme site_yr, location, planting_date, and harvest_date
	site_map <- data.frame(
		trial_id = c(
			"Njoro14", "Eldoret14", "Selian15", "Selian2015", "Selian2016", "Uyole2015", "Uyole2016",
			"NBURGah15b", "SNyamAka14b", "SNyaTare14b", "SNyaTar2015A", "SNYATar15b",
			"NBureRus14b", "NBurRusa14b", "NBURRus15b", "NBurButa14b", "NBurBut2015A",
			"NMusaBus14b", "NMusGata14b", "NMusGat2015A", "NBurKiv2015A", "NBURRuh15b"
		),
		site_yr = c(
			NA, NA, "TZ_Selian15", "TZ_Selian15", "TZ_Selian16", "TZ_Uyole15", "TZ_Uyole16",
			"RW_Gahunga15b", "RW_Tare14a", "RW_Tare14a", "RW_Tare15a", "RW_Tare15b",
			"RW_Rusarabuye14b", "RW_Rusarabuye14b", "RW_Rusarabuye15b", "RW_Butaro15a", "RW_Butaro15a",
			"RW_Busogo14b", "RW_Musanze15b", "RW_Musanze15b", "RW_Kivuye14b", NA
		),
		location = c(
			"Njoro", "Eldoret", "Selian", "Selian", "Selian", "Uyole", "Uyole",
			"Gahunga", "Tare", "Tare", "Tare", "Tare",
			"Rusarabuye", "Rusarabuye", "Rusarabuye", "Butaro", "Butaro",
			"Busogo", "Gataraga", "Gataraga", "Kivuye", "Ruhunde"
		),
		planting_date = c(
			"2014-05", "2014-06-19", "2015-04-06", "2015-04-06", "2016-04-12", "2015-03-07", "2016-03-07",
			"2015-03-16", "2014", "2014", "2015-03-28", "2015-10-18",
			"2014-04-22", "2014-04-22", "2015-04-27", "2014", "2015-10-13",
			"2014-04-22", "2014", "2015-10-22", "2015", "2015"
		),
		harvest_date = c(
			"2014-08", "2014-10-28", "2015-08-22", "2015-08-22", "2016-08-21", "2015-08-12", "2016-08-11",
			"2015-08-16", "2014-08-14", "2014-08-14", "2015-08-10", "2016-02-27",
			"2014-08-23", "2014-08-23", "2015-08-18", "2014", "2016-02-24",
			"2014-08-23", "2014", "2016-02-17", "2015", "2015"
		)
	)
	d <- merge(d, site_map, by="trial_id", all.x=TRUE)
	d <- merge(d, geosoil, by="site_yr", all.x=TRUE)
	d$site_yr <- NULL

	d$geo_from_source <- TRUE
	# Kenya coordinates from publication
	d$longitude[d$trial_id == "Njoro14"] <- 35.946
	d$latitude[d$trial_id == "Njoro14"] <- -0.344
	d$longitude[d$trial_id == "Eldoret14"] <- 35.708
	d$latitude[d$trial_id == "Eldoret14"] <- 0.569
	# Ruhunde sector, Burera district, Northern Province, Rwanda (GeoNames)
	i_ruh <- d$trial_id == "NBURRuh15b"
	d$longitude[i_ruh] <- 29.927
	d$latitude[i_ruh] <- -1.558
	d$geo_from_source[i_ruh] <- FALSE
	d$geo_source <- ifelse(i_ruh, "GeoNames", NA_character_)
	d$geo_uncertainty <- ifelse(i_ruh, 3000, NA_real_)

	d$crop <- "wheat"
	d$yield_part <- "grain"
	d$yield_isfresh <- NA
	d$on_farm <- NA
	d$irrigated <- NA
	d$is_survey <- FALSE

	# the records from Kenya are also in the compilation OTFXKE, that was partly made from Carob
	d$duplicate_in <- ifelse(d$country %in% "Kenya", "doi_10.7910_DVN_OTFXKE", NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}


