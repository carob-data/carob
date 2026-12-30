# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Duplicate of hdl:11529/10548310, which is kept. The same plots of 2015 and 2016, with the same 2082 yields and tissue and soil data.
# 10548310 has more variables, and corrected locations for 2016. It does not have two variables of this script that were not measured:
# dmy_residue of 2015 (fresh weight x a fixed 0.48) and dmy_total (the sum of grain and stover).

carob_script <- function(path) {

"Nutrient Omission Trials (NOTs) from three states in Nigeria. Six treatments, yield, soil and ear leaf, stover and grain nutrient contents (2016)"

issues <- "
	Likely lab/data errors kept as reported: slightly negative residue_P, residue_Mg, grain_Cu/Fe/Zn, and grain_K up to 97.5 mg/g.
	88 plots in 2015 have NA grain yield (12 unharvested sites plus 16 individual plots), kept for their soil/leaf/stover records.
"

notes <- "
	Swapped month/day on US-locale Excel serial dates in 2015 planting/harvest and 2016 planting; fixed 2017-09-30 harvest typo to 2016-09-30.
	Filled 72 missing 2015 Treatment labels from Plot.number (1-6) per Treatment_Description sheet; assigned Katsina NGS rates to Bakori LGA.
	Verified grain yield is adjusted to 15% moisture and stover/stalk yield is dry matter (dmy_residue); dmy_total sums both as reported.
	Not processed: raw harvest grain moisture, net-plot cob/stalk/subsample weights, shelling %, 100-seed weight, and N-split/ear-leaf sampling dates.
"

	uri <- "hdl:11529/10548238"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT",
		publication = "doi:10.1016/j.fcr.2019.107585",
		project = "TAMASA",
		data_type = "on-farm experiment",
		response_vars = "yield;dmy_residue;dmy_total",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;S_fertilizer;Ca_fertilizer;Mg_fertilizer;Zn_fertilizer;B_fertilizer;variety",
		carob_contributor = "Cedric Ngakou",
		carob_effort = NA,
		carob_date = "2024-06-06"
	)

	f <- ff[basename(ff) == "TAMASA_NOTs_Database_Nigeria_2015_2016.xlsx"]
	r0 <- carobiner::read.excel(f, sheet="Fertilizer rates & variety", skip=1)
	r1 <- carobiner::read.excel(f, fix_names=TRUE, sheet="Raw_Data_2015", skip=1)
	r2 <- carobiner::read.excel(f, fix_names=TRUE, sheet="Raw_Data_2016", skip=1)

	# Remove summary stats block at bottom of Raw_Data_2015 and empty rows of Raw_Data_2016
	i <- which(is.na(r1$Country))[1] - 1
	r1 <- r1[1:i, ]
	r2 <- r2[!is.na(r2$Country), ]

	# Fertilizer rates by LGA (add Bakori in Katsina NGS, omitted from lookup table)
	d0 <- data.frame(
		adm2 = r0$LGAs,
		N_fertilizer = r0$`N (kg/ha)`,
		P_fertilizer = r0$`P2O5 (kg/ha)` / 2.29,
		K_fertilizer = r0$`K2O (kg/ha)` / 1.2051,
		S_fertilizer = r0$`S (kg/ha)`,
		Ca_fertilizer = r0$`Ca (kg/ha)`,
		Zn_fertilizer = r0$`Zn (kg/ha)`,
		Mg_fertilizer = r0$`Mg (kg/ha)`,
		B_fertilizer = r0$`B (kg/ha)`
	)
	d0 <- rbind(d0, transform(d0[nrow(d0), ], adm2 = "Bakori"))

	# Parse mixed DD/MM/YYYY strings and US-locale Excel serial dates (where DD <= 12 was swapped with MM)
	parse_not_dates <- function(x) {
		x <- trimws(as.character(x))
		out <- rep(NA_character_, length(x))
		is_ser <- !is.na(x) & grepl("^42[0-9]{3}$", x)
		out[is_ser] <- format(as.Date(as.integer(x[is_ser]), origin = "1899-12-30"), "%Y-%d-%m")
		is_dmy <- !is.na(x) & grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$", x)
		out[is_dmy] <- as.character(as.Date(x[is_dmy], "%d/%m/%Y"))
		out
	}

	# Fill missing 2015 Treatment labels from Plot.number (1-6) per Treatment_Description sheet
	trt_map <- c("Control", "PK", "NK", "NP", "NPK", "NPK+S+Ca+Zn+B")
	trt1 <- r1$Treatment
	miss_trt <- is.na(trt1) & !is.na(r1$Plot.number.PLOTnumb)
	trt1[miss_trt] <- trt_map[as.integer(r1$Plot.number.PLOTnumb[miss_trt])]

	# Season 1 (2015)
	d1 <- data.frame(
		adm1 = r1$State,
		adm2 = r1$LGA,
		location = r1$Community.village,
		latitude = r1$GPS.Coordinate.Latitude,
		longitude = r1$GPS.Coordinate.Longitude,
		elevation = r1$GPS.Coordinate.Altitude,
		previous_crop = r1$Crops.grown.in.the.past.two.years,
		plot_id = paste(r1$Experiment.site.code.EXPsit, r1$Maize.variety.type, r1$Plot.number.PLOTnumb, sep = "_"),
		treatment = trt1,
		variety_type = r1$Maize.variety.type,
		variety = r1$Maize.variety.name.MVnam,
		planting_date = parse_not_dates(r1$Planting.date.PLNdat),
		harvest_date = parse_not_dates(r1$Harvest.date.HDATE),
		plant_density = r1$No.of.plants.in.the.net.plot * (10000 / 9), # 3 m x 3 m net plot
		cob_density = r1$No.of.cobs.in.the.net.plot * (10000 / 9),
		yield = r1$Grain.Yield.kg.ha,
		dmy_residue = r1$Stover.Yield.kg.ha,
		dmy_total = r1$Above.ground.biomass.t.ha * 1000, # t/ha -> kg/ha
		# Initial soil data
		soil_pH = r1$pH.Water.1.1,
		soil_SOC = r1$OC.pct,
		soil_N = r1$N.pct * 10000, # % -> mg/kg
		soil_P = r1$MehP.ppm,
		soil_sand = r1$Sand.pct,
		soil_clay = r1$Clay.pct,
		soil_silt = r1$Silt.pct,
		soil_Ca_exch = r1$Ca.cmol.kg,
		soil_Mg_exch = r1$Mg.cmol.kg,
		soil_K_exch = r1$K.cmol.kg,
		soil_Na_exch = r1$Na.cmol.kg,
		soil_ex_acidity = r1$Exch.Acidity.cmol.kg,
		soil_ECEC = r1$ECEC.cmol.kg,
		soil_bd = r1$BD.g.cm3,
		soil_Zn = r1$Zn.ppm,
		soil_Cu = r1$Cu.ppm,
		soil_Mn = r1$Mn.ppm,
		soil_Fe = r1$Fe.ppm,
		soil_B = r1$B.ppm,
		soil_S = r1$S.pmm,
		# Tissue nutrient content
		leaf_N = r1$pct.N.73 * 10, # % -> mg/g
		leaf_P = r1$pct.P.74 * 10,
		leaf_K = r1$pct.K.75 * 10,
		leaf_Ca = r1$pct.Ca.76 * 10,
		leaf_Mg = r1$pct.Mg.77 * 10,
		leaf_S = r1$S * 10,
		leaf_Cu = r1$ppm.Cu.79 / 1000, # ppm -> mg/g
		leaf_Fe = r1$ppm.Fe.80 / 1000,
		leaf_Mn = r1$ppm.Mn.81 / 1000,
		leaf_Zn = r1$ppm.Zn.82 / 1000,
		leaf_B = r1$ppm.B / 1000,
		residue_N = r1$pct.N.84 * 10,
		residue_P = r1$pct.P.85 * 10,
		residue_K = r1$pct.K.86 * 10,
		residue_Ca = r1$pct.Ca.87 * 10,
		residue_Mg = r1$pct.Mg.88 * 10,
		residue_Na = r1$ppm.Na.89 / 1000,
		residue_Mn = r1$ppm.Mn.90 / 1000,
		residue_Cu = r1$ppm.Cu.91 / 1000,
		residue_Fe = r1$ppm.Fe.92 / 1000,
		residue_Zn = r1$ppm.Zn.93 / 1000,
		grain_N = r1$pct.N.94 * 10,
		grain_P = r1$pct.P.95 * 10,
		grain_K = r1$pct.K.96 * 10,
		grain_Ca = r1$pct.Ca.97 * 10,
		grain_Mg = r1$pct.Mg.98 * 10,
		grain_Na = r1$ppm.Na.99 / 1000,
		grain_Mn = r1$ppm.Mn.100 / 1000,
		grain_Cu = r1$ppm.Cu.101 / 1000,
		grain_Fe = r1$ppm.Fe.102 / 1000,
		grain_Zn = r1$ppm.Zn.103 / 1000,
		trial_id = paste(r1$Experiment.site.code.EXPsit, "2015", sep = "_")
	)

	# Season 2 (2016)
	d2 <- data.frame(
		adm1 = r2$State.Province,
		adm2 = r2$LGA,
		location = r2$Community.village,
		latitude = r2$GPS.Coordinate.Latitude,
		longitude = r2$GPS.Coordinate.Longitude,
		elevation = r2$GPS.Coordinate.Altitude,
		plot_id = paste(r2$Experimental.site.code.EXPsit, r2$Maize.variety.type, r2$Treatment, sep = "_"),
		treatment = r2$Treatment,
		variety_type = r2$Maize.variety.type,
		variety = r2$Maize.variety.name.MVnam,
		planting_date = parse_not_dates(r2$Planting.date),
		harvest_date = as.character(as.Date(r2$Harvest.Date)),
		plant_density = r2$Number.plants.per.netplot * (10000 / r2$netplot.size.m2),
		cob_density = r2$Number.Ears.per.net.plot * (10000 / r2$netplot.size.m2),
		yield = r2$Grain.Yield.kg.ha,
		dmy_residue = r2$Stalk.Yield.kg.ha,
		dmy_total = r2$Above.ground.biomass.t.ha * 1000, # t/ha -> kg/ha
		leaf_N = r2$pct.N.46 * 10,
		leaf_P = r2$pct.P.47 * 10,
		leaf_K = r2$pct.K.48 * 10,
		leaf_Ca = r2$pct.Ca * 10,
		leaf_Mg = r2$pct.Mg * 10,
		leaf_S = r2$S * 10,
		leaf_Cu = r2$ppm.Cu / 1000,
		leaf_Fe = r2$ppm.Fe / 1000,
		leaf_Mn = r2$ppm.Mn / 1000,
		leaf_Zn = r2$ppm.Zn / 1000,
		leaf_B = r2$ppm.B / 1000,
		residue_N = r2$pct.N.57 * 10,
		residue_P = r2$pct.P.58 * 10,
		residue_K = r2$pct.K.59 * 10,
		grain_N = r2$pct.N.60 * 10,
		grain_P = r2$pct.P.61 * 10,
		grain_K = r2$pct.K.62 * 10,
		trial_id = paste(r2$Experimental.site.code.EXPsit, "2016", sep = "_")
	)

	d <- carobiner::bindr(d1, d2)
	d$adm2[d$adm2 == "T/Wada"] <- "Tudun Wada"

	# Merge fertilization rates by LGA and zero out omitted nutrients
	d <- merge(d, d0, by="adm2", all.x=TRUE)
	for (nut in c("N", "P", "K", "S", "Ca", "Zn", "B")) {
		name <- paste0(nut, "_fertilizer")
		d[[name]] <- d[[name]] * grepl(nut, d$treatment)
	}
	# Mg is applied with the NPK+S+Ca+Zn+B / NPK+S+Ca+Mg+Zn+B package
	d$Mg_fertilizer <- d$Mg_fertilizer * grepl("S", d$treatment)

	# Fertilizer sources from "Fertilizer rates & variety" sheet
	ft <- rep("", nrow(d))
	ft[grepl("N", d$treatment)] <- "urea;"
	i <- grepl("P", d$treatment)
	ft[i] <- paste0(ft[i], "SSP;")
	i <- grepl("K", d$treatment)
	ft[i] <- paste0(ft[i], "KCl;")
	i <- grepl("S", d$treatment)
	ft[i] <- paste0(ft[i], "gypsum;MgSO4;ZnSO4;Borax")
	ft[ft == ""] <- "none"
	d$fertilizer_type <- gsub(";$", "", ft)

	d$plant_spacing <- 25 # from Treatment_Description sheet
	d$row_spacing <- 75 # from Treatment_Description sheet
	d$plot_width <- 5 # from Treatment_Description sheet
	d$plot_length <- 6 # from Treatment_Description sheet
	d$plot_area <- 5 * 6

	d$country <- "Nigeria"
	d$geo_from_source <- TRUE
	d$crop <- "maize"
	d$yield_part <- "grain"
	d$yield_moisture <- 15
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- NA
	d$inoculated <- FALSE

	# Standardize previous crop names
	p <- carobiner::fix_name(d$previous_crop, "lower")
	p <- gsub(", and | and |, | & ", ";", p)
	p <- gsub("g/nut|gnut", "groundnut", p)
	p <- gsub("mazie", "maize", p)
	d$previous_crop <- p
	d$variety_type[grep("HYBRID", d$variety_type, ignore.case=TRUE)] <- "hybrid"

	# Maize is not harvested more than 1 year after planting (typo in 2016 sheet)
	d$harvest_date <- gsub("2017-09-30", "2016-09-30", d$harvest_date)

	soilmeta <- data.frame(variable = "soil_P", method = "Mehlich3")

	carobiner::write_files(path, meta, d, var_meta=soilmeta, issues=issues, notes=notes)
}

