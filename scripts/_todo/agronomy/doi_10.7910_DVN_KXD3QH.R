# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# none


carob_script <- function(path) {

"
Raw data: Grain Zn concentrations and yields of Zn-biofortified and Zn-efficient rice genotypes under contrasting growth conditions

The data sets reveal grain Zn biofortfication performance of Zn-efficient and Zn-biofortified rice genotypes grown in different seasons in contrasting soils. Specifically, This study investigated grain yields and grain Zn concentrations of Zn-biofortified rice genotypes compared with Zn-efficient and -inefficient genotypes in field experiments in the Philippines in four contrasting paddy soils: one Zn-sufficient and three Zn-deficient with deficiency associated with (1) strongly reducing conditions and high soil organic C content; (2) high soil pH and presence of free calcium carbonate; and (3) strongly-weathered soil. In wet season 2012, results revealed that Zn-biofortified genotypes achieved both grain yield (4.0 t ha-1) and grain Zn  concentration (30 mg kg-1) targets compared with Zn-efficient, Check and Zn-inefficient genotypes when grown under Zn-sufficient conditions (IRRI soils). Conversely, when grown in Zn-deficient soils (Bohol and Bukidnon), only the  Zn-biofortified genotypes were able to achieve, or come close to, the Zn concentration requirement but not the yield target. Zn fertilization during the wet season 2014 significantly improved grain Zn concentration in Zn deficient soils but not the grain yield suggesting that grain yield was limited by other soil constraints rather than Zn deficiency. Further, results from two seasons in Zn-sufficient IRRI soils revealed that only the Zn fertilized rice genotypes  were able to achieve the Zn biofortification target during the wet season, while during dry season, regardless of Zn treatments (no Zn and plus Zn), grain Zn levels were all above the threshold. This suggests that Zn fertilization should be given more importance during the wet season than the dry season particularly in soils with adequate levels of Zn that could become readily available to plants as a result of greater oxidation.  
"

issues <- "
	2012WS: the zinc treatment is 5 kg/ha basal; it is not clear if this is zinc or zinc oxide.
	2014WS: 10 kg Zn/ha is derived from the treatment code Z10; it is not described.
	2013DS (Z1) and 2015DS (Zn1, Zn2, Zn3): the zinc rates are not given.
	Bay 2012WS: yield per m2 is weight / 1.12 m2, but the harvested area is given as 4.8 m2.
	Bay 2014WS plot 4058 has 120 g (261 kg/ha), probably 1204 g; the yield is set to NA.
"

notes <- "
	Rice genotypes with and without zinc fertilizer at four sites in the Philippines, 2012WS to 2015DS.
	Bohol 2012WS: the row IR26, ZnT, T2, rep 1 is IR55179, T1, rep 1, which is the missing plot.
	Bay 2012WS: the column 14%MC (kg/ha) divides g/m2 by 4.8 again; the yield is calculated from g/m2.
	Grain Zn of Bay 2013DS is linked by plot order (plots 1 to 60 are 2001 to 2060).
	Treatment codes T1 (no zinc) and T2 (zinc) are explained in the general master file.
	Sowing, transplanting, NPK and soil data are given for Bay 2012WS only (general master file).
	Bohol and Maramag are located by municipality from the paper (Sagbayan and Musuan).
	Missing: fertilizer rates, planting and harvest dates of the other trials.
	NOT PROCESSED: soil redox potential, leaf bronzing scores (Bay 2012WS), zinc uptake.
"

	uri <- "doi:10.7910/DVN/KXD3QH"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "IRRI",
		publication = "doi:10.1016/j.fcr.2019.01.011",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety;Zn_fertilizer",
		response_vars = "yield;grain_Zn",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	f1 <- ff[basename(ff) == "IRRI Ws2012- agronomic data.xlsx"]
	f2 <- ff[basename(ff) == "Bohol Ws2012- agronomic data.xlsx"]
	f3 <- ff[basename(ff) == "Bukidnon Ws2012- agronomic data.xlsx"]
	f4 <- ff[basename(ff) == "Bay Ws2012- agronomic data.xlsx"]
	f5 <- ff[basename(ff) == "Bay DS 2013-Agronomic.xlsx"]
	f6 <- ff[basename(ff) == "Bay WS2014- agronomic data.xlsx"]
	f7 <- ff[basename(ff) == "IRRI WS2014- agronomic data.xlsx"]
	f8 <- ff[basename(ff) == "Bohol WS2014- agronomic data.xlsx"]
	f9 <- ff[basename(ff) == "IRRI DS2015- agronomic data.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="Raw-ImpaAsSource")
	r2 <- carobiner::read.excel(f2, sheet="Raw-ImpaAsSource")
	r3 <- carobiner::read.excel(f3, sheet="Raw-ImpaAsSource")
	r4 <- carobiner::read.excel(f4, sheet="1-Raw")
	r5 <- carobiner::read.excel(f5, sheet="RAw", na=c("", "-NS-"))
	# the rows below the 60 plots of 2014WS are a sorted copy, used for the analysis
	r6 <- carobiner::read.excel(f6, sheet="1-Raw", n_max=60, na=c("", "-NS-"))
	r7 <- carobiner::read.excel(f7, sheet="1-Raw", n_max=60, na=c("", "-NS-"))
	r8 <- carobiner::read.excel(f8, sheet="1-Raw", n_max=60, na=c("", "-NS-"))
	r9 <- carobiner::read.excel(f9, sheet="1-Raw", skip=4)

	d1 <- data.frame(
		trial_id = "IRRI_2012WS",
		rep = as.integer(r1$REP),
		original_name = r1$GENOTYPE,
		treatment = r1$ZnF,
		yield = r1$GrainYield * 1000,
		grain_Zn = as.numeric(r1[["GRAIN ZN"]])
	)
	d2 <- data.frame(
		trial_id = "Bohol_2012WS",
		rep = as.integer(r2$REP),
		original_name = r2$Genotype,
		treatment = r2$ZnF,
		yield = r2[["Grain Yield"]] * 1000,
		grain_Zn = as.numeric(r2$GrainZn)
	)
	# IR26 is ZnS (sensitive); the only IR26 row with ZnT is in the place of IR55179, T1, rep 1
	i <- r2$Genotype == "IR26" & r2$GENCODE == "ZnT"
	d2$original_name[i] <- "IR55179"
	d2$treatment[i] <- "T1"

	d3 <- data.frame(
		trial_id = "Maramag_2012WS",
		rep = as.integer(r3$REP),
		original_name = r3$GENOTYPE,
		treatment = r3$TREATMENT,
		yield = r3$Yield * 1000,
		grain_Zn = as.numeric(r3[["Grain Zn"]])
	)
	d4 <- data.frame(
		trial_id = "Bay_2012WS",
		rep = as.integer(r4$REP),
		original_name = r4$Genotype,
		treatment = substr(r4[["PLOT NO"]], 1, 2),
		plot_id = substr(r4[["PLOT NO"]], 4, 7),
		# g/m2 at the measured moisture to kg/ha at 14%
		yield = r4[["GRAIN YIELD (g/m2)"]] * 10 * (100 - r4[["MOISTURE CONTENT (%)"]]) / 86,
		grain_Zn = as.numeric(r4[["Grain Zn concentration (mg/kg)"]]),
		planting_date = "2012-06-06",
		transplanting_date = "2012-07-10",
		N_fertilizer = 100,
		N_splits = 3L,
		# 20 kg/ha P2O5 and K2O
		P_fertilizer = 20 / 2.29,
		K_fertilizer = 20 / 1.2051,
		soil_SOC = 4.65,
		soil_CEC = 42.75,
		soil_K_exch = 0.826,
		soil_P = 25,
		soil_clay = 35,
		soil_silt = 47,
		soil_sand = 18
	)
	d5 <- data.frame(
		trial_id = "Bay_2013DS",
		rep = as.integer(r5$Replication),
		original_name = r5[["Genotype name"]],
		treatment = r5$Treatment,
		plot_id = as.character(r5[[1]]),
		yield = as.numeric(r5[["gy (kg/ha)"]])
	)
	d5 <- d5[!is.na(d5$plot_id), ]
	zn5 <- data.frame(
		plot_id = as.character(2000 + r5[[9]]),
		grain_Zn = as.numeric(r5$GrainZn)
	)
	d5 <- merge(d5, zn5[!is.na(r5[[9]]), ], by="plot_id", all.x=TRUE)

	d6 <- data.frame(
		trial_id = "Bay_2014WS",
		rep = as.integer(r6$REPLICATION),
		original_name = r6$GENOTYPE,
		treatment = r6[["ZN TREATMENT"]],
		plot_id = as.character(r6[["PLOT NUMBER"]]),
		yield = as.numeric(r6[["14%MC"]]),
		grain_Zn = as.numeric(r6$GRAINZN)
	)
	d6$yield[d6$plot_id == "4058"] <- NA

	d7 <- data.frame(
		trial_id = "IRRI_2014WS",
		rep = as.integer(r7$REPLICATION),
		original_name = r7$GENOTYPE,
		treatment = r7[["ZN TREATMENT"]],
		plot_id = as.character(r7[["PLOT NUMBER"]]),
		yield = as.numeric(r7[["14%MC"]]),
		grain_Zn = as.numeric(r7[["Grain Zn (mg/kg)"]])
	)
	d8 <- data.frame(
		trial_id = "Bohol_2014WS",
		rep = as.integer(r8$REPLICATION),
		original_name = r8$GENOTYPE,
		treatment = r8[["ZN TREATMENT"]],
		plot_id = as.character(r8[["PLOT NUMBER"]]),
		yield = as.numeric(r8[["GYL(t/ha)"]]) * 1000,
		grain_Zn = as.numeric(r8[["GrainZn conc (mg/kg)"]])
	)
	d9 <- data.frame(
		trial_id = "IRRI_2015DS",
		rep = as.integer(r9$Replication),
		original_name = r9[["Genotype name"]],
		treatment = r9$Treatment,
		plot_id = as.character(r9[["Plot No."]]),
		yield = as.numeric(r9[["YLD 14%MC"]]),
		grain_Zn = as.numeric(r9$GrainZn)
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7, d8, d9)
	d$grain_Zn <- d$grain_Zn / 1000

	vars <- data.frame(
		original_name = c("A69-1", "BR7840", "BR7840-54-3-1", "BRRIdhan28", "IR 87839-4-1-1-1-2-BAY B", "IR 87842-5-1-3-1-B",
			"IR26", "IR55179", "IR64", "IR68144", "IR68144-166", "IR68144-2B-2-2-3-1-166", "IR69428", "IR69428-6-1-1-3-3",
			"IR74", "IR85800", "IR85800-41-3-2-1-2", "IR87842", "IR91143 AC", "IR91143AC", "IR91143AC-239",
			"Kinandang Patong", "Kinandong Patong", "KP", "KPatong", "NSIC222"),
		variety = c("A69-1", "BR7840-54-3-1", "BR7840-54-3-1", "BRRI dhan28", "IR87839-4-1-1-1-2-BAY B", "IR87842-5-1-3-1-B",
			"IR26", "IR55179", "IR64", "IR68144-2B-2-2-3-1-166", "IR68144-2B-2-2-3-1-166", "IR68144-2B-2-2-3-1-166",
			"IR69428-6-1-1-3-3", "IR69428-6-1-1-3-3", "IR74", "IR85800-41-3-2-1-2", "IR85800-41-3-2-1-2",
			"IR87842-5-1-3-1-B", "IR91143AC-239", "IR91143AC-239", "IR91143AC-239",
			"Kinandang Patong", "Kinandang Patong", "Kinandang Patong", "Kinandang Patong", "NSIC Rc222")
	)
	d$original_name <- trimws(d$original_name)
	d <- merge(d, vars, by="original_name", all.x=TRUE)
	d$original_name <- NULL

	traits <- data.frame(
		variety = c("A69-1", "IR55179", "IR87839-4-1-1-1-2-BAY B", "IR87842-5-1-3-1-B", "Kinandang Patong", "IR26", "IR74",
			"IR69428-6-1-1-3-3", "IR68144-2B-2-2-3-1-166", "IR85800-41-3-2-1-2", "IR91143AC-239"),
		variety_traits = c("tolerant to zinc deficiency", "tolerant to zinc deficiency", "tolerant to zinc deficiency",
			"tolerant to zinc deficiency", "susceptible to zinc deficiency", "susceptible to zinc deficiency",
			"susceptible to zinc deficiency", "high grain zinc", "high grain zinc", "high grain zinc", "high grain zinc")
	)
	d <- merge(d, traits, by="variety", all.x=TRUE)

	zinc <- data.frame(
		treatment = c("T1", "T2", "Z0", "Z1", "Z10", "Zn0", "Zn1", "Zn2", "Zn3"),
		Zn_fertilizer = c(0, 5, 0, NA, 10, 0, NA, NA, NA)
	)
	d <- merge(d, zinc, by="treatment", all.x=TRUE)

	sites <- data.frame(
		site = c("Bay", "IRRI", "Bohol", "Maramag"),
		adm1 = c("Laguna", "Laguna", "Bohol", "Bukidnon"),
		adm2 = c("Bay", "Los Baños", "Sagbayan", "Maramag"),
		location = c("Bay", "IRRI, Los Banos", "Sagbayan", "Musuan"),
		latitude = c(14.176907, 14.1675, 9.9139, 7.8767),
		longitude = c(121.290273, 121.2536, 124.1047, 125.0636),
		geo_from_source = c(TRUE, FALSE, FALSE, FALSE),
		geo_uncertainty = c(100, 2000, 5000, 5000),
		geo_source = c(NA, NA, "LLM memory", "LLM memory")
	)
	d$site <- gsub("_.*", "", d$trial_id)
	d <- merge(d, sites, by="site", all.x=TRUE)
	d$site <- NULL

	d$season <- ifelse(grepl("WS", d$trial_id), "wet", "dry")
	d$planting_date[is.na(d$planting_date)] <- substr(gsub(".*_", "", d$trial_id[is.na(d$planting_date)]), 1, 4)
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$planting_method <- "transplanting"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$country <- "Philippines"

	soilmeta <- data.frame(variable="soil_P", method="Olsen")

	carobiner::write_files(path, meta, d, var_meta=soilmeta, issues=issues, notes=notes)
}
