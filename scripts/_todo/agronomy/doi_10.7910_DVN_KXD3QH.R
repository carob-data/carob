# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# Zn_treatment: Zn fertilizer treatment code as recorded
# genotype_group: genotype group code (ZnT Zn-deficiency tolerant, ZnS susceptible, ZnB biofortified, Check)


carob_script <- function(path) {

"
Raw data: Grain Zn concentrations and yields of Zn-biofortified and Zn-efficient rice genotypes under contrasting growth conditions

The data sets reveal grain Zn biofortfication performance of Zn-efficient and Zn-biofortified rice genotypes grown in different seasons in contrasting soils. Specifically, This study investigated grain yields and grain Zn concentrations of Zn-biofortified rice genotypes compared with Zn-efficient and -inefficient genotypes in field experiments in the Philippines in four contrasting paddy soils: one Zn-sufficient and three Zn-deficient with deficiency associated with (1) strongly reducing conditions and high soil organic C content; (2) high soil pH and presence of free calcium carbonate; and (3) strongly-weathered soil. In wet season 2012, results revealed that Zn-biofortified genotypes achieved both grain yield (4.0 t ha-1) and grain Zn  concentration (30 mg kg-1) targets compared with Zn-efficient, Check and Zn-inefficient genotypes when grown under Zn-sufficient conditions (IRRI soils). Conversely, when grown in Zn-deficient soils (Bohol and Bukidnon), only the  Zn-biofortified genotypes were able to achieve, or come close to, the Zn concentration requirement but not the yield target. Zn fertilization during the wet season 2014 significantly improved grain Zn concentration in Zn deficient soils but not the grain yield suggesting that grain yield was limited by other soil constraints rather than Zn deficiency. Further, results from two seasons in Zn-sufficient IRRI soils revealed that only the Zn fertilized rice genotypes  were able to achieve the Zn biofortification target during the wet season, while during dry season, regardless of Zn treatments (no Zn and plus Zn), grain Zn levels were all above the threshold. This suggests that Zn fertilization should be given more importance during the wet season than the dry season particularly in soils with adequate levels of Zn that could become readily available to plants as a result of greater oxidation.  
"

	issues <- "
	Zn treatment codes (T1/T2, Z0/Z1, Z0/Z10, Zn0-Zn3) lack documented rates (Zn_fertilizer = 0 only for Z0/Zn0).
	Bay 2012WS \"14%MC (kg/ha)\" treats g/m2 as g/plot; used \"GRAIN YIELD (g/m2)\" x 10 at measured moisture, verify g/m2 formula.
	Bay 2013DS grain Zn is in a separate block assumed row-aligned; Bohol 2012WS IR26 T2 rep 1 is duplicated while T1 rep 1 is missing.
"

	notes <- "
	Zn biofortification trials with 10-14 rice genotypes across IRRI, Bay, Bohol, and Maramag (Bukidnon), Philippines (2012WS-2015DS).
	Yield t/ha x 1000 -> kg/ha (14% MC except Bay 2012WS measured moisture); grain Zn mg/kg / 1000 -> mg/g; \"-NS-\" set NA.
	Bay 2012WS NPK (100 N in 3 splits, 20 P2O5/2.29, 20 K2O/1.2051) and coordinates (geo_from_source = TRUE) from General MASTERFILE.xlsx.
	IRRI (14.1675, 121.2536), Bohol (9.8500, 124.1435), and Maramag (7.7633, 125.0053) georeferenced via gazetteer (geo_from_source = FALSE).
	Bay/IRRI 2014WS uses re-analysed grain Zn from first raw block (re-sorted second block ignored); genotype spelling variants kept as recorded.
	Missing: N/P/K fertilizer rates (except Bay 2012WS) and exact planting/harvest dates not reported.
	Not processed: General MASTERFILE modules (root counts, stage biomass, tissue Zn, soil redox, leaf bronzing, background soil, Schedule sheet).
"

	uri <- "doi:10.7910/DVN/KXD3QH"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety;Zn_treatment",
		response_vars = "yield;grain_Zn", 
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 62,
		carob_effort = 0
	)

	# some raw sheets have a second (re-sorted, analysis) block below the first; only the first block is used
	rd <- function(fname, sheet, skip=0) {
		f <- ff[basename(ff) == fname]
		r <- carobiner::read.excel(f, sheet=sheet, col_names=FALSE, skip=skip)
		blank <- which(is.na(r[[2]]))
		if (length(blank) > 0) r <- r[seq_len(blank[1] - 1), ]
		r[!duplicated(r), ]
	}

	# 2012 WS, yields in t/ha
	r1 <- rd("IRRI Ws2012- agronomic data.xlsx", "Raw-ImpaAsSource", 1)
	# grain Zn concentration reported directly; uptake column omitted (redundant with grain_Zn)
	d1 <- data.frame(location="IRRI", season="wet", year="2012", variety=r1[[1]], genotype_group=r1[[2]],
		Zn_treatment=r1[[3]], rep=r1[[4]], grain_Zn=r1[[5]], yield=r1[[6]] * 1000)
	r2 <- rd("Bohol Ws2012- agronomic data.xlsx", "Raw-ImpaAsSource", 1)
	d2 <- data.frame(location="Bohol", season="wet", year="2012", variety=r2[[1]], genotype_group=r2[[2]],
		rep=r2[[3]], Zn_treatment=r2[[4]], yield=r2[[5]] * 1000, grain_Zn=r2[[6]])
	r3 <- rd("Bukidnon Ws2012- agronomic data.xlsx", "Raw-ImpaAsSource", 1)
	d3 <- data.frame(location="Maramag", season="wet", year="2012", variety=r3[[1]], genotype_group=r3[[2]],
		rep=r3[[3]], Zn_treatment=r3[[4]], yield=r3[[5]] * 1000, grain_Zn=r3[[6]])
	# plot numbers are prefixed with the Zn treatment ("T2-1020"); 
	# the "14%MC (kg/ha)" column treats g/m2 as g/plot, so grain yield g/m2 at measured moisture is used
	r4 <- rd("Bay Ws2012- agronomic data.xlsx", "1-Raw", 1)
	d4 <- data.frame(location="Bay", season="wet", year="2012", variety=r4[[2]], rep=r4[[3]],
		plot_id=r4[[4]], Zn_treatment=substr(r4[[4]], 1, 2), yield=r4[[7]] * 10, 
		yield_moisture=r4[[8]], grain_Zn=r4[[11]])

	# 2013 DS Bay, kg/ha
	r5 <- rd("Bay DS 2013-Agronomic.xlsx", "RAw", 1)
	r5 <- r5[!is.na(r5[[2]]), ]
	d5 <- data.frame(location="Bay", season="dry", year="2013", plot_id=as.character(r5[[1]]), rep=r5[[2]],
		Zn_treatment=r5[[3]], variety=r5[[5]], yield=r5[[6]], grain_Zn=r5[[10]])

	# 2014 WS, kg/ha (Bohol t/ha)
	r6 <- rd("Bay WS2014- agronomic data.xlsx", "1-Raw", 1)
	r6 <- r6[!is.na(r6[[2]]), ]
	d6 <- data.frame(location="Bay", season="wet", year="2014", plot_id=as.character(r6[[1]]), rep=r6[[2]],
		Zn_treatment=r6[[3]], variety=r6[[5]], yield=r6[[11]], grain_Zn=r6[[12]])
	r7 <- rd("IRRI WS2014- agronomic data.xlsx", "1-Raw", 1)
	r7 <- r7[!is.na(r7[[2]]), ]
	d7 <- data.frame(location="IRRI", season="wet", year="2014", plot_id=as.character(r7[[1]]), rep=r7[[2]],
		Zn_treatment=r7[[3]], variety=r7[[5]], yield=r7[[11]], grain_Zn=r7[[13]])
	r8 <- rd("Bohol WS2014- agronomic data.xlsx", "1-Raw", 1)
	r8 <- r8[!is.na(r8[[2]]), ]
	d8 <- data.frame(location="Bohol", season="wet", year="2014", plot_id=as.character(r8[[1]]), rep=r8[[2]],
		Zn_treatment=r8[[3]], variety=r8[[5]], yield=r8[[8]] * 1000, grain_Zn=r8[[9]])

	# 2015 DS IRRI, kg/ha
	r9 <- rd("IRRI DS2015- agronomic data.xlsx", "1-Raw", 6)
	r9 <- r9[!is.na(r9[[2]]), ]
	d9 <- data.frame(location="IRRI", season="dry", year="2015", plot_id=as.character(r9[[1]]), rep=r9[[2]],
		Zn_treatment=r9[[3]], variety=r9[[5]], yield=r9[[6]], grain_Zn=r9[[8]])

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7, d8, d9)
	d$rep <- as.integer(d$rep)
	# "-NS-" (no sample)
	d$grain_Zn[d$grain_Zn == "-NS-"] <- NA
	d$grain_Zn <- as.numeric(d$grain_Zn) / 1000
	d$yield <- as.numeric(d$yield)
	d$variety <- trimws(d$variety)
	d$Zn_fertilizer <- ifelse(d$Zn_treatment %in% c("Z0", "Zn0"), 0, NA)
	d$treatment <- paste(d$variety, d$Zn_treatment, sep="_")
	d$trial_id <- paste(d$location, d$year, d$season, sep="_")
	d$planting_date <- d$year
	d$year <- NULL

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- as.numeric(d$yield_moisture)
	d$yield_moisture[is.na(d$yield_moisture)] <- 14
	d$planting_method <- "transplanting"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$country <- "Philippines"
	d$adm1 <- ifelse(d$location %in% c("IRRI", "Bay"), "Laguna", d$location)
	d$adm1[d$location == "Maramag"] <- "Bukidnon"
	d$adm2 <- ifelse(d$location == "Bay", "Bay", ifelse(d$location == "IRRI", "Los Baños", ifelse(d$location == "Maramag", "Maramag", NA)))
	d$location[d$location == "IRRI"] <- "IRRI, Los Banos"

	# Bay coordinates from the masterfile Metadata sheet; other sites georeferenced
	geo <- data.frame(
		location = c("Bay", "IRRI, Los Banos", "Bohol", "Maramag"),
		latitude = c(14.176907, 14.1675, 9.8500, 7.7633),
		longitude = c(121.290273, 121.2536, 124.1435, 125.0053)
	)
	gi <- match(d$location, geo$location)
	d$longitude <- geo$longitude[gi]
	d$latitude <- geo$latitude[gi]
	d$geo_from_source <- d$location == "Bay"
	d$geo_uncertainty <- ifelse(d$geo_from_source, NA_real_, 5000)
	d$geo_source <- ifelse(d$geo_from_source, NA_character_, "gazetteer")

	# NPK documented for the Bay 2012WS trial only (masterfile "N P K Zn" sheet)
	i <- d$trial_id == "Bay_2012_wet"
	d$N_fertilizer <- ifelse(i, 100, NA)
	d$N_splits <- ifelse(i, 3L, NA)
	d$P_fertilizer <- ifelse(i, 20 / 2.29, NA)
	d$K_fertilizer <- ifelse(i, 20 / 1.2051, NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
