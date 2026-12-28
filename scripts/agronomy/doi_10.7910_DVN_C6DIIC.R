# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Omission trials conducted in 5 countries under AfSIS Phase 1 under CIAT
"

issues <- "
	Sidindi S2 has 10 duplicate PlotIDs (one full-precision, one rounded); deduplicated keeping first occurrence.
	Nkhata Bay S1 has swapped P and K values in raw NP/NK rows and NA rates in one field; N/P/K and secondary/
	  micronutrient/lime/manure rates are assigned from TrtDesc per Kihara et al. (2016) Table 2.
	Total_Nitrogen at Kandara (0.94-4.72%, impossible soil C:N ~1.5 vs Acidified_N 0.35-0.71%) is corrupted
	  upstream and set to NA.
	Several m3.P values (> 200 mg/kg) exceed terminag's soft upper bound for soil_P; kept as reported.
	The yields of Kasungu, Kontela, Pampaida and Sidindi S1 differ from those of the same plots in the IITA datasets, that are adjusted for plant count or moisture.
	Raw Flat/Flong are missing or 0 for all Kasungu, and some Kandara, Sidindi, and Thuchila fields; filled with site centroids
	  (geo_from_source = FALSE).
"

notes <- "
	AfSIS Phase 1 multi-location diagnostic (nutrient omission) trials compiled by CIAT (Kihara et al. 2016,
	  doi:10.1016/j.agee.2016.05.012).
	duplicate_of: nine site-seasons (marked) are also in the individual IITA datasets (20180814_*_HJ), that have more variables.
	Not in the IITA datasets: Finkolo S1, Kandara S2, Nkhata Bay S1, Mbinga S1, Sidindi S2, and Thuchila S1 fields Thuc2009062 and Thuc2009151.
	All 635 topsoil and subsoil lab wet-chemistry samples from this DOI are also published in
	  scripts/soil_samples/doi_10.7910_DVN_C6DIIC.R.
	Per 01. Dictonary.xls, TGrainYld_Uncorr and TStoverYld are observed dry weights in t/ha (yield_moisture = 0).
	Topsoil wet chemistry (0-20 cm) from the companion CSV in this same DOI is averaged per FieldID and left-joined.
	Below-detection-limit 0.001 mg/kg values in soil_K (2 samples) and soil_Na (8 samples) are kept as reported.
	Missing: harvest_date: not reported in this compilation; only trial year is known (planting_date = YYYY).

	Not processed: TGrainYld_Adj and TStoverYld_Adj (plant-count-adjusted yields); ExBas (redundant sum of ExNa+ExCa+ExMg+ExK); Acidified_N (retained Acidified_Carbon as soil_SOC); subsoil wetchem rows (in soil_samples/doi_10.7910_DVN_C6DIIC.R).
	duplicate_in: the means of the replicates of all sites except Finkolo and Thuchila (first season) are in doi:10.7910/DVN/GXUNAZ (AfSIS_DT).
	duplicate_in: the means of the main treatments at eight sites are in doi:10.7910/DVN/UNLRGC.
	duplicate_in: the means of three treatments at nine sites are in doi:10.7910/DVN/8AJQJJ.
"

	uri <- "doi:10.7910/DVN/C6DIIC"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=5,
		project = "AfSIS",
		publication = "doi:10.1016/j.agee.2016.05.012",
		data_organization = "CIAT",
		data_type = "on-farm experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;Ca_fertilizer;Mg_fertilizer;S_fertilizer;Zn_fertilizer;lime;OM_amount",
		response_vars = "yield",
		related_to = "soil:doi_10.7910_DVN_C6DIIC;overlaps:doi_10.25502_20180814_0923_HJ;overlaps:doi_10.25502_20180814_1135_HJ;overlaps:doi_10.25502_20180814_1154_HJ;overlaps:doi_10.25502_20180814_1219_HJ;overlaps:doi_10.25502_20180814_1355_HJ;overlaps:doi_10.25502_20180814_1415_HJ;overlaps:doi_10.25502_20180814_1446_HJ;overlaps:doi_10.25502_20180814_1514_HJ;overlaps:doi_10.25502_20180814_1554_HJ;overlaps:doi_10.7910_DVN_GXUNAZ;overlaps:doi_10.7910_DVN_UNLRGC;overlaps:doi_10.7910_DVN_8AJQJJ",
		carob_contributor = "Robert Hijmans",
		carob_date = "2024-03-02"
	)

	f1 <- ff[basename(ff) == "02. DiagnosticTrials_2009-2012_SSA_Yld.xlsx"]
	f2 <- ff[basename(ff) == "03. DiagnosticTrials_2009-2012_SSA_Wetchem.csv"]
	r1 <- carobiner::read.excel(f1, col_types="text")
	r2 <- read.csv(f2, na.strings=c("", "NA"))

	# Remove duplicate PlotIDs (e.g. Sidindi S2 rounded duplicates)
	ry <- r1[!duplicated(r1$PlotID), ]

	# Country & year derived from site and FieldID prefix
	cmap <- c(Finkolo="Mali", Kandara="Kenya", `Nkhata Bay`="Malawi",
	          Mbinga="Tanzania", Sidindi="Kenya", Thuchila="Malawi",
	          Kasungu="Malawi", Kiberashi="Tanzania", Koloko="Mali", Kontela="Mali", Pampaida="Nigeria")
	yr <- substr(ry$FieldID, 5, 8)
	yr[yr %in% c("10LR", "10SR")] <- "2010"

	d <- data.frame(
		trial_id = trimws(ry$FieldID),
		plot_id = trimws(ry$PlotID),
		country = unname(cmap[ry$Site]),
		location = trimws(ry$Site),
		season = ifelse(ry$Season == "1", "first", ifelse(ry$Season == "2", "second", NA_character_)),
		planting_date = yr,
		crop = tolower(trimws(ry$Tcrop)),
		latitude = as.numeric(ry$Flat),
		longitude = as.numeric(ry$Flong),
		treatment = trimws(ry$TrtDesc),
		rep = as.integer(ry$Rep),
		yield = as.numeric(ry$TGrainYld_Uncorr) * 1000,
		dmy_residue = as.numeric(ry$TStoverYld) * 1000
	)
	d <- d[!is.na(d$yield), ]
	d$crop[is.na(d$crop)] <- "maize"

	# Topsoil wet chemistry (0-20 cm) from companion file in the same DOI; average per FieldID
	rw <- r2[grepl("top", r2$Type, ignore.case=TRUE) & !is.na(r2$FieldID), ]
	soil_df <- data.frame(
		trial_id = trimws(rw$FieldID),
		soil_pH = rw$pH,
		soil_EC = rw$m3.ECS / 1000,
		soil_Al = rw$m3.Al,
		soil_B = rw$m3.B,
		soil_Ca = rw$m3.Ca,
		soil_Cu = rw$m3.Cu,
		soil_Fe = rw$m3.Fe,
		soil_K = rw$m3.K,
		soil_Mg = rw$m3.Mg,
		soil_Mn = rw$m3.Mn,
		soil_Na = rw$m3.Na,
		soil_P = rw$m3.P,
		soil_S = rw$m3.S,
		soil_Zn = rw$m3.Zn,
		soil_ex_acidity = rw$m3.Hp,
		soil_PSI = rw$PSI,
		soil_Na_exch = rw$ExNa,
		soil_Ca_exch = rw$ExCa,
		soil_Mg_exch = rw$ExMg,
		soil_K_exch = rw$ExK,
		soil_clay = rw$psa.c4clay,
		soil_silt = rw$psa.c4silt,
		soil_sand = rw$psa.c4sand,
		soil_C_total = rw$Total_Carbon,
		soil_SOC = rw$Acidified_Carbon,
		# Kandara Total_Nitrogen (0.94-4.72%) is corrupted upstream; set to NA
		soil_N_total = ifelse(rw$Site == "Kandara", NA_real_, rw$Total_Nitrogen * 10000)
	)
	soil_agg <- aggregate(. ~ trial_id, data=soil_df, FUN=function(x) {
		x <- x[!is.na(x)]
		if (length(x) == 0) NA_real_ else mean(x)
	}, na.action=na.pass)

	d <- merge(d, soil_agg, by="trial_id", all.x=TRUE)
	d$depth_top <- ifelse(!is.na(d$soil_pH) | !is.na(d$soil_P), 0, NA_real_)
	d$depth_bottom <- ifelse(!is.na(d$soil_pH) | !is.na(d$soil_P), 20, NA_real_)

	# Fix missing / zero / out-of-country GPS coordinates using site centroids
	geo <- data.frame(
		location = c("Finkolo", "Kandara", "Mbinga", "Nkhata Bay", "Sidindi", "Thuchila", "Kasungu"),
		lat_c = c(11.229, -0.882, -10.935, -11.608, 0.154, -15.888, -12.813),
		lon_c = c(-5.511, 37.025, 34.996, 34.230, 34.389, 35.355, 33.347)
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	bad_geo <- is.na(d$latitude) | is.na(d$longitude) | d$latitude == 0 | d$longitude == 0 |
	           (d$location == "Finkolo" & (d$longitude > 0 | d$latitude < 0))
	d$geo_from_source <- !bad_geo
	d$latitude[bad_geo] <- d$lat_c[bad_geo]
	d$longitude[bad_geo] <- d$lon_c[bad_geo]
	d$lat_c <- d$lon_c <- NULL

	# Fertilizer & amendment rates per Kihara et al. (2016) Table 2 (fixes Nkhata Bay S1 NP/NK swap & NAs)
	d$N_fertilizer <- ifelse(grepl("N", d$treatment), 100, 0)
	d$P_fertilizer <- ifelse(grepl("P", d$treatment), 30, 0)
	d$K_fertilizer <- ifelse(grepl("K", d$treatment), 60, 0)
	d$Ca_fertilizer <- ifelse(d$treatment == "NPK+MN", 10, 0)
	d$Mg_fertilizer <- ifelse(d$treatment == "NPK+MN", 5, 0)
	d$S_fertilizer <- ifelse(d$treatment == "NPK+MN", 5, 0)
	d$Zn_fertilizer <- ifelse(d$treatment == "NPK+MN", 3, 0)
	d$lime <- ifelse(d$treatment == "NPK+Lime", 500, 0)
	d$lime_used <- d$treatment == "NPK+Lime"
	d$OM_amount <- ifelse(d$treatment == "NPK+Manure", 10000, 0)
	d$OM_used <- d$treatment == "NPK+Manure"
	d$OM_type <- ifelse(d$treatment == "NPK+Manure", "farmyard manure", NA_character_)
	d$fertilizer_used <- d$treatment != "Control"

	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	# the spacing of sorghum (Koloko and Kontela) is not known
	d$row_spacing <- ifelse(d$crop == "maize", 75, NA)
	d$plant_spacing <- ifelse(d$crop == "maize", 25, NA)
	d$yield_part <- "grain"
	d$yield_moisture <- 0

	# site-seasons that have their own dataset; found by site, season, treatment and yield
	own <- c(Kasungu_first="0923", Kiberashi_first="1135", Koloko_first="1154", Kontela_first="1219", `Nkhata Bay_second`="1355",
		Pampaida_first="1415", Sidindi_first="1446", Thuchila_first="1514", Thuchila_second="1554")
	own <- unname(own[paste(d$location, d$season, sep="_")])
	d$duplicate_of <- ifelse(is.na(own), NA, paste0("doi_10.25502_20180814_", own, "_HJ"))
	# these two fields are not in 1514_HJ
	d$duplicate_of[d$trial_id %in% c("Thuc2009062", "Thuc2009151")] <- NA

	soilmeta <- data.frame(variable = "soil_P", method = "Mehlich3")

	# means of the replicates are in three compilations; found by field, treatment and yield
	trial <- substr(d$trial_id, 1, 8)
	main <- d$treatment %in% c("Control", "NPK", "NP", "NK", "PK")
	d$duplicate_in <- paste(
		ifelse(!(trial %in% c("Fink2012", "Thuc2009")), "doi_10.7910_DVN_GXUNAZ", ""),
		ifelse(main & !(d$location %in% c("Kandara", "Koloko", "Kontela")), "doi_10.7910_DVN_UNLRGC", ""),
		ifelse((d$treatment %in% c("Control", "NPK", "NPK+MN")) &
			(trial %in% c("Kasu2011", "Kibe2010", "Kolo2009", "Kont2009", "Mbin2010", "Nkha2010", "Pamp2010", "Sidi10SR", "Thuc2010")), "doi_10.7910_DVN_8AJQJJ", ""),
		sep=";")
	d$duplicate_in <- gsub("^;+|;+$", "", gsub(";+", ";", d$duplicate_in))
	d$duplicate_in[d$duplicate_in == ""] <- NA

	carobiner::write_files(path, meta, d, var_meta=soilmeta, issues=issues, notes=notes)
}
