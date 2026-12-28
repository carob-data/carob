# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Estimates of crop nitrogen (N) uptake and offtake are critical in estimating N balances, N use efficiencies and potential losses to the environment. Calculation of crop N uptake and offtake requires estimates of crop product yield (e.g. grain or beans) and crop residue yield (e.g. straw or stover) and the N concentration of both components. Yields of crop products are often reasonably well known, but those of crop residues are not. While the harvest index (HI) can be used to interpolate the quantity of crop residue from available data on crop product yields, harvest indices are known to vary across locations, as do N concentrations of residues and crop products. The increasing availability of crop data and advanced statistical and machine learning methods present us with an opportunity to move towards more locally relevant estimates of crop harvest index and N concentrations using more readily available data. This dataset includes maize field experiment data. It is a culmination of summary statistic data collected from the literature as well as raw data requested from various researchers and organisations from around the world. These data will enable more locally relevant estimates of crop nutrient offtake, nutrient balances and nutrient use efficiency at national, regional or global levels, as part of strategies towards more sustainable nutrient management."

issues <- "
	Many literature compilation records lack N, P, or K fertilizer rates (405-911 NAs); kept as NA.
	25 records have missing yield (CPY) but carry measured grain_N or residue_N; kept.
	Some low grain_N (<3 mg/g) and residue_N (<0.5 mg/g) values fall below terminag bounds; kept as reported.
	The yields are dry, and lower than the fresh yields in doi:10.5061/dryad.djh9w0w4m.
"

notes <- "
	CPY (Mg DM/ha) x1000 to kg/ha with yield_moisture = 0; HI x100 to %; CPN and CRN (%) x10 to mg/g; FN/FP/FK (kg/m2) x10000 to kg/ha.
	Dropped 1470 rows lacking all measured outcomes (CPY, HI, CPN, CRN); Ypot (modelled yield potential) omitted.
	Corrected swapped/sign-flipped coordinates and estimated missing/erroneous coordinates for Tai, Bihar, Chowk Azam, Margues, Begusarai, Bukidnon, and Maslug (geo_from_source = FALSE).
	MISSING: planting_date and harvest_date are not reported in the compilation.
	NOT PROCESSED: Ypot (modelled yield potential), Replicate_n, and Number_years_data (summary metadata).
	duplicate_of: 1076 records of Wortmann et al 2009 (Nebraska) are also in doi:10.5061/dryad.p30c6, that has the treatments.
	duplicate_of: 1670 records of 86 papers are also in doi:10.5061/dryad.djh9w0w4m, a compilation with more crops and variables.
	duplicate_in: 25 records from Kenya are also in doi:10.7910/DVN/OTFXKE, a compilation that took 25 records from this dataset.
"

	uri <- "doi:10.5061/dryad.j3tx95xhc"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=NA,
		publication = "doi:10.1016/j.fcr.2022.108578",
		data_organization = "WUR;APNI;IFA",
		related_to = "overlaps:doi_10.5061_dryad.p30c6;overlaps:doi_10.5061_dryad.djh9w0w4m;overlaps:doi_10.7910_DVN_OTFXKE",
		carob_contributor = "Cedric Ngakou",
		carob_effort = NA,
		carob_date = "2023-03-08",
		data_type = "compilation",
		project = NA,
		response_vars = "yield;harvest_index;grain_N;residue_N",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer"
	)

	f1 <- ff[basename(ff) == "MAIZE_DATA_HI_CPN_CRN_FIELD_CROPS_RESEARCH_2022.csv"][1]
	f2 <- ff[basename(ff) == "DATA_ID_MAIZE_DATA_HI_CPN_CRN_FIELD_CROPS_RESEARCH_2022.csv"][1]

	r1 <- read.csv(f1, fileEncoding="latin1")
	r2 <- read.csv(f2, fileEncoding="latin1")
	r <- merge(r1, r2, by="Data_id")

	d <- data.frame(
		reference = r$Publication,
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = r$Water_regime == "Irrigated",
		trial_id = paste0("lud_", as.integer(as.factor(paste(r$Publication, r$Country, r$Region_province, r$Site, r$Trial)))),
		rep = as.integer(r$Replicate),
		country = r$Country,
		location = carobiner::fix_name(r$Site, "title"),
		adm1 = carobiner::fix_name(r$Region_province, "title"),
		longitude = r$GPS_long_DD,
		latitude = r$GPS_lat_DD,
		geo_from_source = TRUE,
		crop = tolower(r$Crop),
		# Converting from kg/m2 to kg/ha
		N_fertilizer = r$FN * 10000,
		P_fertilizer = r$FP * 10000,
		K_fertilizer = r$FK * 10000,
		# Mg DM/ha to kg/ha (dry matter, 0% moisture)
		yield = r$CPY * 1000,
		yield_part = "grain",
		yield_moisture = 0,
		harvest_index = r$HI * 100, # proportion to %
		grain_N = r$CPN * 10, # % to mg/g
		residue_N = r$CRN * 10 # % to mg/g
	)

	d$country[d$country == "Côte d\u0092Ivoire"] <- "Côte d'Ivoire"

	# Fertilizer type unspecified in compilation; set "none" where all applied rates are 0
	all_zero <- !is.na(d$N_fertilizer) & !is.na(d$P_fertilizer) & !is.na(d$K_fertilizer) &
		d$N_fertilizer == 0 & d$P_fertilizer == 0 & d$K_fertilizer == 0
	any_pos <- (!is.na(d$N_fertilizer) & d$N_fertilizer > 0) |
		(!is.na(d$P_fertilizer) & d$P_fertilizer > 0) |
		(!is.na(d$K_fertilizer) & d$K_fertilizer > 0)
	d$fertilizer_type <- ifelse(all_zero, "none", ifelse(any_pos, "unknown", NA_character_))

	i <- which(is.na(d$reference) & d$adm1 == "Veracruz")
	d$longitude[i] <- -d$longitude[i]

	i <- which(d$reference == "Khalafi et al 2021" & d$country == "Iran" & d$adm1 == "Khuzestan")
	temp <- d$longitude[i]
	d$longitude[i] <- d$latitude[i]
	d$latitude[i] <- temp

	i <- which(d$reference == "Van Reuler Janssen 1996")
	# Tai, Cote d'Ivoire
	d$longitude[i] <- -7.4669
	d$latitude[i] <- 5.8721
	d$geo_from_source[i] <- FALSE

	i <- which(d$adm1 == "Bihar" & d$longitude < 1)
	d$longitude[i] <- 86
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "India" & d$location == "Chowk Azam")
	d$country[i] <- "Pakistan"
	d$latitude[i] <- 31.2
	d$geo_from_source[i] <- FALSE

	i <- which(d$country == "India" & d$location == "Multan")
	d$country[i] <- "Pakistan"

	i <- which(d$reference == "Setiyono et al 2010" & d$country == "Ethiopia" & d$longitude < 10)
	temp <- d$longitude[i]
	d$longitude[i] <- d$latitude[i]
	d$latitude[i] <- temp

	i <- which(d$reference == "Setiyono et al 2010" & d$adm1 == "Maguindanao" & d$location == "Margues")
	d$longitude[i] <- 124.3
	d$latitude[i] <- 7.136
	d$geo_from_source[i] <- FALSE

	i <- which(d$reference == "Setiyono et al 2010" & d$adm1 == "Bihar" & d$location == "Begusarai" & d$longitude > 94)
	d$longitude[i] <- 86.14
	d$geo_from_source[i] <- FALSE

	i <- which(d$reference == "Setiyono et al 2010" & d$adm1 == "Bukidnon" & d$location == "Crossing Poblacion")
	d$longitude[i] <- 124.80
	d$latitude[i] <- 8.32
	d$geo_from_source[i] <- FALSE
	i <- which(d$reference == "Setiyono et al 2010" & d$adm1 == "Bukidnon" & d$location == "Sta. Ana")
	d$longitude[i] <- 124.805
	d$latitude[i] <- 8.538
	d$geo_from_source[i] <- FALSE
	i <- which(d$reference == "Setiyono et al 2010" & d$adm1 == "Bukidnon" & d$location == "Kisolon")
	d$longitude[i] <- 124.974
	d$latitude[i] <- 8.334
	d$geo_from_source[i] <- FALSE
	i <- which(d$reference == "Setiyono et al 2010" & d$adm1 == "Bukidnon" & d$location == "Calatcat")
	d$longitude[i] <- 124.476
	d$latitude[i] <- 8.554
	d$geo_from_source[i] <- FALSE
	i <- which(d$reference == "Setiyono et al 2010" & d$adm1 == "Leyte" & d$location == "Maslug")
	d$longitude[i] <- 124.7697
	d$latitude[i] <- 10.5786
	d$geo_from_source[i] <- FALSE

	# Keep rows with at least one measured response (yield, HI, grain_N, or residue_N)
	d <- d[!is.na(d$yield) | !is.na(d$harvest_index) | !is.na(d$grain_N) | !is.na(d$residue_N), ]
	d <- unique(d)

	# records that are also in other datasets; found by paper and yield. These papers are not in djh9w0w4m
	not_in_djh9 <- c("Anbessa et al 2021", "Madagoudra et al 2021", "Salvagiotti et al 2017", "Simic et al 2020",
		"Tamindic et al 2021", "Wortmann et al 2009")
	d$duplicate_of <- ifelse(is.na(d$reference) | (d$reference %in% not_in_djh9) | grepl("^Unpublished", d$reference), NA, "doi_10.5061_dryad.djh9w0w4m")
	# the trials in Nebraska, except in Lincoln and Pierce, are in p30c6
	i <- (d$reference %in% "Wortmann et al 2009") & (d$adm1 %in% "Nebraska") & !(d$location %in% c("Lincoln", "Pierce"))
	d$duplicate_of[i] <- "doi_10.5061_dryad.p30c6"
	# the records from Kenya are also in the compilation OTFXKE, that was partly made from Carob
	d$duplicate_in <- ifelse(d$country %in% "Kenya", "doi_10.7910_DVN_OTFXKE", NA)

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
}
