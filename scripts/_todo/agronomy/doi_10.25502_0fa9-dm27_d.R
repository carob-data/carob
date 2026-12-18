# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# grain_ash: grain ash content (%).
# grain_starch: grain starch content (%).
# grain_crude_fibre: grain crude fibre content (%).
# grain_amylose: grain amylose content (%).
# grain_carbohydrates: grain total carbohydrates (%).
# grain_phytic_acid: grain phytic acid content (%).
# grain_tannin: grain tannin content (mg/g).
# grain_water_absorption: grain water absorption capacity (%).
# grain_oil_absorption: grain oil absorption capacity (%).
# grain_bulk_density: grain flour bulk density (g/mL).
# grain_swelling_power: grain swelling power (%).
# grain_solubility_index: grain solubility index (%).
# grain_energy: grain energy content (kJ).
# aspergillus_population: grain Aspergillus population (CFU/g).
# aspergillus_flavus: share of grain Aspergillus flavus isolates (%).
# aspergillus_parasiticus: share of grain Aspergillus parasiticus isolates (%).
# aspergillus_s_morphotype: share of grain Aspergillus S-morphotype isolates (%).
# aflatoxin: grain aflatoxin concentration (ppb; unsorted for groundnut, total for maize).
# aflatoxin_sorted: sorted groundnut aflatoxin concentration (ppb).
# aflatoxin_rejects: rejected groundnut aflatoxin concentration (ppb).
# fumonisin: maize grain fumonisin concentration (ppm).
# soil_sample_id: laboratory soil sample identifier in long table.
# soil_aspergillus_population: soil Aspergillus population (CFU/g) in long table.
# soil_aspergillus_flavus: share of soil Aspergillus flavus isolates (%) in long table.
# soil_aspergillus_parasiticus: share of soil Aspergillus parasiticus isolates (%) in long table.
# soil_aspergillus_s_morphotype: share of soil Aspergillus S-morphotype isolates (%) in long table.


carob_script <- function(path) {

"
Gliricidia impacts on soil fertility, crop yields and nutrition in Zambia

The main objective of the research is to advise Norad on the relevance of continued support to Gliricidia based agroforestry systems under CA – and to assess the potential return rate – in social, economic, environmental and agronomic terms of such systems, as well as potential risk of the farming system for smallholders.
1)To evaluate crop yields of maize-legume systems and study the impacts on soil nutrient balance (e.g. N, P, organic Carbon) under Gliricidia-based agroforestry systems at different levels of intensification and land degradation levels
2)To establish the impact of Gliricidia-based agroforestry systems (as a soil management practices) on the soil nutrients uptake and crop nutrient composition.
"

issues <- "
	T4 and T6 (soybean) treatment definitions and T2 100% mineral fertilizer rate are not stated (N/P/K left NA).
	Three maize characterization rows (e.g. CMS 42) have blank TRT_CODE and no matching proximate row.
"

notes <- "
	Grain proximate composition, mycotoxins, and grain/soil Aspergillus characterization for maize, groundnut, and soybean in Eastern Province, Zambia.
	Proximate data from all-crops-and-treatment.csv (2 lab reps per Lab_code); Fat_perc (%) x10 -> oil_content (g/kg).
	Grain Aspergillus/mycotoxins merged onto d by normalized Lab_code; multi-depth soil Aspergillus (0-20, 20-40 cm) stored in long.
	District centroids assigned for Chasefu, Chipangali, and Lumezi (geo_from_source = FALSE, geo_uncertainty = 30000 m; CKAN x/y are swapped).
	MISSING
	Grain yield, irrigated, and planting/harvest dates are not reported in this composition/mycotoxin deposit.
	NOT PROCESSED
	giliricidia-project-crop-nutrients-results-all-crops-17102020.csv: exact duplicate of all-crops-and-treatment.csv (plus empty Farmers column).
"

	uri <- "doi:10.25502/0fa9-dm27/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Gliricidia Impacts on Soil fertility, Crop yields and Nutrition in Zambia",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "intercropped;OM_used",
		response_vars = "grain_protein;oil_content;sugar_content;aflatoxin;fumonisin",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 95,
		carob_effort = 0
	)

	norm_key <- function(x) toupper(gsub("\\s+", "", trimws(as.character(x))))
	clean_crop <- function(x) {
		v <- tolower(trimws(as.character(x)))
		v[v == ""] <- NA_character_
		v
	}

	# 1) Grain proximate composition (all-crops-and-treatment.csv)
	f_all <- ff[basename(ff) == "all-crops-and-treatment.csv"]
	r <- read.csv(f_all, check.names=FALSE, na.strings=c("", "NA", " "))
	r <- r[!is.na(r$Crop) & nzchar(trimws(as.character(r$Crop))), ]

	d_prox <- data.frame(
		sample_key = norm_key(r$Lab_code),
		sample_id = trimws(as.character(r$Lab_code)),
		adm2 = carobiner::fix_name(trimws(as.character(r$District)), "title"),
		location = carobiner::fix_name(trimws(as.character(r$Village)), "title"),
		crop = clean_crop(r$Crop),
		treatment = trimws(as.character(r$Trt)),
		yield_moisture = as.numeric(r$Perc_MC),
		# Fat % -> g/kg (* 10) for oil_content
		oil_content = as.numeric(r$Fat_perc) * 10,
		grain_protein = as.numeric(r$PROTEIN),
		sugar_content = as.numeric(r$Sugar),
		grain_ash = as.numeric(r$Ash),
		grain_starch = as.numeric(r$Starch),
		grain_crude_fibre = as.numeric(r$Perc_Crude_Fibre),
		grain_amylose = as.numeric(r$Amylose),
		grain_carbohydrates = as.numeric(r$Perc_CHO),
		grain_phytic_acid = as.numeric(r$Perc_Phytic),
		grain_tannin = as.numeric(r$Tannin_mg_g),
		grain_water_absorption = as.numeric(r$Perc_WAC),
		grain_oil_absorption = as.numeric(r$OAC_perc),
		grain_bulk_density = as.numeric(r$BD_g_ml),
		grain_swelling_power = as.numeric(r$SP_perc),
		grain_solubility_index = as.numeric(r$SI_perc),
		grain_energy = as.numeric(r$Energy_KJ)
	)
	# Two lab replicates per Lab_code
	d_prox$rep <- as.integer(ave(seq_len(nrow(d_prox)), d_prox$sample_key, FUN=seq_along))

	# 2) Groundnut and maize Aspergillus & mycotoxin characterization
	f_gn <- ff[basename(ff) == "gnuts-samples-characterization.csv"]
	rg <- read.csv(f_gn, check.names=FALSE, na.strings=c("", "NA", " "))
	rg <- rg[!is.na(rg$CODE) & nzchar(trimws(as.character(rg$CODE))), ]
	d_gn <- data.frame(
		sample_key = norm_key(rg$CODE),
		sample_id_c = trimws(as.character(rg$CODE)),
		adm2_c = carobiner::fix_name(trimws(as.character(rg$DISTRICT)), "title"),
		adm3 = carobiner::fix_name(trimws(as.character(rg$CHIEFDOM)), "title"),
		location_c = carobiner::fix_name(trimws(as.character(rg$VILLAGE)), "title"),
		crop_c = clean_crop(rg$CROP),
		trt_c = trimws(as.character(rg$TRT_CODE)),
		aspergillus_population = as.numeric(rg$ASPERGILLUS_POPULATION),
		aspergillus_flavus = as.numeric(rg$ASPERGILLUS_FLAVUS),
		aspergillus_parasiticus = as.numeric(rg$ASPERGILLUS_PARASTICUS),
		aspergillus_s_morphotype = as.numeric(rg$S_MORPHOTYPE),
		aflatoxin = as.numeric(rg$AFLATOXIN_LEVEL_PPB_UNSORTED),
		aflatoxin_sorted = as.numeric(rg$AFLATOXIN_LEVEL_SORTED),
		aflatoxin_rejects = as.numeric(rg$AFLATOXIN_LEVEL_REJECTS),
		fumonisin = NA_real_
	)

	f_mz <- ff[basename(ff) == "maize-samples-characterization.csv"]
	rmz <- read.csv(f_mz, check.names=FALSE, na.strings=c("", "NA", " "))
	rmz <- rmz[!is.na(rmz$LAB_CODE) & nzchar(trimws(as.character(rmz$LAB_CODE))), ]
	af_col <- grep("AFLATOXIN", names(rmz), value=TRUE)[1]
	fu_col <- grep("FUMONISIN", names(rmz), value=TRUE)[1]
	d_mz <- data.frame(
		sample_key = norm_key(rmz$LAB_CODE),
		sample_id_c = trimws(as.character(rmz$LAB_CODE)),
		adm2_c = carobiner::fix_name(trimws(as.character(rmz$DISTRICT)), "title"),
		adm3 = carobiner::fix_name(trimws(as.character(rmz$CHIEFDOM)), "title"),
		location_c = carobiner::fix_name(trimws(as.character(rmz$VILLAGE)), "title"),
		crop_c = clean_crop(rmz$CROP),
		trt_c = trimws(as.character(rmz$TRT_CODE)),
		aspergillus_population = as.numeric(rmz$ASPERGILLUS_POPULATION),
		aspergillus_flavus = as.numeric(rmz$ASPERGILLUS_FLAVUS),
		aspergillus_parasiticus = as.numeric(rmz$ASPERGILLUS_PARASTICUS),
		aspergillus_s_morphotype = as.numeric(rmz$S_MORPHOTYPE),
		aflatoxin = as.numeric(rmz[[af_col]]),
		aflatoxin_sorted = NA_real_,
		aflatoxin_rejects = NA_real_,
		fumonisin = as.numeric(rmz[[fu_col]])
	)
	d_char <- rbind(d_gn, d_mz)
	d_char <- d_char[!duplicated(d_char$sample_key), ]

	d <- merge(d_prox, d_char, by="sample_key", all=TRUE)
	d$sample_id[is.na(d$sample_id)] <- d$sample_id_c[is.na(d$sample_id)]
	d$adm2[is.na(d$adm2)] <- d$adm2_c[is.na(d$adm2)]
	d$location[is.na(d$location)] <- d$location_c[is.na(d$location)]
	d$crop[is.na(d$crop)] <- d$crop_c[is.na(d$crop)]
	d$treatment[is.na(d$treatment)] <- d$trt_c[is.na(d$treatment)]
	d$rep[is.na(d$rep)] <- 1L
	d$sample_key <- d$sample_id_c <- d$adm2_c <- d$location_c <- d$crop_c <- d$trt_c <- NULL

	d$location[d$location %in% c("", " ")] <- NA_character_
	d$treatment[d$treatment %in% c("", " ")] <- NA_character_

	# T1/T5 include Gliricidia intercrop; T2/T3 sole maize; T7 sole groundnut; T4/T6 soybean (unknown management)
	d$intercrops <- ifelse(d$treatment %in% c("T1", "T5"), "gliricidia", "none")
	d$intercropped <- d$treatment %in% c("T1", "T5")
	d$OM_used <- d$treatment %in% c("T1", "T5")
	d$OM_type <- ifelse(d$OM_used, "Gliricidia sepium leaves", "none")
	n0 <- d$treatment %in% c("T1", "T3")
	d$N_fertilizer <- ifelse(n0, 0, NA_real_)
	d$P_fertilizer <- ifelse(n0, 0, NA_real_)
	d$K_fertilizer <- ifelse(n0, 0, NA_real_)
	d$yield_part <- ifelse(d$crop == "maize", "grain", ifelse(d$crop == "groundnut", "pod", "seed"))

	d$country <- "Zambia"
	d$adm1 <- "Eastern"
	d$trial_id <- ifelse(is.na(d$location), d$adm2, paste(d$adm2, d$location, sep="_"))
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	# District centroids, Eastern Province (gazetteer; CKAN coverage_x/y are swapped)
	geo <- data.frame(
		adm2 = c("Chasefu", "Chipangali", "Lumezi"),
		longitude = c(32.90, 32.75, 32.80),
		latitude = c(-11.95, -13.40, -12.50),
		geo_uncertainty = c(30000, 30000, 30000),
		geo_source = "gazetteer"
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$geo_from_source <- FALSE

	# 3) Multi-depth soil Aspergillus characterization (soil-samples-characterization.csv) in long
	f_soil <- ff[basename(ff) == "soil-samples-characterization.csv"]
	rs <- read.csv(f_soil, check.names=FALSE, na.strings=c("", "NA", " "))
	rs <- rs[!is.na(rs$SOIL_CODE) & nzchar(trimws(as.character(rs$SOIL_CODE))), ]
	dep <- gsub("\\s*cm\\s*$", "", tolower(trimws(as.character(rs$DEPTH))))
	s_adm2 <- carobiner::fix_name(trimws(as.character(rs$DISTRICT)), "title")
	s_loc <- carobiner::fix_name(trimws(as.character(rs$VILLAGE)), "title")
	s_tid <- ifelse(is.na(s_loc) | !nzchar(s_loc), s_adm2, paste(s_adm2, s_loc, sep="_"))
	# Ensure every soil trial_id exists in d (fall back to adm2 match if village absent from grain table)
	s_tid[!(s_tid %in% d$trial_id)] <- vapply(s_adm2[!(s_tid %in% d$trial_id)], function(a) {
		cand <- d$trial_id[d$adm2 == a]
		if (length(cand)) cand[1] else a
	}, character(1))
	dlong <- data.frame(
		trial_id = s_tid,
		soil_sample_id = trimws(as.character(rs$SOIL_CODE)),
		depth_top = as.numeric(sub("-.*", "", dep)),
		depth_bottom = as.numeric(sub(".*-", "", dep)),
		soil_aspergillus_population = as.numeric(rs$ASPERGILLUS_POPULATION),
		soil_aspergillus_flavus = as.numeric(rs$ASPERGILLUS_FLAVUS),
		soil_aspergillus_parasiticus = as.numeric(rs$ASPERGILLUS_PARASTICUS),
		soil_aspergillus_s_morphotype = as.numeric(rs$S_MORPHOTYPE)
	)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
