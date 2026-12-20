# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pvy_marker: KASP SNP marker genotype (snpST0052) linked to PVY resistance (A:A, G:A, G:G, ?, Uncallable).
# pvy_resistance: PVY resistance classification from marker screening (R = resistant, B = blank, ? = undetermined).
# family_code: CIP breeding family identifier (CIP316394 to CIP316504).
# selected_in_greenhouse: logical flag from OBS3 / Selectos INV 11 indicating clones selected in greenhouse 11.
# rda_family: logical flag from OBS4 / Familias RDA indicating RDA breeding families.
# plant_status: field survival note from OBS1 ("dead" for Tub Muerto Campo).

carob_script <- function(path) {

"
Dataset for:  Asian table potato early maturing. Observation trials

Evaluation of abiotic stress tolerance in advance potatoes clones of the lowland tropic virus resistant population (LTVR - Cycle 7) under heat conditions
"

	issues <- "
	Only 3,256 of 15,263 field-planted single-hill clones have individual yield and tuber counts (1,857 selected clones weighed individually; 1,399 clones that failed to tuberize recorded as 0); the remaining 11,993 unselected clones that tuberized were harvested in family bulk (Familias sheet) and have NA yield here, and 14 clones died in the field (OBS1 = \"Muerto\").
	Plot size per single-hill clone is computed from the reported plant and row spacing (0.35 m x 0.90 m = 0.315 m2, matching Installation planting density of 31,746 plants/ha); Installation also lists 144 plants/plot and 15.75 m2 (row/family dimensions) and Area_fertilization lists 666 sub-plots of 24 plants (7.245 m2).
	Because yields are extrapolated from single-plant hills (0.315 m2), maximum fresh tuber yield reaches 96,508 kg/ha (3.04 kg/plant); kept as recorded.
	Weather_data WINDS and GUSTS are recorded in 0.90 km/h HOBO increments (max 14.51 and 29.02) and converted to m/s (/ 3.6); PAR is instantaneous PPFD (umol m-2 s-1, up to 2231.2) and converted to iPAR (J s-1 m-2) via / 4.57 (McCree 1972).
	Weather_data WCONT1 has 1,008 negative readings (-0.1246 to -0.0004) during 2018-01-08 to 2018-01-22 and 2018-04-09 to 2018-04-18 (sensor out of soil / dry-air offset); set to NA before hourly aggregation.
	Dataset description and filename state \"LTVR - Cycle 7\", whereas Material_List_Clones lists \"Cycle 6\" for all clones (and Material_List_Fam lists \"Cycle 7\" for row 1 and \"Cycle 6\" for rows 2-111); kept as recorded in Material_List_Clones.
	"

	notes <- "
	Missing: yield_moisture: dry matter content was not measured.
	01_PTYield012018_CIPHQ_VHW_Cycle7.xlsx is used instead of 01_Data_PTYield012018_CIPHQ.txt because both contain the identical 16,650-row Fieldbook while the workbook also includes Material_List_Clones, PVY_Screen, Genotypes, Area_fertilization, and Weather_data.
	Of 16,650 clones in Fieldbook, 1,387 unplanted clones (1,198 with NTP = 0 / No Sembrado LM and 189 with OBS1 = \"No Sembrado\" / No Sembrado Campo LM) are dropped.
	Area_fertilization specifies 180 kg N, 180 kg P2O5, and 160 kg K2O/ha (DAP, KCl, ammonium nitrate, split at planting and hilling) plus 30 sacks x 60 kg guano over 5,724.27 m2 (3,144.5 kg/ha).
	Weather_data (5,088 30-minute records from 2018-01-08 to 2018-04-23) is aggregated to 2,544 hourly records using aggregate_hourly().
	Minimal and Dataverse describe an observation trial (used for design); Installation lists RCBD with Block_number = 1.
	Not processed: 01_Data_PTYield012018_CIPHQ.txt: tab-delimited export duplicating the Fieldbook sheet.
	Not processed: Familias sheet: family-level bulk harvest totals (111 rows, including non-selected clones bulked by family, tuber uniformity and skin-color proportions, and marker summaries).
	Not processed: Genotypes sheet: mostly duplicates Fieldbook and PVY_Screen; greenhouse tuber count (Ntub_Inv11) and San Ramon pre-trial notes (No Sembrado SR, No Tub en San Ramon) are not field measurements of this trial.
	Not processed: Croquis, Var_List, Material_List_Fam, FAM - NTP, and empty Crop_management / Fieldbook columns (NPE, NPH, TNTPL).
	"

	uri <- "doi:10.21223/YUDVIG"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = "Advancing Achievements in Breeding for Early, Resilient and Nutritious Potato and Sweetpotato",
		design = "observation trial",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;tuber_density;pvy_marker;pvy_resistance",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 3.1 Pro",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "01_PTYield012018_CIPHQ_VHW_Cycle7.xlsx"]
	na_vals <- c("", "NA")
	clean_chr <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x == "NA"] <- NA_character_
		x
	}

	r <- carobiner::read.excel(f, sheet="Fieldbook", na=na_vals, col_types="text")
	rml <- carobiner::read.excel(f, sheet="Material_List_Clones", na=na_vals, col_types="text")
	rgen <- carobiner::read.excel(f, sheet="Genotypes", na=na_vals, col_types="text")

	# keep only clones actually planted in the field (exclude 1,198 NTP = 0 and 189 "No Sembrado")
	obs1 <- clean_chr(r$OBS1)
	keep <- as.integer(r$NTP) == 1L & (is.na(obs1) | obs1 != "No Sembrado")
	r <- r[keep, ]

	m_ml <- match(clean_chr(r$INSTN), clean_chr(rml$Accession_Number))
	m_gen <- match(clean_chr(r$INSTN), clean_chr(rgen$Accession_Number))
	if (any(is.na(m_ml)) || any(is.na(m_gen))) stop("unmatched YUDVIG accessions")

	vcode <- clean_chr(r$INSTN)
	vname <- clean_chr(rml$Accession_code[m_ml])
	vname[is.na(vname)] <- vcode[is.na(vname)]
	fem <- clean_chr(rml$Female_codename[m_ml])
	mal <- clean_chr(rml$Male_codename[m_ml])
	ped <- ifelse(!is.na(fem) & !is.na(mal), paste(fem, mal, sep=" x "), NA_character_)

	obs1_k <- clean_chr(r$OBS1)
	pstatus <- rep(NA_character_, nrow(r))
	pstatus[!is.na(obs1_k) & obs1_k == "Muerto"] <- "dead"

	# single-plant hill area from reported spacing (0.35 m x 0.90 m = 0.315 m2; 31,746.03 plants/ha)
	plot_area <- 0.35 * 0.9
	plot_adj <- 10000 / plot_area

	d <- data.frame(
		trial_id = "PTYield012018_CIPHQ",
		plot_id = clean_chr(r$Plot),
		rep = 1L,
		variety = vname,
		variety_code = vcode,
		family_code = clean_chr(rgen$Family_Number[m_gen]),
		variety_type = "breeding clone",
		variety_population = clean_chr(rml$Population[m_ml]),
		selection_cycle = clean_chr(rml$Cycle[m_ml]),
		female_parent = fem,
		male_parent = mal,
		variety_pedigree = ped,
		treatment = vname,
		crop = "potato",
		country = "Peru",
		adm1 = "Lima Province",
		adm2 = "Lima",
		adm3 = "La Molina",
		location = "La Molina",
		elevation = 244,
		latitude = -12.076289,
		longitude = -76.948417,
		geo_from_source = TRUE,
		planting_date = "2018-01-08",
		harvest_date = "2018-04-23",
		on_farm = FALSE,
		is_survey = FALSE,
		# Minimal explicitly states "under normal irrigation in La Molina - Peru"
		irrigated = TRUE,
		stress = "heat",
		# Area_fertilization: 180 kg N, 180 kg P2O5, 160 kg K2O/ha (DAP, KCl, AN; 2 N splits) + 30 x 60 kg guano over 5724.27 m2
		fertilizer_used = TRUE,
		fertilizer_type = "DAP;KCl;AN",
		fertilizer_amount = round(391.3043 + 266.6667 + 59.2885 + 272.7273, 1),
		N_fertilizer = 180,
		P_fertilizer = round(180 / 2.29, 2),
		K_fertilizer = round(160 / 1.2051, 2),
		N_splits = 2L,
		OM_used = TRUE,
		OM_type = "guano",
		OM_amount = round(30 * 60 / 5724.27 * 10000, 1),
		plot_area = plot_area,
		row_spacing = 90,
		plant_spacing = 35,
		seed_density = as.numeric(r$NTP) * plot_adj,
		tuber_density = as.numeric(r$TNTP) * plot_adj,
		yield_part = "tubers",
		yield = as.numeric(r$TTWP) * plot_adj,
		yield_isfresh = TRUE,
		pvy_marker = clean_chr(rgen$snpST0052[m_gen]),
		pvy_resistance = clean_chr(rgen$PVY[m_gen]),
		selected_in_greenhouse = !is.na(clean_chr(r$OBS3)) & clean_chr(r$OBS3) == "SI",
		rda_family = !is.na(clean_chr(r$OBS4)) & clean_chr(r$OBS4) == "RDA",
		plant_status = pstatus
	)
	if (anyDuplicated(d$plot_id)) stop("duplicate plot_id")

	# --- Weather: 30-minute HOBO records aggregated to hourly ---
	rw <- carobiner::read.excel(f, sheet="Weather_data", na=na_vals, col_types="text")
	dt_str <- paste0(clean_chr(rw$MONTH), "/", clean_chr(rw$DAY), "/", clean_chr(rw$DATE))
	pdt <- as.POSIXct(dt_str, format="%m/%d/%Y %I:%M:%S %p", tz="UTC")
	if (any(is.na(pdt))) stop("YUDVIG weather timestamp parsing error")

	vwc <- as.numeric(rw$WCONT1)
	# negative readings are sensor dry-air/out-of-soil offsets
	vwc[!is.na(vwc) & vwc < 0] <- NA_real_

	wth <- data.frame(
		date = format(pdt, "%Y-%m-%d"),
		time = format(pdt, "%H:%M"),
		prec = as.numeric(rw$RAIN),
		temp = as.numeric(rw$TMEAN),
		rhum = as.numeric(rw$RHMEAN),
		dewp = as.numeric(rw$DEWPT),
		# HOBO PPFD (umol m-2 s-1) -> iPAR (J s-1 m-2) via McCree (1972)
		iPAR = as.numeric(rw$PAR) / 4.57,
		# HOBO wind speed & gusts in km/h (0.90 km/h steps) -> m/s
		wspd = as.numeric(rw$WINDS) / 3.6,
		wgst = as.numeric(rw$GUSTS) / 3.6,
		wdir = as.numeric(rw$WindDir),
		soil_VWC = vwc
	)
	agg_hourly <- carobiner::get_function("aggregate_hourly", path, "weather")
	wth <- agg_hourly(wth)
	wth$country <- "Peru"
	wth$location <- "La Molina"
	wth$latitude <- -12.076289
	wth$longitude <- -76.948417
	wth$elevation <- 244

	carobiner::write_files(path, meta, d, wth=wth, issues = issues, notes = notes)
}
