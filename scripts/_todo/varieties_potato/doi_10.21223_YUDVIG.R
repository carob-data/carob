# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pvy_marker: KASP SNP marker genotype (snpST0052) linked to PVY resistance (A:A, G:A, G:G, ?, Uncallable).
# pvy_resistance: PVY resistance classification from marker screening (R = resistant, B = blank, ? = undetermined).
# family_code: CIP breeding family identifier (CIP316394 to CIP316504).
# selected_in_greenhouse: logical flag from OBS3 / Selectos INV 11 indicating clones selected in greenhouse 11.
# rda_family: logical flag from OBS4 / Familias RDA indicating RDA breeding families.
# plant_status: field survival note from OBS1 ("dead" for Tub Muerto Campo).
# tuber_uniformity: uniformity of the tubers in a family (score, 3 to 7 in these data).

carob_script <- function(path) {

"
Dataset for:  Asian table potato early maturing. Observation trials

Evaluation of abiotic stress tolerance in advance potatoes clones of the lowland tropic virus resistant population (LTVR - Cycle 7) under heat conditions
"

issues <- "
	Yield is known for 3,256 of the 15,263 planted clones: 1,857 selected clones and 1,399 clones without tubers. The selected clones are not a random sample.
	Yields of clones are from single plants (0.315 m2); the highest yield is 96.5 t/ha.
	The title has \"Cycle 7\", but the clones are listed as \"Cycle 6\".
	The soil water sensor has 1,008 negative values; set to NA.
"

notes <- "
	There are two types of records: single clones (one plant each; trial_id PTYield012018_CIPHQ) and 111 families (trial_id PTYield012018_CIPHQ_family). The other clones with tubers were harvested in bulk by family. Family yields include the clones that were weighed separately, so do not add these records.
	Family yield is the bulk weight plus the weight of the selected clones, divided by the area that was planted. The weight of the selected clones is from the Fieldbook, as it is wrong in sheet Familias for five families (e.g. 106 instead of 12 kg for CIP316396).
	The 1,387 clones that were not planted are omitted.
	The guano rate is computed from 30 bags of 60 kg on 5724 m2.
	Weather data are aggregated from 30 minutes to 1 hour. PAR is converted from umol m-2 s-1, and wind speed from km/h.
	MISSING: tuber moisture.

	NOT PROCESSED
	01_Data_PTYield012018_CIPHQ.txt: the same data as sheet Fieldbook.
	01_PTYield012018_CIPHQ_VHW_Cycle7.xlsx: skin color of the tubers by family (sheet Familias); number of tubers in a greenhouse and notes on an earlier trial (sheet Genotypes); field map.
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
		response_vars = "yield;tuber_density;pvy_marker;pvy_resistance;tuber_uniformity",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 3.1 Pro; Claude Opus 5.6",
		carob_completion = 95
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
	rfam <- carobiner::read.excel(f, sheet="Familias", na=na_vals)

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

	d1 <- data.frame(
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
		plot_area = plot_area,
		seed_density = as.numeric(r$NTP) * plot_adj,
		tuber_density = as.numeric(r$TNTP) * plot_adj,
		yield = as.numeric(r$TTWP) * plot_adj,
		pvy_marker = clean_chr(rgen$snpST0052[m_gen]),
		pvy_resistance = clean_chr(rgen$PVY[m_gen]),
		selected_in_greenhouse = !is.na(clean_chr(r$OBS3)) & clean_chr(r$OBS3) == "SI",
		rda_family = !is.na(clean_chr(r$OBS4)) & clean_chr(r$OBS4) == "RDA",
		plant_status = pstatus
	)
	if (anyDuplicated(d1$plot_id)) stop("duplicate plot_id")

	# family totals. First the number of clones planted, and the weight of the selected clones by family
	dfam <- data.frame(
		family_code = d1$family_code,
		nplants = 1,
		kg_selected = ifelse(is.na(r$TTWP), 0, as.numeric(r$TTWP))
	)
	dfam <- aggregate(cbind(nplants, kg_selected) ~ family_code, dfam, sum)

	d2 <- data.frame(
		family_code = rfam$Family_Number,
		female_parent = rfam$Female_codename,
		male_parent = rfam$Male_codename,
		kg_other = rfam[["Peso TOTAL"]] - rfam[["Peso Selec (Sin Malla)"]],
		tubers = rfam[["Ntub TOTAL"]],
		harvested = rfam$NPC,
		tuber_uniformity = rfam$T.Unif
	)
	d2 <- merge(d2, dfam, by="family_code", all.x=TRUE)
	d2$plot_area <- d2$nplants * plot_area
	d2$yield <- (d2$kg_other + d2$kg_selected) * 10000 / d2$plot_area
	d2$tuber_density <- d2$tubers * 10000 / d2$plot_area
	d2$plant_density <- d2$harvested * 10000 / d2$plot_area
	d2$seed_density <- plot_adj
	d2$trial_id <- "PTYield012018_CIPHQ_family"
	d2$plot_id <- d2$family_code
	d2$variety <- d2$treatment <- d2$variety_code <- d2$family_code
	d2$variety_type <- "breeding family"
	d2$variety_population <- "LTVR"
	d2$variety_pedigree <- paste(d2$female_parent, d2$male_parent, sep=" x ")
	d2$kg_other <- d2$kg_selected <- d2$tubers <- d2$harvested <- d2$nplants <- NULL

	d <- carobiner::bindr(d1, d2)
	d$crop <- "potato"
	d$country <- "Peru"
	d$adm1 <- "Lima Province"
	d$adm2 <- "Lima"
	d$adm3 <- "La Molina"
	d$location <- "La Molina"
	d$elevation <- 244
	d$latitude <- -12.076289
	d$longitude <- -76.948417
	d$geo_from_source <- TRUE
	d$planting_date <- "2018-01-08"
	d$harvest_date <- "2018-04-23"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	# Minimal explicitly states "under normal irrigation in La Molina - Peru"
	d$irrigated <- TRUE
	d$stress <- "heat"
	# Area_fertilization: 180 kg N, 180 kg P2O5, 160 kg K2O/ha (DAP, KCl, AN; 2 N splits) + 30 x 60 kg guano over 5724.27 m2
	d$fertilizer_used <- TRUE
	d$fertilizer_type <- "DAP;KCl;AN"
	d$fertilizer_amount <- round(391.3043 + 266.6667 + 59.2885 + 272.7273, 1)
	d$N_fertilizer <- 180
	d$P_fertilizer <- round(180 / 2.29, 2)
	d$K_fertilizer <- round(160 / 1.2051, 2)
	d$N_splits <- 2L
	d$OM_used <- TRUE
	d$OM_type <- "guano"
	d$OM_amount <- round(30 * 60 / 5724.27 * 10000, 1)
	d$row_spacing <- 90
	d$plant_spacing <- 35
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE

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
