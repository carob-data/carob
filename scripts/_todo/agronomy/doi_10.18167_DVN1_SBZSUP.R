# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_id: plant code in the survey (e.g. C1, E1, I1, J1, MP1, UP1, V1)
# tissue: plant tissue sampled (or "strain isolated from symptomatic tissues")
# suspected_disease: disease suspected from field symptoms (as coded, including Foc VCG codes and ambiguous diagnoses)
# suspected_pathogen: pathogen suspected from field symptoms (or "none" for negative controls)
# lamp_extraction: DNA extraction method used for the LAMP assay
# lamp_assay: LAMP assay protocol/primer set used
# lamp_date: date the LAMP assay was performed (YYYY-MM-DD)
# lamp_result: qualitative LAMP result (positive, negative, or doubtful)
# lamp_ttr: LAMP time-to-result (minutes; negative sentinel = 31 or 32)
# ref_method_type: reference diagnostic method type (PCR or qPCR)
# ref_method: reference PCR/qPCR protocol citation
# ref_extraction: DNA extraction method used for the reference assay
# ref_date: date the reference PCR/qPCR assay was performed (YYYY-MM-DD)
# ref_result: qualitative reference PCR/qPCR result (positive or negative)
# qpcr_ct: qPCR cycle threshold (Ct; negative sentinel = 36 or 41)
# remarks: additional assay/sample notes from the source Remarks column

## NEW VALUES
# disease: banana blood disease (vascular wilt caused by Ralstonia syzygii subsp. celebesensis)
# disease: banana xanthomonas wilt (bacterial wilt caused by Xanthomonas vasicola pv. musacearum)
# disease: moko disease (bacterial wilt caused by Ralstonia solanacearum)
# pathogen: Fusarium oxysporum f. sp. cubense (causal agent of banana fusarium wilt)
# pathogen: Ralstonia syzygii subsp. celebesensis (causal agent of banana blood disease)
# pathogen: Xanthomonas vasicola pv. musacearum (causal agent of banana xanthomonas wilt)


carob_script <- function(path) {

"
Multi-country field data from the INDICANTS project from 2022 to 2024

These data were collected as part of the INDICANTS project, which received funding from the European Union's Horizon 2020 research and innovation programme under grant agreement No. 890856. The project aimed to develop point-of-care LAMP (Loop-mediated isothermal amplification) assays for field diagnosis of four vascular banana diseases: Fusarium wilt, caused by Fusarium oxysporum f. sp. cubense (Foc); Moko disease and banana blood disease (BDB), caused by Ralstonia solanacearum and Ralstonia syzygii subsp. celebesensis, respectively; Xanthomonas wilt of banana (BXW), caused by Xanthomonas vasicola pv. musacearum. The four LAMP protocols have been validated on field samples. MOKO disease was diagnosed by a MOKO duplex-LAMP in Jamaica and from DNA samples supplied by Ecuador. Missions in Mozambique and Indonesia have been carried out for FocTR4 LAMP, in Uganda for BXW-LAMP, Indonesia for BDB-LAMP. Samples collected in banana plantations were directly tested by LAMP in the field or in non-laboratory environment after a simplified extraction method. Reference PCR/qPCR detection were carried out by the local partners in their laboratory to compare the results. Additionally, samples from Vietnam and Comoros have been collected by the Stellenbosch University in collaboration with local partners. Stellenbosch University determined the Vegetative Compatibility Group (VCG) of the isolated fungi, and performed both LAMP and qPCR on the samples. This table includes data for all countries on banana cultivars, their locations, the tissues sampled, and the results of LAMP and PCR/qPCR tests performed on the banana samples.
"

	issues <- "
	Consider moving this script from agronomy to pest_disease or survey (banana disease diagnostic survey).
	Mozambique Jacaranda_farm placed at Fazenda Rio Monapo (Monapo district), though Jacaranda also operates in Erati district.
	Source date/assay anomalies kept verbatim: LAMP_date precedes Date on MP4 (18 rows) and 4 Indonesian rows; Indonesia qPCR dates in Oct 2025; I15.1 negative Ct = 41 vs 36.
	LAMP TTR/result conflicts kept verbatim: 4 positive rows with TTR = 31; Indonesia 24.1 negative with TTR = 32; Mozambique Pl4mac2 negative with TTR = 29.25.
	Cross-row conflicts in raw data: Indonesia I25/25.5 Date (used 2023-10-25), I11/11.7 Tissue (used peduncle); Uganda UP5 records two varieties across samples.
"

	notes <- "
	Multi-country banana vascular disease diagnostic survey (INDICANTS project, 2022-2024; Robene et al. 2026); 203 samples in d, 370 assays in long.
	Assigned subdistrict/canton/parish/campus coordinates (geo_from_source = FALSE) because none are in data or paper.
	Fixed Hanoi encoding corruption and Rasltonia_solanacearum typo; generic variety descriptors moved to variety_type or crop (plantain).
	Negative LAMP TTR = 31 and qPCR Ct = 36/41 sentinels kept verbatim per README; Jamaica UWI_Mona controls have on_farm = FALSE.
	MISSING
	Collection date for Comoros (8) and Vietnam (8); yield, fertilizer, irrigation, planting_date, harvest_date (diagnostic survey).
"

	uri <- "doi:10.18167/DVN1/SBZSUP"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD;SUN",
		publication = "doi:10.1371/journal.pone.0337387",
		project = "INDICANTS",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "lamp_result;lamp_ttr;ref_result;qpcr_ct",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 100,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Multi_country_field_data.csv"]
	r <- read.csv(f, na.strings=c("NA", ""), check.names=FALSE, fileEncoding="UTF-8")
	names(r) <- trimws(names(r))

	trim_clean <- function(x) {
		x <- trimws(as.character(x))
		x[x == ""] <- NA_character_
		x
	}

	country <- trim_clean(r$Country)
	raw_loc <- trim_clean(r$Location)
	# Fix corrupted UTF-8 replacement character in "Hano\ufffd" (JSON metadata: "Hanoi")
	raw_loc[grepl("^Hano", raw_loc)] <- "Hanoi"

	plant <- trim_clean(r$Plant)
	sample_id <- trim_clean(r$Sample_name)
	plot_id <- trim_clean(r$Plot)
	date_col <- as.character(as.Date(trim_clean(r$Date), "%d/%m/%Y"))
	# Indonesia I25 / 25.5 has a single row with 2023-10-29 (after LAMP_date 2023-10-26) vs 2023-10-25 on other rows
	date_col[plant == "I25" & sample_id == "25.5" & date_col == "2023-10-29"] <- "2023-10-25"

	# Normalize variety names and move generic descriptors to crop / variety_type
	raw_var <- trim_clean(r$Variety)
	crop <- ifelse(!is.na(raw_var) & raw_var == "Plantain", "plantain", "banana")
	variety <- gsub("_", " ", raw_var)
	variety[variety == "Ambon hijau"] <- "Ambon Hijau"
	variety[variety %in% c("Cooking type", "Landrace/cooking type", "Plantain", "Musa")] <- NA_character_

	variety_type <- rep(NA_character_, nrow(r))
	variety_type[raw_var == "Cooking_type"] <- "cooking"
	variety_type[raw_var == "Landrace/cooking_type"] <- "landrace; cooking"
	# Remarks column notes Ambon_hijau is "local cavendish"
	variety_type[raw_var == "Ambon_hijau"] <- "local"

	# Normalize tissue type (case, underscores, and French spelling "peduncule" -> "peduncle")
	tissue <- tolower(gsub("_", " ", trim_clean(r$Tissue_type)))
	tissue[tissue == "peduncule"] <- "peduncle"
	# Indonesia I11 / 11.7 is recorded as "Pseudostem" on 1 row vs "peduncle" on 2 rows (11.5 is already pseudostem)
	tissue[plant == "I11" & sample_id == "11.7"] <- "peduncle"

	# Normalize suspected disease and suspected pathogen (field symptom-based)
	sus_dis <- trim_clean(r$Suspected_disease)
	sus_dis[tolower(sus_dis) == "control"] <- "control"
	sus_dis[tolower(sus_dis) == "healthy"] <- "healthy"
	# Indonesia I32 / 32.1 has "Healthy" on 2 rows and "CONTROL" on 1 row (all Negative_control)
	sus_dis[plant == "I32" & sample_id == "32.1"] <- "control"

	sus_path <- trim_clean(r$Suspected_pathogen)
	sus_path_map <- c(
		"Fusarium_oxysporum_f.sp.cubense" = "Fusarium oxysporum f. sp. cubense",
		"Ralstonia_syzygii_subsp.celebesensis" = "Ralstonia syzygii subsp. celebesensis",
		"Rasltonia_solanacearum" = "Ralstonia solanacearum",
		"Xanthomonas_vasicola_pv.musacearum" = "Xanthomonas vasicola pv. musacearum",
		"Negative_control" = "none"
	)
	sus_path <- unname(sus_path_map[sus_path])

	stress <- rep(NA_character_, nrow(r))
	stress[sus_dis %in% c("healthy", "control")] <- "none"
	stress[sus_dis %in% c("BBD", "BXW", "MOKO", "Foc_VCG0124/5/22", "FocTR4_VCG01213/16_VCG 0121", "FocTR4_or_BBD")] <- "disease"
	stress[sus_dis %in% c("FocTR4_or_Borer", "Borer_or_TR4_or_BBD")] <- "disease;pests"

	# Sample-level wide table (one row per unique Country x Plant x Sample_name = 203 samples)
	skey <- paste(country, plant, sample_id, sep = "|")
	first_idx <- !duplicated(skey)

	d <- data.frame(
		record_id = seq_len(sum(first_idx)),
		country = country[first_idx],
		raw_loc = raw_loc[first_idx],
		plot_id = plot_id[first_idx],
		plant_id = plant[first_idx],
		sample_id = sample_id[first_idx],
		date = date_col[first_idx],
		crop = crop[first_idx],
		variety = variety[first_idx],
		variety_type = variety_type[first_idx],
		tissue = tissue[first_idx],
		suspected_disease = sus_dis[first_idx],
		suspected_pathogen = sus_path[first_idx],
		stress = stress[first_idx],
		on_farm = raw_loc[first_idx] != "UWI_Mona",
		is_survey = TRUE
	)

	# Estimated coordinates and GADM administrative divisions (no coordinates in data or publication)
	# Mozambique Jacaranda_farm placed at Fazenda Rio Monapo / Metocheria (Monapo district, Nampula)
	geo <- data.frame(
		country = c(
			"Comoros", "Ecuador", "Ecuador", "Ecuador",
			"Indonesia", "Indonesia", "Jamaica", "Jamaica",
			"Mozambique", "Uganda", "Uganda", "Uganda",
			"Vietnam", "Vietnam"
		),
		raw_loc = c(
			"Grand_Comoros", "Valencia_Los Rios", "Quevedo_Los Rios", "El_Carmen_Manabi",
			"Mande_Cianjur", "Cikalongkulon_Cianjur", "ST_James", "UWI_Mona",
			"Jacaranda_farm,Nampula_province", "Mukono", "Bugahya(Hoima)", "Kayunga",
			"Hanoi", "Hung_Yen"
		),
		adm1 = c(
			"Njazidja", "Los R\u00edos", "Los R\u00edos", "Manab\u00ed",
			"Jawa Barat", "Jawa Barat", "Saint James", "Saint Andrew",
			"Nampula", "Mukono", "Hoima", "Kayunga",
			"H\u00e0 N\u1ed9i", "H\u01b0ng Y\u00ean"
		),
		adm2 = c(
			NA, "Valencia", "Quevedo", "El Carmen",
			"Cianjur", "Cianjur", NA, NA,
			"Monapo", NA, "Bugahya", NA,
			NA, NA
		),
		adm3 = c(
			NA, NA, NA, NA,
			"Mande", "Cikalongkulon", NA, NA,
			NA, NA, NA, NA,
			NA, NA
		),
		location = c(
			"Grande Comore", "Valencia", "Quevedo", "El Carmen",
			"Mande", "Cikalongkulon", "Saint James", "UWI Mona",
			"Jacaranda Farm", "Mukono", "Bugahya", "Kayunga",
			"Hanoi", "Hung Yen"
		),
		longitude = c(
			43.3333, -79.3531, -79.4604, -79.4616,
			107.2601, 107.1495, -77.8833, -76.7458,
			40.1250, 32.7553, 31.2491, 32.9036,
			105.8412, 106.0511
		),
		latitude = c(
			-11.5833, -0.9525, -1.0225, -0.2726,
			-6.7536, -6.6836, 18.3833, 18.0054,
			-14.8700, 0.3533, 1.5536, 0.7033,
			21.0245, 20.6464
		),
		geo_uncertainty = c(
			35000, 15000, 15000, 15000,
			10000, 10000, 20000, 2000,
			15000, 20000, 20000, 20000,
			25000, 20000
		),
		geo_source = c(
			"Grande Comore island center", "Valencia canton town center", "Quevedo canton town center", "El Carmen canton town center",
			"Mande subdistrict center", "Cikalongkulon subdistrict center", "Saint James parish center", "UWI Mona campus",
			"Metocheria / Fazenda Rio Monapo", "Mukono town center", "Bugahya county center", "Kayunga town center",
			"Hanoi municipality center", "Hung Yen province center"
		)
	)

	d <- merge(d, geo, by = c("country", "raw_loc"), all.x = TRUE, sort = FALSE)
	d <- d[order(d$record_id), ]
	rownames(d) <- NULL
	d$raw_loc <- NULL
	d$geo_from_source <- FALSE
	# One trial_id per country x location sampling mission (14 distinct locations)
	d$trial_id <- as.character(as.integer(as.factor(paste(d$country, d$location))))

	# Assay-level long table (all 370 diagnostic records linked to d via record_id)
	lamp_assay <- trim_clean(r$LAMP_assay)

	assay_disease <- c(
		"BBD_indic" = "banana blood disease",
		"BXW_indic" = "banana xanthomonas wilt",
		"Duplex-MOKO_indic" = "moko disease",
		"FocTR4_indic" = "fusarium wilt",
		"FocTR4_indic(primers/2)" = "fusarium wilt",
		"Ordonez_et_al.,2019" = "fusarium wilt",
		"Cand1" = "fusarium wilt"
	)
	assay_pathogen <- c(
		"BBD_indic" = "Ralstonia syzygii subsp. celebesensis",
		"BXW_indic" = "Xanthomonas vasicola pv. musacearum",
		"Duplex-MOKO_indic" = "Ralstonia solanacearum",
		"FocTR4_indic" = "Fusarium oxysporum f. sp. cubense",
		"FocTR4_indic(primers/2)" = "Fusarium oxysporum f. sp. cubense",
		"Ordonez_et_al.,2019" = "Fusarium oxysporum f. sp. cubense",
		"Cand1" = "Fusarium oxysporum f. sp. cubense"
	)
	res_map <- c(pos = "positive", neg = "negative", doub = "doubtful")
	ref_method_map <- c(
		"Cellier et al.,2015" = "Cellier et al., 2015",
		"Mattews_and_al.,2020" = "Matthews et al., 2020",
		"Nakato_et_al.,2018" = "Nakato et al., 2018",
		"Prior_and_Fegan, 2005 version PHA, 2006" = "Prior and Fegan, 2005 (PHA, 2006)",
		"Rincon-Flores_and_al.,2022" = "Rincon-Flores et al., 2022"
	)
	ref_ext_map <- c(
		"simplified" = "simplified",
		"bead_based_extraction" = "bead-based extraction",
		"extraction_kit" = "extraction kit"
	)

	long <- data.frame(
		record_id = match(skey, unique(skey)),
		order = as.integer(ave(seq_len(nrow(r)), skey, FUN = seq_along)),
		disease = unname(assay_disease[lamp_assay]),
		pathogen = unname(assay_pathogen[lamp_assay]),
		lamp_extraction = trim_clean(r$LAMP_extraction),
		lamp_assay = lamp_assay,
		lamp_date = as.character(as.Date(trim_clean(r$LAMP_date), "%d/%m/%Y")),
		lamp_result = unname(res_map[tolower(trim_clean(r$LAMP_result))]),
		lamp_ttr = as.numeric(r$TTR),
		ref_method_type = trim_clean(r$Method),
		ref_method = unname(ref_method_map[trim_clean(r$Reference_method)]),
		ref_extraction = unname(ref_ext_map[trim_clean(r$Extraction_reference_method)]),
		ref_date = as.character(as.Date(trim_clean(r$Reference_methode_date), "%d/%m/%Y")),
		ref_result = unname(res_map[tolower(trim_clean(r$Reference_methode_result))]),
		qpcr_ct = as.numeric(r$Ct_qPCR),
		remarks = trim_clean(r$Remarks)
	)

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
