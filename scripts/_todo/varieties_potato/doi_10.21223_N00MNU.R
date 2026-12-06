# R script for "carob"
# license: GPL (>=3)

## NOTES
# Soil texture "Fr" (franco) is mapped to "loam"; soil_CaCO3 (%) is multiplied by 10 to g/kg.
# AUDPC is divided by 100 to fraction-days; plot tuber weights (TTWP, MTWP) have no unit or plot area, so they cannot be converted to kg/ha.

## ISSUES
# No exact planting/harvest dates (year 2022 only), fertilizer, irrigation, or kg/ha yield.
# 04_Weather_data has ambiguous clock timestamps (e.g. Time 0.5 with GMT AM), so weather was not processed.

## NEW
# ttwp_: total tuber weight per plot (unit not stated).
# mtwp_: marketable tuber weight per plot (unit not stated).

## NOT PROCESSED
# 01_Fieldbook_HERLB_PER_2022_LateBlight_Oxa.xlsx: NTP, NPE, NPH, NMTP, NNoMTP, NMTPL, ATMW, TNTP, TNTPL, NoMTWP, TTWPL (counts and per-plant weights without plot area).
# 03_RRC_G2_serp-HERLB_PER_2022_LateBlight_Oxa.xlsx and 06_Layout-HERLB_PER_2022_LateBlight_Oxa.xlsx: plot layout files.
# 04_Weather_data-HERLB_PER_2022_LateBlight_Oxa.xlsx: ambiguous Time/GMT format (see ISSUES).
# 07_Data_dictionary-HERLB_PER_2022_LateBlight_Oxa.xlsx: codebook.


carob_script <- function(path) {

"
Dataset for: Preliminary trial for late blight assessment in HERLB population (First trial_Oxapampa)

'An open-field trial was conducted in Oxapampa, Peru, at an elevation of 1810 meters above sea level during the rainy season of 2022 to assess the Late Blight (LB) response in the HERLB population. This population originated from crosses between advanced clones, referred to as LBHT, and HER clones (4x hybrids obtained from pre-breeding). The evaluation encompassed 2996 genotypes, organized in a row-column statistical design with four plants per plot and no replication. The varieties included in the trial had a known response to late infection, with Kory, Amarilis, and Yungay representing high resistance, moderate resistance, and susceptibility to LB, respectively. At 40 days after planting (DAP), a meticulous recording of the percentage of leaf area affected by late blight infection per plot was undertaken throughout the season. Subsequently, the area under the disease progress curve (AUDPC) was calculated, offering a comprehensive measure of the impact of late blight infection.'
"

	uri <- "doi:10.21223/N00MNU"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "row-column",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "AUDPC;rAUDPC",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "01_Fieldbook_HERLB_PER_2022_LateBlight_Oxa.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA", "NULL"))
	f1 <- ff[basename(ff) == "02_Material_List_HERLB_PER_2022_LateBlight_Oxa.xlsx"]
	r1 <- carobiner::read.excel(f1)
	f2 <- ff[basename(ff) == "05_Soil_Data-HERLB_PER_2022_LateBlight_Oxa.xlsx"]
	r2 <- carobiner::read.excel(f2)
	sval <- function(nm) {
		hit <- r2$Data[trimws(as.character(r2$Abbreviture)) == nm]
		if (length(hit) == 0) return(NA_character_)
		trimws(as.character(hit[1]))
	}

	id <- seq_len(nrow(r))
	d <- data.frame(
		record_id = id,
		plot_id = as.character(r$plot),
		variety = trimws(as.character(r$cip_number)),
		treatment = trimws(as.character(r$cip_number)),
		AUDPC = as.numeric(r$AUDPC) / 100,
		rAUDPC = as.numeric(r$rAUDPC),
		ttwp_ = as.numeric(r$TTWP),
		mtwp_ = as.numeric(r$MTWP)
	)

	ctrl <- tolower(trimws(as.character(r1$Is_control)))
	alias <- data.frame(
		variety = trimws(as.character(r1$CIPNumber)),
		female_parent = trimws(as.character(r1$Female_AcceNumb)),
		male_parent = trimws(as.character(r1$Male_AcceNumb)),
		variety_population = trimws(as.character(r1$Population)),
		variety_type = ifelse(ctrl == "yes", "check", NA_character_)
	)
	alias <- alias[!duplicated(alias$variety), ]
	d <- merge(d, alias, by="variety", all.x=TRUE)

	d$crop <- "potato"
	d$country <- "Peru"
	d$adm1 <- "Pasco"
	d$location <- "Oxapampa"
	d$planting_date <- "2022"
	d$elevation <- 1810
	d$latitude <- as.numeric(sval("Latitude"))
	d$longitude <- as.numeric(sval("Longitude"))
	d$geo_from_source <- TRUE
	d$trial_id <- "HERLB_Oxapampa_2022"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$stress <- "disease"
	d$pathogen <- "Phytophthora infestans"
	d$soil_sand <- as.numeric(sval("Sand"))
	d$soil_silt <- as.numeric(sval("Silt"))
	d$soil_clay <- as.numeric(sval("Clay"))
	d$soil_texture <- "loam"
	d$soil_BS <- as.numeric(sval("Base saturation"))
	d$soil_CaCO3 <- as.numeric(sval("CaCO3")) * 10
	d$soil_EC <- as.numeric(sval("Soil Electrical conductivity"))
	d$soil_pH <- as.numeric(sval("Soil PH"))
	d$soil_P <- as.numeric(sval("Phosphorus"))
	d$soil_SOM <- as.numeric(sval("Organic matter"))
	d$soil_K <- as.numeric(sval("Potassium"))
	d$soil_Ca_exch <- as.numeric(sval("Exchangeable Calcium"))
	d$soil_Mg_exch <- as.numeric(sval("Exchangeable Magnesium"))
	d$soil_Na_exch <- as.numeric(sval("Exchangeable Sodium"))
	d$soil_K_exch <- as.numeric(sval("Exchangeable Potassium"))
	d$soil_ex_acidity <- as.numeric(sval("Aluminium + hidrogenum"))

	pieces <- lapply(1:8, function(i) {
		data.frame(
			record_id = id,
			order = i,
			disease_severity = as.character(r[[paste0("LB", i)]])
		)
	})
	dlong <- do.call(rbind, pieces)
	dlong <- dlong[!is.na(dlong$disease_severity) & nzchar(dlong$disease_severity), ]
	dlong$disease <- "potato late blight"
	dlong$severity_scale <- "0-100"

	carobiner::write_files(path, meta, d, long=dlong)
}
