# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# maturity_group: E (early) or L (late) maturity group determining drought onset timing
# root_length_density: root length density by depth layer in long table (cm/cm3)
# fine_root: fine roots percentage by depth layer in long table (%)
# root_length: root length per soil core by depth layer in long table (cm)
# root_shallow: percentage of root length in 0-30 cm layer (%)
# root_deep: percentage of root length in 30-60 cm layer (%)


carob_script <- function(path) {

"
Physiological mechanisms contributing to the QTL qDTY3.2 effects on improved performance of rice Moroberekan x Swarna BC2F3:4 lines under drought

Traditional rice (Oryza sativa) varieties are valuable resources for the improvement of drought resistance.
qDTY3.2 is a drought-yield quantitative trait locus that was identified in a population derived from the traditional variety
Moroberekan and the drought-susceptible variety Swarna. In this study, our aim was to characterize the physiological
mechanisms associated with qDTY3.2. Our approach was to phenotype fifteen BC2F3:4 lines for shoot and root drought
resistance-related traits as compared to Swarna in the field under well-watered and drought stress conditions. Four
BC2F3:4 lines contrasting for yield under drought were selected for detailed characterization of shoot morphology,
water use related traits, flowering time and root system architecture in the field as well as in controlled environments
(lysimeters in a greenhouse, and gel imaging platform in a growth chamber).
"

	issues <- "
	Root variable units are unstated in raw Excel (RLD assumed cm/cm3, Fine_* assumed %, Length assumed cm/core); verify.
	One plot has SDW = 9575 g/m2 (likely raw-data typo); kept as recorded.
"

	notes <- "
	Moroberekan x Swarna qDTY3.2 rice trials (7 seasons, 2013DS-2015DS) at IRRI (Grondin et al. 2018, doi:10.1186/s12284-018-0234-1).
	GY kg/ha (14% MC); SDW g/m2 x 10 -> dmy_residue kg/ha; Tiller (mean of 3 plants/plot) -> tiller_number; depth-layer roots in long.
	Management and coordinates (14 11'N, 121 15'E; geo_from_source = TRUE) from paper: 40-40-40 N-P2O5-K2O basal + 40 kg N/ha AS (45.7 kg S/ha).
	Dry-season planting_date uses season year (sowing may fall in Dec of previous year); Duke University omitted from data_organization (not in terminag).
	MISSING
	Exact sowing/transplanting/harvest dates and canopy temperature measurement dates not reported.
	NOT PROCESSED
	Derived sheets (\"HI\", \"%_Shoot_Reduc\", \"%_Tiller_Reduc\"); greenhouse lysimeter and growth-chamber data not included in dataset.
"

	uri <- "doi:10.7910/DVN/MBSKRB"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI; ICRISAT; DUKE",
		publication = "doi:10.1186/s12284-018-0234-1",
		project = NA,
		design = "RCBD; 4 replications",
		data_type = "experiment",
		treatment_vars = "variety;stress",
		response_vars = "yield;dmy_residue;flowering_days",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 82,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "MoroxSwarna_RawData_All.xlsx"]
	r <- carobiner::read.excel(f, sheet="All")

	d <- data.frame(
		record_id = seq_len(nrow(r)),
		trial_id = paste0(r$Season, "_", r$Trt),
		season = ifelse(grepl("DS", r$Season), "dry", "wet"),
		planting_date = paste0("20", substr(r$Season, 1, 2)),
		maturity_group = ifelse(grepl("\\(E\\)", r$Season), "E", ifelse(grepl("\\(L\\)", r$Season), "L", NA)),
		plot_id = as.character(r$Plot),
		variety = trimws(r$Designation),
		treatment = r$Trt,
		stress = ifelse(r$Trt == "S", "drought", "none"),
		yield = r$GY,
		tiller_number = r$Tiller,
		canopy_temperature = r$CT,
		flowering_days = r$DTF,
		dmy_residue = r$SDW * 10,
		root_shallow = r[["%shallow root"]],
		root_deep = r[["%deep roots"]]
	)

	dlong <- data.frame(
		record_id = rep(d$record_id, 2),
		depth_top = rep(c(0, 30), each = nrow(r)),
		depth_bottom = rep(c(30, 60), each = nrow(r)),
		root_length_density = c(r$RLD_0_30, r$RLD_30_60),
		fine_root = c(r$Fine_0_30, r$Fine_30_60),
		root_length = c(r[["Length 0-30"]], r[["Length 30-60"]])
	)
	val_cols <- c("root_length_density", "fine_root", "root_length")
	dlong <- dlong[rowSums(!is.na(dlong[, val_cols])) > 0, ]

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$flooded <- d$stress == "none"
	d$planting_method <- "transplanting"
	d$transplanting_days <- 21
	d$row_spacing <- 25
	d$plant_spacing <- 20

	# Grondin et al. 2018: 40-40-40 kg/ha N-P2O5-K2O basal + 40 kg N/ha as ammonium sulfate (21% N, 24% S)
	d$N_fertilizer <- 80
	d$P_fertilizer <- 40 / 2.29
	d$K_fertilizer <- 40 / 1.2051
	d$S_fertilizer <- 40 / 0.21 * 0.24
	d$fertilizer_type <- "NPK; DAS"

	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$location <- "IRRI, Los Banos"
	# paper: 14 11' N, 121 15' E
	d$latitude <- 14 + 11/60
	d$longitude <- 121.25
	d$geo_from_source <- TRUE

	carobiner::write_files(path, meta, d, long = dlong, issues=issues, notes=notes)
}
