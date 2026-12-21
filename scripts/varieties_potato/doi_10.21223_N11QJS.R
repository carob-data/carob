# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# reducing_sugar_: tuber glucose/sugar content (Prom_AGLU, mg/dL).

carob_script <- function(path) {

"
Dataset for: Potential new varieties of biofortified potato with high iron and zinc content, to contribute to food and nutritional security in high Andean family farming.

In total 30 tetraploid BIOT clones and 4 commercial varieties were evaluated in multi-location trials in nine field experiments, in five departments of Peru using participatory varietal selection. Trials were planted according to local practices using 40 plants per plot with a randomized complete block design with 3 replications at each location. The plot size was 9.72m2, with 4 rows of 2.7m long and 0.9m between rows. Nitrogen, Phosphorus, Potassium (NPK) (180-180-160) and organic amendment ('guano de corral') was applied before planting. Soil samples of 1 kg each were collected before planting and sent to the agricultural chemistry laboratory Valle Grande – Cañete for soil, salinity and micronutrient content analysis. Participatory varietal selection (PVS) evaluations were conducted following the protocol 'Participatory Varietal Selection of Potato Using the Mother & Baby Trial Design: A Gender-responsive Trainer's Guide'. The data was collected using Highly Interactive Data Analysis Platform, i.e. HIDAP, software. Evaluations at the flowering, harvest and post-harvest (storage) phase were performed. Farmers identified and ranked characteristics of potato that they considered important, and afterwards they selected the genotype they preferred. Each farmer's varietal selection and the criteria for selection were recorded.
"

issues <- "
	Multi-location summary across 9 sites (2018-2020) without per-site yield/mineral rows, coordinates, or single-site dates.
	Mean_FLABOIL (26.2-33.3), Mean_TEXTABL (18.3-31.9), Mean_DAR (2.5-9.6) and Mean_STFLA (15.7-19.0) are outside the 1-7, 1-6, 1-5 and 1-5 scales given in the Dictionary sheet, so they are not processed.
"

notes <- "
	Tabla 12 reports genotype means across 9 field trials in 5 Peruvian departments (Cajamarca, Junin, Cusco, La Libertad, Huancavelica), planted 6-28 November 2018 or 17-24 November 2019 (Cusco) and harvested April-June (Tabla 03). Tabla 03 lists a 10th site (Canchan, Huanuco) without a harvest date.
	NPK 180-180-160 in the description does not state elemental vs oxide basis, so fertilizer columns are omitted.
	Not processed: Tabla 12_data: n/Sd/Min/Max summary statistics, Tuber_Size (g), Tuber_Apper, PGLU, FLABOIL, TEXTABL, DAR, STFLA.
	Not processed: Tabla 01..11, 13..16: per-site soil analyses (cannot link to multi-location means), trial calendars, PVS farmer voting/organoleptic sheets, correlations, and 12-clone selection subset.
"

	uri <- "doi:10.21223/N11QJS"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = "doi:10.4160/9789290605935",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_moisture;tuber_Fe;tuber_Zn;vitamin_C;chipping_color;glycoalkaloids;reducing_sugar_",
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-21",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "Tabla 12 Los resultados del porcentaje de materia seca, color de hojuelas, contenido de azúcares, análisis organolépticos en laboratorio.xlsx"]
	r <- carobiner::read.excel(f, sheet="Tabla 12_data", na=c("", "NA"))
	r <- r[!is.na(r$INSTN) & nzchar(trimws(as.character(r$INSTN))), ]

	variety <- trimws(as.character(r$BREEDERCODE))
	variety[variety == "Canchan-INIA"] <- "Canchan"
	variety[variety == "INIA 309;SERRANITA"] <- "Serranita"
	code <- trimws(as.character(r$INSTN))
	code[!grepl("^CIP", code)] <- NA

	d <- data.frame(
		crop = "potato",
		variety_code = code,
		variety = variety,
		treatment = variety,
		female_parent = sub("^([0-9.]+)$", "CIP\\1", trimws(as.character(r$Female))),
		male_parent = sub("^([0-9.]+)$", "CIP\\1", trimws(as.character(r$Male))),
		yield = as.numeric(r$Mean_TTYNA) * 1000,
		yield_part = "tubers",
		yield_isfresh = TRUE,
		yield_moisture = 100 - as.numeric(r$Mean_DM),
		tuber_Fe = as.numeric(r$Mean_FEDW) / 1000,
		tuber_Zn = as.numeric(r$Mean_ZNDW) / 1000,
		vitamin_C = as.numeric(r$Mean_ASC_FW),
		chipping_color = as.numeric(r$Mean_CHIPPING),
		glycoalkaloids = as.numeric(r$Mean_Tgly_FW),
		reducing_sugar_ = as.numeric(r$Prom_AGLU),
		country = "Peru",
		plot_area = 9.72,
		row_spacing = 90,
		trial_id = "PVS_sierra",
		on_farm = TRUE,
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
