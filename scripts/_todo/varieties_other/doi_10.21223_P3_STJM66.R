# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_sample: plant number measured within the plot (from REP).
# panicle_diameter: panicle diameter (cm).
# leaf_length: leaf length (cm).
# leaf_width: leaf width (cm).
# petiole_length: petiole length (cm).
# primary_branches: number of primary branches.
# head_density: panicles per m2.

carob_script <- function(path) {

"
Dataset for: Agro-morphological Evaluation of Quinoa Germplasm from the Cusco Quinoa Collection

Twenty-five quinoa accessions belonging to the Cusco Quinoa Collection (QC), native to the inter-Andean valleys, obtained from the Germplasm Bank of the Andean Crops Research Center (CICA), Faculty of Agricultural Sciences, National University of San Antonio Abad of Cusco (FCA-UNSAAC), were used to conduct a field trial under a randomized complete block design with four replications, resulting in a total of 100 experimental units evenly distributed across four blocks. For each experimental unit, 10 plants were randomly selected from the central row, excluding those located at the borders and row ends. The selected plants were properly labeled at the middle third of the stem, and several phenotypic (agro-morphological) traits, including panicle diameter, panicle density, plant height, number of primary branches, among others, were evaluated according to the descriptors proposed by Bioversity International et al. (2013), Descriptors for Quinoa and Wild Relatives.
"

	issues <- "
	Coordinates are approximate for UNSAAC, Cusco (geo_from_source = FALSE).
	No planting calendar date, fertilizer, or irrigation statement.
	"

	notes <- "
	Quinoa germplasm trial (25 accessions) at UNSAAC/CICA, Cusco; RCBD with 4 blocks; 10 plants measured per plot (1000 plant rows kept).
	data_organization kept as CIP (UNSAAC not in terminag organization values).
	SY is t/ha (dictionary); TSW is g/1000 seeds (dictionary) but 998/1000 values are 2123-6035 (mg scale) and are divided by 1000.
	Plant height, panicle/stem/leaf/petiole lengths are cm; panicle density is panicles/m2.
	SPAD at 98 and 123 DAP stored in long.
	Missing: planting_date, harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, yield_moisture.
	Not processed: 02_Data_dictionary_Agro-morphological.xlsx: codebook only.
	"

	uri <- "doi:10.21223/P3/STJM66"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_height;seed_weight",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "01_Data_Agro-morphological.xlsx"]
	r <- carobiner::read.excel(f)

	variety <- trimws(as.character(r$Accession))
	tsw <- as.numeric(as.character(r$TSW))
	# 998 of 1000 values are 2123-6035 (recorded as mg/1000 seeds); 2 values already in g
	tsw <- ifelse(!is.na(tsw) & tsw > 100, tsw / 1000, tsw)

	d <- data.frame(
		record_id = seq_len(nrow(r)),
		trial_id = "Cusco_quinoa",
		plot_id = paste(variety, r$BLOQ, sep="_"),
		rep = as.integer(sub("^B", "", as.character(r$BLOQ))),
		plant_sample = as.integer(sub("^R", "", as.character(r$REP))),
		crop = "quinoa",
		variety = variety,
		treatment = variety,
		country = "Peru",
		adm1 = "Cusco",
		location = "Cusco",
		latitude = -13.522,
		longitude = -71.959,
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "approximate; UNSAAC Cusco",
		yield = as.numeric(as.character(r$SY)) * 1000,
		yield_part = "seed",
		yield_moisture = as.numeric(NA),
		yield_isfresh = NA,
		seed_weight = tsw,
		plant_height = as.numeric(as.character(r$PLH)),
		panicle_diameter = as.numeric(as.character(r$PAD)),
		primary_branches = as.numeric(as.character(r$NPB)),
		stem_diameter = as.numeric(as.character(r$STD)),
		leaf_length = as.numeric(as.character(r$LEL)),
		leaf_width = as.numeric(as.character(r$LEW)),
		petiole_length = as.numeric(as.character(r$PEL)),
		panicle_length = as.numeric(as.character(r$PAL)),
		head_density = as.numeric(as.character(r$PDE)),
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = NA,
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA),
		stringsAsFactors = FALSE
	)

	spad1 <- data.frame(record_id=d$record_id, DAP=98L, SPAD=as.numeric(as.character(r[["SPAD 98DAP"]])))
	spad2 <- data.frame(record_id=d$record_id, DAP=123L, SPAD=as.numeric(as.character(r[["SPAD 123DAP"]])))
	dlong <- rbind(spad1, spad2)
	dlong <- dlong[!is.na(dlong$SPAD), ]

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
