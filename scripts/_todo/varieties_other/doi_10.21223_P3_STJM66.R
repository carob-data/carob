# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# data_organization: UNSAAC (Universidad Nacional de San Antonio Abad del Cusco, Peru).

## NEW VARIABLES
# plant_id: number of the plant within the plot.
# panicle_diameter: diameter of the panicle (cm).
# panicle_density: score for how compact the panicle is (1 = loose, 2 = intermediate, 3 = compact).
# leaf_length: length of the leaf (cm).
# leaf_width: width of the leaf (cm).
# petiole_length: length of the petiole (cm).
# primary_branches: number of primary branches per plant.

carob_script <- function(path) {

"
Dataset for: Agro-morphological Evaluation of Quinoa Germplasm from the Cusco Quinoa Collection

Twenty-five quinoa accessions belonging to the Cusco Quinoa Collection (QC), native to the inter-Andean valleys, obtained from the Germplasm Bank of the Andean Crops Research Center (CICA), Faculty of Agricultural Sciences, National University of San Antonio Abad of Cusco (FCA-UNSAAC), were used to conduct a field trial under a randomized complete block design with four replications, resulting in a total of 100 experimental units evenly distributed across four blocks. For each experimental unit, 10 plants were randomly selected from the central row, excluding those located at the borders and row ends. The selected plants were properly labeled at the middle third of the stem, and several phenotypic (agro-morphological) traits, including panicle diameter, panicle density, plant height, number of primary branches, among others, were evaluated according to the descriptors proposed by Bioversity International et al. (2013), Descriptors for Quinoa and Wild Relatives.
"

issues <- "
	The season (November 2020 to May 2021) is from the metadata; exact dates are not known.
	The method used to express single plant seed weight in t/ha is not described.
	A few extreme values are kept: leaf length 55, petiole 51 and panicle diameter 50 cm.
"

notes <- "
	Each record is one plant; ten plants were measured in each of the 100 plots.
	Panicle length and petiole length were swapped in the data and are put back.
	The column for petiole length (18 to 80 cm) correlates with plant height; the other is about 6.
	The codebook says stem diameter is in cm; nine plots are, the others are in mm.
	The nine plots (values 1 to 3) are all in block 1; other values are 5 to 30.
	Panicle density is a score of 1 to 3, not a number per m2.
	Seed weight is in mg per 1000 seeds; two values have a thousands separator (4.069).
	Zero is set to missing for petiole length (one plot) and stem diameter (one plant).
	Seed was sun-dried to about 12% moisture, according to the codebook.
	MISSING: irrigated, N_fertilizer, P_fertilizer, K_fertilizer.
"

	uri <- "doi:10.21223/P3/STJM66"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP; UNSAAC",
		publication = NA,
		project = NA,
		design = "randomized complete block, 4 replicates",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;seed_weight;plant_height;stem_diameter;panicle_length;panicle_diameter;SPAD",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "01_Data_Agro-morphological.xlsx"]
	r <- carobiner::read.excel(f, fix_names=TRUE)

	d <- data.frame(
		record_id = 1:nrow(r),
		trial_id = "Cusco_2020",
		plot_id = paste(r$BLOQ, r$Accession, sep="_"),
		plant_id = as.integer(gsub("R", "", r$REP)),
		rep = as.integer(gsub("B", "", r$BLOQ)),
		crop = "quinoa",
		variety = r$Accession,
		treatment = r$Accession,
		country = "Peru",
		adm1 = "Cusco",
		location = "Cusco",
		latitude = -13.5566,
		longitude = -71.875,
		elevation = 3350,
		geo_from_source = TRUE,
		geo_uncertainty = 1000,
		on_farm = FALSE,
		is_survey = FALSE,
		planting_date = "2020-11",
		harvest_date = "2021-05",
		yield = r$SY * 1000,
		yield_part = "seed",
		yield_moisture = 12,
		seed_weight = ifelse(r$TSW < 10, r$TSW, r$TSW / 1000),   # mg to g
		plant_height = r$PLH,
		stem_diameter = ifelse(r$STD <= 3, r$STD, r$STD / 10),   # cm or mm
		primary_branches = as.integer(r$NPB),
		leaf_length = r$LEL,
		leaf_width = r$LEW,
		# labels of PAL and PEL are swapped, see notes
		panicle_length = r$PEL,
		petiole_length = r$PAL,
		panicle_diameter = r$PAD,
		panicle_density = as.integer(r$PDE)
	)
	d$petiole_length[d$petiole_length == 0] <- NA
	d$stem_diameter[d$stem_diameter == 0] <- NA

	dlong <- data.frame(
		record_id = c(d$record_id, d$record_id),
		DAP = rep(c(98L, 123L), each=nrow(r)),
		SPAD = c(r$SPAD.98DAP, r$SPAD.123DAP)
	)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
