# R script for "carob"
# license: GPL (>=3)

## NOTES
# Microwave popping phenotyping assay of 873 popcorn accessions from the CIMMYT Maize Germplasm Bank conducted in 2014 at CIMMYT El Batan, Texcoco, Mexico (Methods_for_Phenotyping_Popping_Traits_in_Maize.pdf, p. 3).
# Observation location is set to CIMMYT El Batan, Texcoco, Mexico; each accession's passport collection origin is stored in variety_origin and origin_*_ columns.
# Seed samples (~30 g) were conditioned for 10 days at 70% RH and 21.1 C to ~13% moisture before microwaving at 70% power for 2:45 min.
# Thousand-kernel weight (seed_weight) is computed as 1000 * initial sample weight (g) / kernel count in sample.
# Time to first pop was entered as MM:SS into Excel HH:MM time slots (stored as days, 0.00694 to 0.07083), so multiplying by 1440 recovers exact elapsed seconds (10 to 102 s).
# Flake shape (1=mushroom to 5=butterfly) and pericarp retention (1=81-100% retained to 5=10-20% retained) are 1-5 qualitative scores defined in the bundled phenotyping manual PDF.
# Sheet crop_trait_observation is a 158-accession GRIN-Global subset of sheet "873 accessions PopCorn2014" with identical values and is not read separately.

## ISSUES
# This is a laboratory popping-trait assay of genebank seed rather than a field yield trial; review whether it belongs in varieties_maize or _rejected.
# One accession (CIMMYTMA 15504) has flake_shape_ = 0 outside the 1-5 manual scale (kept as recorded); two accessions had "la forma no fue posible" and were set to NA.

## NEW VARIABLES
# kernels_in_sample_: number of kernels in the ~30 g initial sample (count).
# conditioned_sample_weight_: weight of the kernel sample after 10-day conditioning at 70% RH and 21.1 C (g).
# expansion_volume_: volume of the popped sample measured in a 1000 ml graduated cylinder (ml).
# expandability_: expansion volume divided by initial sample weight (ml/g).
# unpopped_kernels_: number of kernels that did not pop (count).
# unpopped_kernel_weight_: weight of kernels that did not pop (g).
# unpopped_percent_: percentage of kernels that did not pop (%).
# time_to_first_pop_: elapsed time from start of microwaving to the first pop (s).
# flake_color_: predominant color of popped flakes ("white", "cream", "white; cream", "white; yellow").
# flake_shape_: qualitative flake shape score on a 1-5 scale (1=mushroom, 5=butterfly).
# pericarp_retention_: qualitative pericarp retention score on a 1-5 scale (1=81-100%, 5=10-20%).
# primary_race_: primary maize race classification from the passport record.
# origin_location_: passport collection province and site name of the accession.
# origin_latitude_: passport collection site latitude (decimal degrees).
# origin_longitude_: passport collection site longitude (decimal degrees).
# origin_elevation_: passport collection site elevation (m).

## MISSING
# yield, yield_moisture, yield_part, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date.

## NOT PROCESSED
# DOI, GID, Collection Number, Collected Institution, Source_type, CollectionDate, Donor Number, Other Numbers, WebPage URL, PrimaryPurity, Secondary Race, Adaptation Zone, Collected ears, Observation (873 accessions PopCorn2014): genebank administrative/passport metadata not directly mapped to Carob trial fields.
# Metodologia_para_Pruebas_de_Reventado_en_Granos_de_Maiz_Palomero.pdf: Spanish translation of Methods_for_Phenotyping_Popping_Traits_in_Maize.pdf.
# Popcorn_Phenotyping_Video_720.mp4: instructional demonstration video of the popping protocol (no tabular data).


carob_script <- function(path) {

"
The Global Popcorn Project

The Global Popcorn Project began in 2014, by asking the basic question: How many popcorn accessions do we have in the Maize Collection of the CIMMYT Maize and Wheat Germplasm Bank? Six years later, we are closing in on answering that basic question and have also moved on to more complicated ones, with the help of an international team of graduate students and their supervising professors, from Mexico, Brazil and China. We are starting with the phenotyping guides (in English and Spanish) and the first data set compiled in 2014, using the methodology described in the manuals, and we will be continually updating this site with publications and their supporting data sets. Don't miss the video of our phenotyping team in action!
"

	uri <- "hdl:11529/10548274"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "Global Popcorn Project",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "seed_weight;expansion_volume_;expandability_;unpopped_kernels_;unpopped_kernel_weight_;unpopped_percent_;time_to_first_pop_;flake_color_;flake_shape_;pericarp_retention_",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "PopcornDataset.873accs.2014.xlsx"]
	r <- carobiner::read.excel(f, sheet="873 accessions PopCorn2014", col_types="text", na=c("", "NA"))

	wt <- as.numeric(r[["Initial Weight (grams)"]])
	nk <- as.numeric(r[["Kernel number in 30 grams"]])

	# Join multi-column grain color and grain type descriptors into "; "-separated lowercase strings
	join_cols <- function(df, cols) {
		m <- as.matrix(df[, cols, drop=FALSE])
		apply(m, 1, function(z) {
			z <- tolower(trimws(z[!is.na(z) & nzchar(trimws(z))]))
			if (length(z) == 0) NA_character_ else paste(unique(z), collapse="; ")
		})
	}
	gcolor <- join_cols(r, paste("Grain Color", 1:6))
	gtype <- join_cols(r, paste("Grain Type", 1:3))

	imp <- trimws(r[["Level Of Improvement"]])
	vtype <- ifelse(imp == "Traditional landrace", "popcorn; landrace",
		ifelse(imp == "Improved cultivar", "popcorn; improved",
			ifelse(imp == "Segregating pop.", "popcorn; segregating population", "popcorn")))

	fcol <- tolower(trimws(r[["Flake color"]]))
	fcol[fcol %in% c("white/cream", "cream/white")] <- "white; cream"
	fcol[fcol == "white/yellow"] <- "white; yellow"

	fshape <- trimws(r[["Flake shape"]])
	fshape[fshape == "la forma no fue posible"] <- NA_character_

	# Clean passport Province_Site strings (stored as "PROVINCE&SITE")
	oloc <- trimws(r$Province_Site)
	oloc <- gsub("^&+|&+$", "", oloc)
	oloc <- gsub("&", ", ", oloc, fixed=TRUE)
	oloc[oloc == ""] <- NA_character_
	oloc[!is.na(oloc)] <- carobiner::fix_name(oloc[!is.na(oloc)], "title")

	# Phenotyping was conducted at CIMMYT El Batan, Texcoco, Mexico (Methods PDF, p. 3)
	d <- data.frame(
		trial_id = "popcorn_2014",
		date = "2014",
		country = "Mexico",
		adm1 = "México",
		adm2 = "Texcoco",
		location = "El Batán",
		latitude = 19.5328,
		longitude = -98.8467,
		elevation = 2249,
		geo_from_source = FALSE,
		geo_uncertainty = 1000,
		geo_source = "Methods PDF: CIMMYT Wellhausen-Anderson Plant Genetic Resources Center, Texcoco, Mexico",
		crop = "maize",
		variety = trimws(r[["Accession Number"]]),
		variety_code = trimws(r[["CIMMYTMA-BANK"]]),
		variety_alt = trimws(r[["Accession Name"]]),
		variety_population = trimws(r[["Population Number"]]),
		variety_type = vtype,
		variety_origin = trimws(r$Country),
		treatment = trimws(r[["Accession Number"]]),
		grain_color = gcolor,
		grain_texture = gtype,
		primary_race_ = trimws(r[["Primary Race"]]),
		origin_location_ = oloc,
		origin_latitude_ = as.numeric(r$Latitude),
		origin_longitude_ = as.numeric(r$Longitude),
		origin_elevation_ = as.numeric(r$Elevation),
		seed_weight = 1000 * wt / nk,
		kernels_in_sample_ = as.integer(nk),
		conditioned_sample_weight_ = as.numeric(r[["Final Weight (grams)"]]),
		# Excel stored MM:SS entries as HH:MM day fractions; multiplying by 1440 recovers seconds
		time_to_first_pop_ = round(as.numeric(r[["Time to first pop (seconds)"]]) * 1440),
		expansion_volume_ = as.numeric(r[["Expansion Volume (milliliters)"]]),
		expandability_ = as.numeric(r$Expandability),
		unpopped_kernels_ = as.integer(r[["Number of unpopped kernels"]]),
		unpopped_kernel_weight_ = as.numeric(r[["Weight of unpopped kernels (grams)"]]),
		unpopped_percent_ = as.numeric(r[["Percent unpopped kernels"]]),
		flake_color_ = fcol,
		flake_shape_ = as.numeric(fshape),
		pericarp_retention_ = as.numeric(r[["Pericarp retention"]]),
		on_farm = FALSE,
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d)
}
