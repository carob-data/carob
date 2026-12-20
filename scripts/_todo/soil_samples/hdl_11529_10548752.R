# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# rhizosphere: soil sampling zone relative to roots, "rhizosphere" or "non-rhizosphere" (checked variables_soil.csv, variables_soillife.csv)
# soil_microbial_activity_unit: assay unit for soil_microbial_activity_value (checked soil_microbial_activity_category, soil_microbial_activity_value)

carob_script <- function(path) {

"
Climate Smart Agriculture Influences Soil Enzymes Activity under Cereal-based Systems of North-West India

Soil enzyme activities measured after seven years of the same management practices in cereal-based systems of north-west India.
"

	notes <- "
	Soil enzyme activities after 7 years of climate-smart agriculture (CSA) at ICAR-CSSRI, Karnal, Haryana, India (Datta et al., 2021, doi:10.5958/0974-0228.2021.00024.4; PDF bundled).
	Site details from Methods: ICAR-CSSRI experimental farm, Karnal (29.7058 N, 76.9555 E, geo_uncertainty = 1000 m; paper prints 29°70' N, 76°95' E decimal-degree typo); 0-15 cm depth across 4 wheat growth stages during 2016-17.
	Treatments (Sc1-Sc6, Table 1): Sc1 CT rice-wheat-fallow; Sc2 partial CA rice-wheat-mungbean; Sc3 partial CSA ZT rice-wheat-mungbean; Sc4 partial CSA ZT maize-wheat-mungbean; Sc5 full CSA Sc3+SDI; Sc6 full CSA Sc4+SDI.
	Stage codes a-d = before sowing, maximum tillering, panicle initiation, harvest (verified against Table 2 DHA means); r/nr = rhizosphere / non-rhizosphere; sheet \" PHOSPHATASE\" is alkaline phosphatase (Table 3).
	Enzyme units (Tables 2-3, Figs 1-4): dehydrogenase = ug TPF/g soil/h; acid/alkaline phosphatase, beta-glucosidase, arylsulphatase = ug PNP/g soil/h; FDA hydrolase = ug fluorescein/g soil/h; urease = ug urea/g soil/h; cellulase = ug glucose/g soil/h.
	Not processed: Absorbance readings, standard curves, and two-year mean summary blocks on each sheet.
	Not processed: 11-Ashim-Datta.pdf: published paper used for site metadata, coordinates, treatment decoding, depth, and units.
	"

	uri <- "hdl:11529/10548752"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CSSRI; CIMMYT; HAU",
		publication = "doi:10.5958/0974-0228.2021.00024.4",
		project = "CSISA",
		design = NA,
		data_type = "experiment",
		treatment_vars = "treatment; growth_stage; rhizosphere",
		response_vars = "soil_microbial_activity_value",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "11-Ashim Enzyme_skk.xlsx"]

	# All 8 sheets place the replicate table starting after row 4 in columns 45-49 (rep, sc, stage, rhiz, value)
	r1 <- carobiner::read.excel(f, sheet="Acid Phosphatase", skip=4, col_names=FALSE, col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Arylsulfatase", skip=4, col_names=FALSE, col_types="text")
	r3 <- carobiner::read.excel(f, sheet="Beta glucosidase", skip=4, col_names=FALSE, col_types="text")
	r4 <- carobiner::read.excel(f, sheet="Urease", skip=4, col_names=FALSE, col_types="text")
	r5 <- carobiner::read.excel(f, sheet=" PHOSPHATASE", skip=4, col_names=FALSE, col_types="text")
	r6 <- carobiner::read.excel(f, sheet="Flourescien Diacetate Hydrolase", skip=4, col_names=FALSE, col_types="text")
	r7 <- carobiner::read.excel(f, sheet="DEHYDROGENASE ", skip=4, col_names=FALSE, col_types="text")
	r8 <- carobiner::read.excel(f, sheet="cellulase", skip=4, col_names=FALSE, col_types="text")

	sc_map <- c(
		"1" = "Sc1: CT rice-wheat-fallow",
		"2" = "Sc2: partial CA rice-wheat-mungbean",
		"3" = "Sc3: partial CSA ZT rice-wheat-mungbean",
		"4" = "Sc4: partial CSA ZT maize-wheat-mungbean",
		"5" = "Sc5: full CSA ZT rice-wheat-mungbean + SDI",
		"6" = "Sc6: full CSA ZT maize-wheat-mungbean + SDI"
	)
	st_map <- c(
		"a" = "before sowing",
		"b" = "maximum tillering",
		"c" = "panicle initiation",
		"d" = "harvest"
	)
	rh_map <- c("r" = "rhizosphere", "nr" = "non-rhizosphere")

	# Helper to format one uniform enzyme sheet (columns 45-49)
	fmt_enzyme <- function(r, cat_name, unit_str) {
		rep_s <- trimws(r[[45]])
		ok <- !is.na(rep_s) & nzchar(rep_s)
		sc <- trimws(r[[46]][ok])
		st <- tolower(trimws(r[[47]][ok]))
		rh <- tolower(trimws(r[[48]][ok]))
		data.frame(
			rep = as.integer(rep_s[ok]),
			treatment = unname(sc_map[sc]),
			growth_stage = unname(st_map[st]),
			rhizosphere = unname(rh_map[rh]),
			soil_microbial_activity_category = cat_name,
			soil_microbial_activity_value = as.numeric(trimws(r[[49]][ok])),
			soil_microbial_activity_unit = unit_str
		)
	}

	d1 <- fmt_enzyme(r1, "acid phosphatase", "ug PNP/g soil/h")
	d2 <- fmt_enzyme(r2, "arylsulphatase", "ug PNP/g soil/h")
	d3 <- fmt_enzyme(r3, "beta-glucosidase", "ug PNP/g soil/h")
	d4 <- fmt_enzyme(r4, "urease", "ug urea/g soil/h")
	d5 <- fmt_enzyme(r5, "alkaline phosphatase", "ug PNP/g soil/h")
	d6 <- fmt_enzyme(r6, "fluorescein diacetate hydrolase", "ug fluorescein/g soil/h")
	d7 <- fmt_enzyme(r7, "dehydrogenase", "ug TPF/g soil/h")
	d8 <- fmt_enzyme(r8, "cellulase", "ug glucose/g soil/h")

	d <- rbind(d1, d2, d3, d4, d5, d6, d7, d8)
	d <- d[!is.na(d$treatment) & !is.na(d$soil_microbial_activity_value), ]
	d$country <- "India"
	d$adm1 <- "Haryana"
	d$adm2 <- "Karnal"
	d$location <- "CSSRI, Karnal"
	# Exact CSSRI Karnal experimental farm coordinates
	d$latitude <- 29.7058
	d$longitude <- 76.9555
	d$geo_uncertainty <- 1000
	d$geo_from_source <- TRUE
	d$crop <- "wheat"
	d$date <- "2016"
	d$soil_sample_date <- "2016"
	d$depth_top <- 0
	d$depth_bottom <- 15
	d$trial_id <- "CSSRI_Karnal_Enzymes_2016"
	d$sample_id <- paste(d$soil_microbial_activity_category, d$rep, d$treatment, d$growth_stage, d$rhizosphere, sep="_")
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, notes = notes)
}
