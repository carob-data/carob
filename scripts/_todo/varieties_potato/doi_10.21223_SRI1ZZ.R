# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: 100 promising diploid clones from biofortification cycle III selected and assessed in Ethiopia

Summary of selected genotypes from cycle III bio-fortified genotypes at Holetta/Ethiopia  during 2015 irrigation season. Based on Fe-Zn content 40 clones were selected, of which 5 were also comparatively high yielding
"

	issues <- "
	No plot area or plant density is reported, so yield in kg/ha cannot be computed from per-plot TTWP/MTWP in sheet Yield (TTYA is empty); no fertilizer rates reported.
	Begin_date in Minimal is Excel serial 42250 (2015-09-03), after End_date (2015-07-15); omitted as planting_date.
	"

	notes <- "
	FeDW, ZnDw (mg/kg DW -> mg/g DW), and DM are accession-level mineral measurements (63 clones) from 4029_2015_Minerals.xlsx, joined with pedigree and population from Material_list.
	Coordinates and elevation are from sheet Minimal of 4029_PTYield2015_Hole_Harvesting_parameters.xlsx.
	Not processed: 4029_PTYield2015_Hole_Harvesting_parameters.xlsx (Yield): per-plot/per-plant weights (TTWP, MTWP, TTWPL, MTWPL) and counts (NTP, NPH, NMTP, TNTP, size classes, insect counts) dropped because plot area is absent.
	Not processed: 4029_DataDictionary_ElementDescription.xlsx, 4029_DataDictionary_UniqueIdentifier.xlsx: codebooks.
	"

	uri <- "doi:10.21223/SRI1ZZ"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;tuber_Fe;tuber_Zn",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 60,
		carob_effort = 0
	)

	chr <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x == "NA"] <- NA_character_
		x
	}
	f1 <- ff[basename(ff) == "4029_PTYield2015_Hole_Harvesting_parameters.xlsx"]
	f2 <- ff[basename(ff) == "4029_2015_Minerals.xlsx"]
	r2 <- carobiner::read.excel(f2, sheet="Minerals_2015", na=c("", "NA"))
	r3 <- carobiner::read.excel(f1, sheet="Material_list", na=c("", "NA"))
	mat <- data.frame(
		variety = chr(r3$Accession_Number),
		female_parent = chr(r3$Female_AcceNumb),
		male_parent = chr(r3$Male_AcceNumb),
		variety_population = chr(r3$Population)
	)
	mat <- mat[!is.na(mat$variety) & !duplicated(mat$variety), ]
	d <- data.frame(
		variety = chr(r2$ACCENUMB),
		treatment = chr(r2$ACCENUMB),
		plot_id = chr(r2$PLOT),
		tuber_Fe = as.numeric(r2$FeDW) / 1000,
		tuber_Zn = as.numeric(r2$ZnDw) / 1000,
		yield_moisture = 100 - as.numeric(r2$DM)
	)
	d <- d[!is.na(d$variety), ]
	d <- merge(d, mat, by="variety", all.x=TRUE)
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$irrigated <- TRUE
	d$harvest_date <- "2015-07-15"
	d$country <- "Ethiopia"
	d$adm1 <- "Oromiya"
	d$adm2 <- "Finifine zuria"
	d$adm3 <- "Wolmera"
	d$location <- "Holetta"
	d$elevation <- 2400
	d$latitude <- 8.88333
	d$longitude <- 38.38333
	d$geo_from_source <- TRUE
	d$trial_id <- "Holetta_2015"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
