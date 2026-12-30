# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"10th Harvest Plus Yield Trial

The Harvest Plus Yield Trial (HPYT) contains spring bread wheat (Triticum aestivum) germplasm adapted to ME1 (Optimally Irrigated, low rainfall environment) and ME5 (Warmer area environment) environments. It has total 50 entries with 2 replications, white grain color and distributed to more than 70 locations."

issues <- "
	The publisher should replace the files that are of the 11th Harvest Plus Advanced Nursery; plot data could then be used.
	C.D.R.I. (Crop Diseases Research Institute, Pakistan) is assumed to be at NARC, Islamabad, not at its Murree substation.
"

notes <- "
	The RawData, GrnYld, MeanVal, EnvData, Genotypes_Data and Loc_data files are those of the 11th Harvest Plus Advanced Nursery (hdl:11529/10548520); not used.
	The data are from the summary workbook (10TH HPYT.xls), with one value for each entry and trial.
	Yield is the mean of two replicates; adjusted means in many trials.
	In sheets AGRSCR, DAYSMT, GRNSPK, GRWTSP, PLNTHT, SEPSP, SPKLNG and TILLM2 of the workbook, location names and Occ are shifted relative to the data; location numbers used instead.
	Rust severity is the coefficient of infection, computed from severity and reaction as in the raw data of other nurseries.
	MISSING
	rep, planting_date (only the year of the nursery), harvest_date and crop management; the EnvData file is of the other nursery.
	Coordinates are from the Loc_data files of other nurseries.
	NOT PROCESSED
	agronomic score, days to anthesis, ground cover, leaf length and width, peduncle and spike length, grain weight per spike, moisture percentage, test weight, tillers per m2, spot blotch severity, NDVI and canopy temperature by growth stage
"

	uri <- "hdl:11529/10548537"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "10th Harvest Plus Yield Trial",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety_code",
		response_vars = "yield",
		carob_contributor = "Robert Hijmans",
		carob_date = "2026-10-31",
		carob_LLM = "Cursor Grok 4.7",
		carob_completion = 70,
		carob_effort = 0.2
	)

	# cycle is from the empty field book
	proc_means <- carobiner::get_function("proc_wheat_means", path, group)
	d <- proc_means(ff, cycle="2019")

	carobiner::write_files(path, meta, d$wide, d$long, issues=issues, notes=notes)
}
