# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"The Elite Selection Wheat Yield Trial (ESWYT) is a replicated yield trial that contains spring bread wheat (Triticum aestivum) germplasm adapted to Mega-environment 1 (ME1) which represents the optimally irrigated, low rainfall areas. Major stresses include leaf, stem and yellow rusts, Karnal bunt, and lodging. Representative areas include the Gangetic Valley (India), the Indus Valley (Pakistan), the Nile Valley (Egypt), irrigated river valleys in parts of China (e.g. Chengdu), and the Yaqui Valley (Mexico). This ME encompasses 36 million hectares spread primarily over Asia and Africa between 350S -350N latitudes. White (amber)-grained types are preferred by consumers of wheat in the vast majority of the areas. It is distributed to upto 200 locations and contains 50 entries. (2021)"

issues <- "
	The publisher should replace the files that are of the 41st Elite Spring Wheat Yield Trial; plot data could then be used.
"

notes <- "
	The RawData, GrnYld, MeanVal, EnvData, Genotypes_Data and Loc_data files are those of the 41st Elite Spring Wheat Yield Trial (hdl:11529/10548584); not used.
	The data are from the summary workbook (42ND ESWYT.xls), with one value for each entry and trial.
	Yield is the mean of two replicates; adjusted means in many trials.
	Rust severity is the coefficient of infection, computed from severity and reaction as in the raw data of other nurseries.
	MISSING
	rep, planting_date (only the year of the nursery), harvest_date and crop management; the EnvData file is of the other nursery.
	Coordinates are from the Loc_data files of other nurseries.
	NOT PROCESSED
	agronomic score, selected check mark, spike length, peduncle length, grain weight per spike, tillers per m2
"

	uri <- "hdl:11529/10548701"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)
	
	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		project="Elite Selection Wheat Yield Trial",
		publication = NA,
		data_organization = "CIMMYT",
		carob_contributor="Andrew Sila",
		carob_effort = NA,
		carob_date="2023-05-03",
		data_type="on-station experiment",
		response_vars = "yield",
		treatment_vars = "variety_code"
	)

	# cycle is from the empty field book
	proc_means <- carobiner::get_function("proc_wheat_means", path, group)
	d <- proc_means(ff, cycle="2021")

	carobiner::write_files(path, meta, d$wide, d$long, issues=issues, notes=notes)
}
