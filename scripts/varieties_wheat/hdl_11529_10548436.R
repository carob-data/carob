# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"The Harvest Plus Advanced Nursery (HPAN) contains spring bread wheat (Triticum aestivum) germplasm adapted to ME1 (Optimally Irrigated, low rainfall environment) and ME5 (Warmer area environment) environments. It has 100-200 entries with a single replication, white grain color and distributed to more than 35 locations. (2017)"

issues <- "
	The publisher should replace the files that are of the 8th Harvest Plus Advanced Nursery; plot data could then be used.
"

notes <- "
	The RawData, GrnYld, MeanVal, EnvData, Genotypes_Data and Loc_data files are those of the 8th Harvest Plus Advanced Nursery (hdl:11529/10548435); not used.
	The data are from the summary workbook (9 HPAN.xls), with one value for each entry and trial.
	The nursery has a single replicate, but one trial (Occ 18) has three for some variables.
	Rust severity is the coefficient of infection, computed from severity and reaction as in the raw data of other nurseries.
	MISSING
	rep, planting_date (only the year of the nursery), harvest_date and crop management; the EnvData file is of the other nursery.
	Coordinates are from the Loc_data files of other nurseries, and for Gwebi from other data in Zimbabwe.
	NOT PROCESSED
	agronomic score, grain appearance score, phenol reaction score, grain weight per spike, test weight, sedimentation, tillers per m and per m2
"

  uri <- "hdl:11529/10548436"
  group <- "varieties_wheat"
  ff <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
    data_organization = "CIMMYT",
    publication= NA,
    project="Harvest Plus Advanced Nursery",
    data_type= "experiment",
    response_vars = "yield",
    treatment_vars = "variety_code",
    carob_contributor= "Fredy Chimire",
    carob_effort = NA,
    carob_date="2024-11-01"
  )
  
	# cycle is from the empty field book
	proc_means <- carobiner::get_function("proc_wheat_means", path, group)
	d <- proc_means(ff, cycle="2017")

	carobiner::write_files(path, meta, d$wide, d$long, issues=issues, notes=notes)
}
