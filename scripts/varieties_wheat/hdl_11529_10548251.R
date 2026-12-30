# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"CIMMYT annually distributes improved germplasm developed by its researchers and partners in international nurseries trials and experiments. The High Rainfall Wheat Screening Nursery (HRWSN) contains spring bread wheat (Triticum aestivum) germplasm adapted to high rainfall areas (Mega-environment 2). (2017)"

issues <- "
	The publisher should replace RawData and GrnYld, which are of the 14th High Rainfall Wheat Yield Trial.
	Likely data error, kept as reported: 450 days to heading for six entries at Criadero Klein (Argentina).
	Coordinates of Academic Unit Farm (Bangladesh) are in India, near the border; kept as reported.
"

notes <- "
	The RawData and GrnYld files are those of the 14th High Rainfall Wheat Yield Trial (hdl:11529/10548206); not used.
	The data are from the summary workbook (14TH HRWSN.xlsx), with one value for each entry and trial.
	In most sheets of the workbook, CID, SID and GID are one row lower than the variety names; they are not used.
	MeanVal has the same data as the workbook, but without yield.
	In sheets DAYSHD and DAYSMT of the workbook, location names and Occ are shifted relative to the data; location numbers used instead.
	Rust severity is the coefficient of infection, computed from severity and reaction as in the raw data of other nurseries.
	NOT PROCESSED
	agronomic score, selected check mark, cold tolerance, early vigor, spike length, test weight
"

	uri <- "hdl:11529/10548251"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		project="High Rainfall Wheat Screening Nursery",		 
		publication=NA,
		data_organization = "CIMMYT",
		carob_contributor="Robert Hijmans",
		carob_effort = NA,
		carob_date="2024-07-14",
		data_type="on-station experiment",
		response_vars = "yield",
		treatment_vars = "variety_code"
	)

	# EnvData and Loc_data are of the right nursery
	proc_means <- carobiner::get_function("proc_wheat_means", path, group)
	d <- proc_means(ff, cycle="2003", use_env=TRUE)

	carobiner::write_files(path, meta, d$wide, d$long, issues=issues, notes=notes)
}
