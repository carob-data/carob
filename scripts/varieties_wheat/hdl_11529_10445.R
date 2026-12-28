# R script for "carob"


carob_script <- function(path) {
	
"The International Bread Wheat Screening Nursery (IBWSN) is designed to rapidly assess a large number of advanced generation (F3-F7) lines of spring bread wheat under Mega-environment 1 (ME1) which represents diversity for a wide range of latitudes, climates, daylengths, fertility conditions, water management, and (most importantly) disease conditions. The distribution of these nurseries is deliberately biased toward the major spring wheat regions of the world where the diseases of wheat are of high incidence. It is distributed to 180 locations and contains 300-450 entries. (2015)"

issues <- "
	About 50 yields of Gonbad, Iran (2012) are the same as in hdl:11529/10548260, but with other varieties. It is not clear which dataset is right.
"
	
	uri <- "hdl:11529/10445"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)
	
	meta <- carobiner::get_metadata(uri, path, group, major=5, minor=0,
		project="International Bread Wheat Screening Nursery",
		publication = NA,
		data_organization = "CIMMYT",
		carob_contributor="Mitchelle Njukuya",
		carob_effort = NA,
		carob_date="2024-05-30",	 
		data_type="on-station experiment",
		response_vars = "yield",
		treatment_vars = "variety_code"
	)
	
	proc_wheat <- carobiner::get_function("proc_wheat", path, group)
	d <- proc_wheat(ff)
	d$wide$harvest_date[which(d$wide$harvest_date == "2013-01-25")] <- NA
	# Occ 24 (Mongolia, Cycle 2012): sown 2012-05-13, heading ~40 d; 2013-09-03 is a 1-year typo
	d$wide$harvest_date[which(d$wide$trial_id == "45TH INTL. BREAD WHEAT SN_24" & d$wide$harvest_date == "2013-09-03")] <- "2012-09-03"

	carobiner::write_files(path, meta, d$wide, d$long, issues=issues)
}
