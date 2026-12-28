# R script for "carob"


carob_script <- function(path) {
  
"The effect of heterosis when two genetically divergent populations are crossed, allows us to obtain potato clones that are superior to their parents. The objective of this study was to quantify the effect of heterosis in progeny for tuber yield and to select clones with high levels of resistance to late blight and high tuber yield. In 2014, to determine the effect of heterosis on progenies, the mating design line by tester was used, crossing clones from two divergent populations, forty-five progenies were evaluated in San Ramon, Peru, a warm environment under a randomized complete block design with 3 replications. The heterosis effect was determined with respect to mid parent value. Progenies CIP312909, CIP312923, CIP312918, CIP312924, CIP312926, and CIP312930, showed significant heterosis effect for marketable yield per plant and hectare. The progenies CIP312917, CIP312920, CIP312927, presented significant heterosis effect for average tuber weight in addition to marketable yield with increments above 40%. At harvest, 528 clones were selected, which were evaluated from 2015 to 2018 in contrasting environments in Peru: Huancayo in Highlands, San Ramon in warm conditions and mid elevation for tuberculous yield and Oxapampa for late blight resistance. Twenty eight clones were selected with yields from 16.25 to 334.42 tha-1under warm conditions and in highlands from 21.90 to 33.10 tha-1, resistance to late blight with Area Under Disease Progress Curve values from 112 to 1210 less than susceptible variety Yungay, with 1382.66. These clones can be used to release new varieties or as parents in breeding programs in African, Asian and Latin American."

notes <- "
	duplicate_in: two trials (486 records) are also in doi:10.21223/7WC7FM, with the same yields. Some variety names differ.
"
  
	uri <- "doi:10.21223/QEQSQ6"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)
  
	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		related_to = "overlaps:doi_10.21223_7WC7FM",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_marketable;AUDPC", 
		carob_contributor = "Henry Juarez",
		carob_effort = NA,
		carob_date = "2024-09-13",
		notes = NA
	)
  
	process <- carobiner::get_function("process_cip_lbvars", path, group)

	f <- ff[grep("^PT", basename(ff))]
	d <- lapply(f, process)
	d <- do.call(carobiner::bindr, d)
	d$on_farm <- TRUE

	# the two trials that are also in 7WC7FM; found by yield and replicate
	d$duplicate_in <- ifelse(d$trial_id %in% c("PTLate_blight102017_OXAPMP", "PTYield072015_CIPSRM-1_Exp1"), "doi_10.21223_7WC7FM", NA)

	carobiner::write_files(path = path, metadata = meta, wide = d, notes=notes)
}
