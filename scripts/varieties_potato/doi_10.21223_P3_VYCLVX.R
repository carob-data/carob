# R script for "carob"


carob_script <- function(path) {
  
"Group B1, cycle B1C5 of Population B (fifth cycle of recombination of the pure native Andigena group B1), is the result of a new population improvement strategy in the absence of R genes started at CIP in 1990. The group B1 derives from the primitive cultivars of Solanum tuberosum ssp. andigena, known to be free of R-genes.   These clones were planted in a randomized complete block design (RCBD) with 2-4  replicates at Oxapampa,  located at 1810 masl in Pasco-Peru in the Eastern mountain ranges facing the Amazon. The trials were established at Oxapampa due to the high disease pressure of late blight in these areas from 2005 to 2006."
    
	uri <- "doi:10.21223/P3/VYCLVX"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)
    
	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_marketable;AUDPC;rAUDPC", 
		carob_contributor = "Henry Juarez",
		carob_effort = NA,
		carob_date = "2024-09-11",
		notes = NA
	)
    
	process <- carobiner::get_function("process_cip_lbvars", path, group)

	f <- ff[grep("OXAPMP", basename(ff))]
	f <- f[grep("^0._|_Data_dictionary|_processed", basename(f), invert=TRUE)]
	d <- lapply(f, process)
	d <- do.call(carobiner::bindr, d)
    
	d$on_farm <- TRUE
    
	carobiner::write_files(path = path, metadata = meta, wide = d)
}
