# R script for "carob"

carob_script <- function(path) {
  
"
B3C1 is the first cycle of recombination of advanced B3C0 potato clones. These clones have high levels of horizontal resistance to late blight in absence of R-genes and they also have high tuber yield. These clones were planted in a randomized complete block design (RCBD) with 2-4 replicates at Oxapampa, located at 1810 masl in Pasco-Peru in the Eastern mountain ranges facing the Amazon. The trials were established at Oxapampa due to the high disease pressure of late blight in these areas from 1999 to 2005.
"

issues <- "
	The yields of trial OXA03-05 (2002) differ from those of the same trial in doi:10.21223/P3/4FTDO8.
"

notes <- "
	duplicate_in: four trials (288 records) are also in doi:10.21223/P3/4FTDO8.
"
  
  uri <- "doi:10.21223/P3/BOXOEZ"
  group <- "varieties_potato"
  ff  <- carobiner::get_data(uri, path, group)
    
  meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
    data_organization = "CIP",
    publication = NA,
    related_to = "overlaps:doi_10.21223_P3_4FTDO8",
    project = NA,
    data_type = "experiment",
    treatment_vars = "variety",
    response_vars = "yield;yield_marketable;AUDPC;rAUDPC", 
    carob_contributor = "Henry Juarez",
    carob_effort = NA,
    carob_date = "2024-09-13",
    notes = NA
  )
  
  process <- carobiner::get_function("process_cip_lbvars", path, group)
  
  f <- ff[!grepl("Dictionary_Lateblight.xls", basename(ff))]
  f <- f[grep("^0._|_Data_dictionary|_processed", basename(f), invert=TRUE)]
  d <- lapply(f, process, addvars="TTWP")
  d <- do.call(carobiner::bindr, d)
  
  d$on_farm <- NA

  # the four trials that are also in 4FTDO8, with the same file names
  d$duplicate_in <- ifelse(grepl("02-17|03-05|05-03|06-02", d$trial_id), "doi_10.21223_P3_4FTDO8", NA)

  carobiner::write_files(path = path, metadata = meta, wide=d, issues=issues, notes=notes)
}
