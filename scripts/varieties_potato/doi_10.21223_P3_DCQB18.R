# R script for "carob"


carob_script <- function(path) {
  
"The Mother and Baby (M&B) trial methodology was adapted by CIP for Participatory Variety Selection (PVS) through decentralized evaluation networks and multi-year evaluations in potato growing areas in the Andean region. The M&B trial design encourages active participation of farmers through the application of treatments through systematic evaluations and selections of treatments in their own plots called \"Baby trials\" (i.e. farmer managed trials) and in fields with an experimental design called \"Mother trials\" (i.e. researcher managed trials). Objective: Analyze characteristics, attributes and preferences that men and women have when selecting a new potato variety at the phase of flowering and harvesting. A M&B trial was performed to evaluate 20 clones with frost resistance at the locality of Chaquicocha, in Pataz province, in La Libertad department, Peru. The trial design was a Randomized Complete Block Design (RCBD) with 2 replicates during 2009. In this experiment, characteristics of plant (size, type of foliage) and resistance to diseases during flowering and harvesting were evaluated."
  
issues <- "
	The plots have 4 rows of 10 plants (12 m2), but 8 to 10 plants per plot were harvested. The source divides the weight by the area of the whole plot (TTYNA), so that yield is about four times too low. It is assumed here that one row (3 m2) was harvested.
"

notes <- "
	yield and yield_marketable are the weight per plot / 3 m2 (see issues).
	yield_adj is the source's yield adjusted for missing plants (TTYA).
	NOT PROCESSED: the number of plants harvested (NPH), and the marketable yield adjusted for missing plants (MTYA).
"

  uri <- "doi:10.21223/P3/DCQB18"
  group <- "varieties_potato"
  ff  <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major=4, minor=0,
      data_organization = "CIP",
      publication = NA,
      project = NA,
      data_type = "experiment",
      treatment_vars = "variety",
      response_vars = "yield;yield_marketable", 
      carob_contributor = "Henry Juarez",
      carob_effort = NA,
      carob_LLM = "Claude Opus 5.6",
      carob_date = "2024-09-13",
      notes = NA
  )
  
  process <- carobiner::get_function("process_cip_lbvars", path, group)
  
  f <- ff[grep("PTPV", basename(ff))]
  f <- f[grep("^0._|_Data_dictionary", basename(f), invert=TRUE)]
  d <- lapply(f, process, addvars=c("AUDPC","rAUDPC","TTWP"))
  d <- do.call(rbind, d)
  
  # one row of 10 plants (3 m2) was harvested from plots of 4 rows (12 m2), see issues
  v <- c("yield", "yield_marketable", "tuber_density", "tuber_density_marketable")
  d[v] <- d[v] * 12 / 3
  # plants harvested / plants in the whole plot
  d$plant_density <- NULL
  r <- carobiner::read.excel(f, sheet="F4_ Harvest_Mother")
  d$yield_adj <- as.numeric(r$TTYA) * 1000

  d$on_farm <- NA

  carobiner::write_files(path = path, metadata = meta, wide=d, issues=issues, notes=notes)
  
}
