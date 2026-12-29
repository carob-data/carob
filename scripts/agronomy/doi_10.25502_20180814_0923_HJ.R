# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"The AFSIS project aimed to establish an Africa Soil Information system. Data was collected in sentinel sites across sub-Saharan Africa using the Land Degradation Surveillance framework and included also multi-location diagnostic trials in selected sentinel sites to determine nutrient limitations and response to improved soil management practices (soil amendments)." 

issues <- "
	Hard-coded planting (2015-12-29) and harvest (2016-06-01) dates ignore field PlntDa and likely 4-year Mac-Excel shift (DT2011).
	In 28 plots the adjusted yield (yield_adj) is less than what follows from the number of plants.
"

notes <- "
	Mapped raw numeric Season 1 to 'first'.
	yield and fwy_residue are the observed yields (TGrainYld, TStoverYld). yield_adj is the source's grain yield adjusted for the number of plants (Grn.yld.adj).
	plants_lost is from the adjusted harvest area (Adj.Harea), the number of plants in the net plot (Pno.) / 5.33 plants per m2, that the source used to adjust the yield.
	Not processed: Adj.StoverYld, stover yield adjusted for the number of plants.
	Yield moisture and yield_isfresh are not reported in the dataset.
	Not processed: kasungu_dt2011_plant.csv (plant-level growth measurements) not processed.
	duplicate_in: 270 records are also in doi:10.7910/DVN/C6DIIC, a compilation of all AfSIS sites, that has 176 plots of this site.
	duplicate_in: means of the replicates are in doi:10.7910/DVN/UNLRGC and doi:10.7910/DVN/8AJQJJ.
"

	uri <- "doi:10.25502/20180814/0923/HJ"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		project="AfSIS", 
		publication= "doi:10.1016/j.agee.2016.05.012",
		data_organization = "IITA;ICRISAT;ABC", 
		carob_contributor="Cedric Ngakou", 
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date="2023-04-04",
		data_type="experiment",
		response_vars = "yield",
		treatment_vars = "N_fertilizer;K_fertilizer;P_fertilizer;Zn_fertilizer;S_fertilizer;lime",
		related_to = "soil:doi_10.7910_DVN_C6DIIC;overlaps:doi_10.7910_DVN_C6DIIC;overlaps:doi_10.7910_DVN_UNLRGC;overlaps:doi_10.7910_DVN_8AJQJJ"
    )

	f1 <- ff[tolower(basename(ff)) == "kasungu_dt2011_field.csv"]
	f2 <- ff[tolower(basename(ff)) == "kasungu_dt2011_plot.csv"]	
#	fx <- ff[basename(ff) == "Kasungu_DT2011_plant.csv"]
	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
#	r3 <- read.csv(f3)
		
	## process file(s)
	d1 <- r1[, c("FieldID", "Site", "Cluster", "Field", "Flat", "Flong", "Village", "Season", "Soil.texture.class", "TCrop", "PCrop1", "FType1", "MType1")]
	colnames(d1) <- c("trial_id", "site", "cluster", "field", "latitude", "longitude", "location", "season", "soil_type", "crop", "previous_crop", "fertilizer_type", "OM_type")

	d2 <- r2[, c("Cluster", "Field", 'Rep', 'TrtDesc', 'TStoverYld', 'TGrainYld', 'Grn.yld.adj', 'Harea', 'Adj.Harea')]
	colnames(d2) <- c("cluster", "field", "rep", "treatment", "fwy_residue", "yield", "yield_adj", "harea", "adj_harea")
	# plants lost in the net plot; the density at planting is 5.33 plants per m2 (75 x 25 cm)
	d2$plants_lost <- 100 * (1 - d2$adj_harea / d2$harea)
	d2$seed_density <- 53333
	d2$harea <- d2$adj_harea <- NULL

	#merge d1 and d2
	d2 <- d2[!is.na(d2$yield), ]
	d <- merge(d1, d2, by=c("cluster", "field"))
	d$trial_id <- trimws(d$trial_id)
	d$cluster <- d$field <- NULL
	
	# fix fertilizer_type name
	p <- d$fertilizer_type
	p <- gsub("\\+\\+|\\+|-|&", ";", p)
	p <- gsub(";", ";", p)
	p <- gsub(";  ", ";", p)
	p <- gsub("D Compound|D.Comp", "D-compound", p)
	p <- gsub("Urea", "urea", p)
	p[p == ""] <- "none"
	d$fertilizer_type <- p

	d$OM_type[d$OM_type ==""] <- NA
	d$OM_type[!is.na(d$OM_type)] <- "farmyard manure"
	d$OM_used <- !is.na(d$OM_type)

	d$yield <- d$yield*1000 # t/ha to kg/ha
	d$yield_adj <- d$yield_adj*1000
	d$fwy_residue <- d$fwy_residue*1000 # t/ha, same scale as grain

	# fix name 
	p <- carobiner::fix_name(d$previous_crop)
	p <- gsub("Sweetpotatoes", "sweetpotato", p)
	p <- gsub("SWEET POTATOES", "sweetpotato", p)
	p <- gsub("No", "none", p)
	p <- gsub("G/nuts", "groundnut", p)
	p <- gsub("Cassava", "cassava", p)
	p <- gsub("Maize", "maize", p)
	p <- gsub("Soyabean", "soybean", p)
	p <- gsub("Tobacco", "tobacco", p)
	d$previous_crop <- p

	
	
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	#d$elevation <- NA
	
	##### Fertilizers #####
	# fertilizer application partly extracted from 10.1016/j.agee.2016.05.012 

	# A leading 0, as in 0N or 0P, is a real zero rate. Unnumbered N/P/K codes stay at the trial rates.
	d$N_fertilizer <- 0
	i <- grepl("\\d+N", d$treatment)
	d$N_fertilizer[i] <- as.numeric(sub(".*?(\\d+)N.*", "\\1", d$treatment[i]))
	d$N_fertilizer[!i & grepl("N", d$treatment)] <- 100

	d$K_fertilizer <- 0
	i <- grepl("\\d+K", d$treatment)
	d$K_fertilizer[i] <- as.numeric(sub(".*?(\\d+)K.*", "\\1", d$treatment[i]))
	d$K_fertilizer[!i & grepl("K", d$treatment)] <- 60

	d$P_fertilizer <- 0
	i <- grepl("\\d+P", d$treatment)
	d$P_fertilizer[i] <- as.numeric(sub(".*?(\\d+)P.*", "\\1", d$treatment[i]))
	d$P_fertilizer[!i & grepl("P", d$treatment)] <- 30
							
	d$Zn_fertilizer <- ifelse(d$treatment=="NPK+Mn", 3, 0)						
	d$S_fertilizer <- ifelse(d$treatment=="NPK+Mn", 5, 0)

	d$lime <- ifelse(d$treatment=="NPK+Lime", 500, 0)						
   
	d$country <- "Malawi"
	d$location <- carobiner::fix_name(d$location, "title")
	d$planting_date <- "2015-12-29"
	d$harvest_date <- "2016-06-01"
	d$season <- ifelse(d$season == 1, "first", as.character(d$season))
	d$crop <- "maize"
	d$yield_part <- "grain"
	d$geo_from_source <- TRUE
	d$site <- trimws(d$site)

	# the plots of the omission trial are also in the compilation C6DIIC, and the means of the replicates in UNLRGC and 8AJQJJ
	d$duplicate_in <- ifelse(grepl("^[0-9]", d$treatment), NA, "doi_10.7910_DVN_C6DIIC;doi_10.7910_DVN_UNLRGC;doi_10.7910_DVN_8AJQJJ")

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

