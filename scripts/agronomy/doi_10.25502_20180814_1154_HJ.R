# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"The AFSIS project aimed to establish an  Africa Soil Information system. Data was collected in sentinel sites across sub-Saharan Africa using the Land Degradation Surveillance framework and included also multi-location diagnostic trials in selected sentinel sites to determine nutrient limitations and response to improved soil management practices (soil amendments)"
  
notes <- "
	Mapped raw numeric Season 1 to 'first'.
	Irrigation status, yield moisture, and yield_isfresh are not reported in the dataset.
	Not processed: koloko_dt2009_plant.csv (plant-level measurements).
	duplicate_in: 269 records are also in doi:10.7910/DVN/C6DIIC, a compilation of all AfSIS sites, that has 269 plots of this site.
"

	uri <- "doi:10.25502/20180814/1154/HJ"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		publication=NA,#  10.1016/j.agee.2016.05.012
		data_organization = "IITA;ICRISAT;ABC",
		carob_contributor="Cedric Ngakou",
		carob_effort = NA,
		carob_date="2023-02-22",
		data_type="experiment",
		project=NA,
		response_vars = "yield",
		treatment_vars = "N_fertilizer;K_fertilizer;P_fertilizer;Zn_fertilizer;S_fertilizer;Ca_fertilizer;Mg_fertilizer",
		related_to = "soil:doi_10.7910_DVN_C6DIIC;overlaps:doi_10.7910_DVN_C6DIIC"
	)
	
	f1 <- ff[tolower(basename(ff)) == "koloko_dt2009_field.csv"] # get Field dataset 
	f3 <- ff[tolower(basename(ff)) == "koloko_dt2009_plot.csv"] # get plot dataset
	
	# read the dataset
	r1 <- read.csv(f1)
	r3 <- read.csv(f3)
	
	#process field dataset
	d1 <- r1[,c("Cluster","FieldID","Field","Country","Village","Site","Flat","Flong","TCVariety","TCrop","PCrop1","PlntDa","HarvDa")]
	colnames(d1) <- c("cluster","FieldID","Field","country","location","site","latitude","longitude","variety","crop","previous_crop","planting_date","harvest_date")
	
	#process plot data 
	d2 <- r3[,c("Cluster","FieldID","Field","Site","Rep","TrtDesc","TGrainYld","TStoverYld","Season")]
	colnames(d2) <- c("cluster","FieldID","Field","site","rep","treatment","yield","fwy_residue","season")
	
	#merge d1 and d2
	d <- merge(d1,d2,by=c("cluster","FieldID","Field","site"), all.x = TRUE)
	
	# keep the relevant column
	d <- d[,c("FieldID","country","location","site","latitude","longitude","variety","crop","previous_crop","planting_date","harvest_date","rep","treatment","yield","fwy_residue","season")]
	
	#fertilizer apply	 more information can be found here  10.1016/j.agee.2016.05.012
	d$N_fertilizer <- ifelse(d$treatment=="Control",0,
                        ifelse(d$treatment=="PK",0,60))
	
	d$K_fertilizer <- ifelse(d$treatment=="Control", 0,
                       ifelse(d$treatment=="NP", 0, 20))
	
	d$P_fertilizer <- ifelse(d$treatment=="Control", 0,
                       ifelse(d$treatment=="NK", 0, 30))
	
	d$Zn_fertilizer <- ifelse(d$treatment=="NPK+MN", 3, 0)
	
	d$S_fertilizer <- ifelse(d$treatment=="NPK+MN", 5, 0)
	d$Ca_fertilizer <- ifelse(d$treatment=="NPK+MN",10,0)
	d$Mg_fertilizer <- ifelse(d$treatment=="NPK+MN",5,0)
	d$N_splits <- ifelse(d$N_fertilizer > 0, 3L, 0L)
	
	#Add columns 
	d$OM_type <- NA
	d$OM_used <- FALSE
	
	d$trial_id <- trimws(d$FieldID)
	d$FieldID <- NULL
	d$OM_type[grepl("Manure", d$treatment)] <- "farmyard manure"
	d$OM_used[grepl("Manure", d$treatment)] <- TRUE
	# previous crop name normalization 

	p <- carobiner::fix_name(d$previous_crop,"lower")
	p <- gsub("kolokoland",NA,p)
	p <- gsub("millet","pearl millet",p)
	p[p == ""] <- "none"
	p[p =="groundnuts(aracide)"] <- "groundnut"
	d$previous_crop <- p
	# fix crop name
	d$crop <- "sorghum"
	# fix yield unit
	d$yield <- d$yield*1000
	d$fwy_residue <- d$fwy_residue*1000
	# data type
	d$season <- ifelse(d$season == 1, "first", as.character(d$season))
	# change date format
	d$planting_date <- format(as.Date(d$planting_date, format = "%m/%d/%Y"), "%Y-%m-%d")

	d$harvest_date <- format(as.Date(d$harvest_date, format = "%m/%d/%Y"), "%Y-%m-%d")
	# fill whitespace in observation
	d[d == ""] <- NA
	d$yield_part <- "grain"
	d <- d[!is.na(d$yield), ]

	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$geo_from_source <- TRUE

	# the same plots are in the compilation C6DIIC; found by field, treatment and yield
	d$duplicate_in <- "doi_10.7910_DVN_C6DIIC"

	carobiner::write_files(meta, d, path=path, notes=notes)
}

