# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"The AFSIS project aimed to establish an Africa Soil Information system. Data was collected in sentinel sites across sub-Saharan Africa using the Land Degradation Surveillance framework and included also multi-location diagnostic trials in selected sentinel sites to determine nutrient limitations and response to improved soil management practices (soil amendments)."

issues <- "
	All date columns in sidindi_lr2010_field.csv (PlntDa, EmDate, FNAppln, PKAppln, HarvDa) suffer from Excel auto-fill drag-down (+1 yr/row) and swapped day/year + Mac-1904 (+1 month, +4 days) corruption for days <= 12.
	After reversing these Excel corruptions, PKAppln (2010-06-03 to 2010-06-11) is exactly 21 days after FNAppln (2010-05-13 to 2010-05-21) on all 31/31 fields; because sidindi_lr2010_field.csv has no SNAppln column and basal P/K are applied at planting in the AfSIS protocol, PKAppln is treated as the second N top-dressing date (SNAppln) and assigned only to N-fertilized plots. Verify with source authors.
	HarvDa is missing for 11/31 fields and corrupted on several others (e.g. Sidi2010a011 repeats PKAppln 7/14/2007); harvest_date is omitted.
"

notes <- "
	yield and fwy_residue are the observed yields (TGrainYld, TStoverYld). yield_adj is the source's grain yield adjusted for the number of plants (Grn_yld_adj).
	plants_lost is from the adjusted harvest area (AdjHarea), the number of plants in the net plot (PNoNP) / 5.33 plants per m2, that the source used to adjust the yield. PNoHvst is for the whole plot.
	Not processed: AdjStoverYld, stover yield adjusted for the number of plants.
	PlntDa, FNAppln, and PKAppln were decoded back to Long Rains 2010 dates (planting_date 2010-04-07 to 2010-04-16, corroborated by an 11-day emergence lag in EmDate on 26/31 fields; fertilizer_date combines basal application at planting with FNAppln and decoded PKAppln for N-fertilized plots, planting_date for PK plots, and NA for Control).
	FType1 and FType2 record the farmer's prior-5-year fertilizer history rather than the experimental trial fertilizers, so they are not mapped to fertilizer_type.
	duplicate_in: 228 records are also in doi:10.7910/DVN/C6DIIC, a compilation of all AfSIS sites, that has 227 plots of this site.
	duplicate_in: all records are also in doi:10.7910/DVN/OTFXKE.
"
  
	uri <- "doi:10.25502/20180814/1446/HJ"
	group <- "agronomy" 

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		project= "AfSIS", 
		publication = "doi:10.1016/j.agee.2016.05.012",
		data_organization = "IITA;ICRISAT;ABC",
		data_type="on-farm experiment",
		carob_contributor = "Eduardo Garcia Bendito",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date="2024-02-28",
		response_vars = "yield",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;lime;Ca_fertilizer;Zn_fertilizer;S_fertilizer;Mg_fertilizer;OM_amount",
		related_to = "soil:doi_10.7910_DVN_C6DIIC;season:doi_10.7910_DVN_C6DIIC;overlaps:doi_10.7910_DVN_C6DIIC;overlaps:doi_10.7910_DVN_OTFXKE"
	)
	
	ffield <- ff[tolower(basename(ff)) == "sidindi_lr2010_field.csv"]
	fplant <- ff[tolower(basename(ff)) == "sidindi_lr2010_plant.csv"]
	fplot <- ff[tolower(basename(ff)) == "sidindi_lr2010_plot.csv"]

	field <- read.csv(ffield, na.strings="")
	plot <- read.csv(fplot, na.strings="")
	plant <- read.csv(fplant, na.strings="")
	plant <- aggregate(Plant.height..cm. ~ FieldID + PlotID, data = plant, 
										 FUN = function(x) mean(x, na.rm = TRUE))

	r <- merge(plot, field, by = "FieldID")
	r <- merge(r, plant, by = c("FieldID", "PlotID"))
	
	d <- data.frame(
		on_farm = TRUE,
		is_survey = FALSE,
		irrigated = FALSE,
		treatment = r$TrtDesc,
		rep = r$Rep,
		country = "Kenya",
		adm1 = "Siaya",
		location = r$Site.x,
		site = trimws(r$Village),
		longitude = r$Flong,
		latitude = r$Flat,
		geo_from_source = TRUE,
		crop = trimws(tolower(r$TCrop)),
		variety = r$TCVariety,
		trial_id = trimws(r$FieldID),
		yield_part = "grain",
		plant_height = r$Plant.height..cm.,
		# t/ha to kg/ha
		yield = r$TGrainYld * 1000,
		yield_adj = r$Grn_yld_adj * 1000,
		# the density at planting is 5.33 plants per m2 (75 x 25 cm)
		seed_density = 53333,
		plants_lost = 100 * (1 - r$AdjHarea / r$Harea)
	)

	##### Fertilizers #####
	# according to https://www.sciencedirect.com/science/article/pii/S0167880916302584
	# "NPK", "NPK+Lime", "NPK+Manure", "NPK+MN", "PK", "NK", "NP"
	d$N_fertilizer <- d$K_fertilizer <- d$P_fertilizer <- 0
	d$N_fertilizer[grep("N", r$TrtDesc)] <- 100
	d$K_fertilizer[grep("K", r$TrtDesc)] <- 60
	d$Ca_fertilizer <- d$Mg_fertilizer <- d$S_fertilizer <- d$Zn_fertilizer <- 0
	d$P_fertilizer[grep("P", r$TrtDesc)] <- 30
	d$Ca_fertilizer[r$TrtDesc == "NPK+MN"] <- 10
	d$Mg_fertilizer[r$TrtDesc == "NPK+MN"] <- 5
	d$S_fertilizer[r$TrtDesc == "NPK+MN"] <- 5
	d$Zn_fertilizer[r$TrtDesc == "NPK+MN"] <- 3
	d$lime <- 0
	d$lime[r$TrtDesc == "NPK+Lime"] <- 500
	d$OM_amount <- 0
	d$OM_amount[r$TrtDesc == "NPK+Manure"] <- 10 * 1000
	d$OM_used <- d$OM_amount > 0
	d$OM_type <- NA
	d$OM_type[r$TrtDesc == "NPK+Manure"] <- "farmyard manure"

	d$N_splits <- ifelse(d$N_fertilizer > 0, 3L, 0L)
	

	r$CobFW[r$CobFW == "."] <- NA
	d$fwy_residue <- r$TStoverYld * 1000 # TStoverYld is already t/ha
	
	d$seed_weight <- r$X100GrainDW * 10 # Adjusting to 1000 grains
	d$seed_weight[d$seed_weight == 0] <- NA
	
	d$previous_crop <- trimws(tolower(r$PCrop1))
	d$previous_crop[d$previous_crop == "sweet potato"] <- "sweetpotato"
	d$previous_crop <- gsub(", ", "; ", d$previous_crop)
	d$previous_crop <- gsub("beans", "bean", d$previous_crop)
	d$previous_crop <- gsub("bean", "common bean", d$previous_crop)
	d$previous_crop[d$previous_crop == ""] <- NA
	
	d$crop_rotation <- apply(r[, c("PCrop1", "P2Crop", "P3Crop", "P4Crop")], 1, \(i) paste(na.omit(i), collapse="; "))
	d$crop_rotation[d$crop_rotation==""] <- NA
	d$crop_rotation <- gsub("sweet potato", "sweetpotato", d$crop_rotation)
	d$crop_rotation <- gsub("sweetpotatoes", "sweetpotato", d$crop_rotation)
	d$crop_rotation <- gsub("beans", "common bean", d$crop_rotation)
	d$crop_rotation <- gsub("bananas", "banana", d$crop_rotation)
	d$crop_rotation <- gsub(" ;", ";", d$crop_rotation)
	d$crop_rotation <- gsub(",", ";", d$crop_rotation)
	d$crop_rotation <- gsub("cowpeas", "cowpea", d$crop_rotation)
	d$crop_rotation <- gsub("ground nuts", "groundnut", d$crop_rotation)


	# Decode Sidindi LR2010 dates corrupted by Excel drag-down (+1 yr/row) and
	# day/year swap + Mac-1904 (+1 month, +4 days) shift for days <= 12 (see issues/notes).
	# PlntDa: "dd/4/201X" -> 2010-04-dd; "5/14/200X" -> 2010-04-0X
	is_mac <- grepl("^5/14/20", r$PlntDa)
	pdate <- character(nrow(r))
	if (any(is_mac)) {
		p <- strsplit(r$PlntDa[is_mac], "/")
		pdate[is_mac] <- vapply(p, \(v) sprintf("2010-%02d-%02d", as.integer(v[1]) - 1L, as.integer(v[3]) - 2000L), character(1))
	}
	if (any(!is_mac)) {
		p <- strsplit(r$PlntDa[!is_mac], "/")
		pdate[!is_mac] <- vapply(p, \(v) sprintf("2010-%02d-%02d", as.integer(v[2]), as.integer(v[1])), character(1))
	}
	d$planting_date <- pdate

	# FNAppln: "dd/5/201X" -> 2010-05-dd (first N top-dressing, 28-43 DAP)
	fn_date <- vapply(strsplit(r$FNAppln, "/"), \(v) sprintf("2010-%02d-%02d", as.integer(v[2]), as.integer(v[1])), character(1))
	# PKAppln: "7/14/20XX" or "7/15/20XX" -> 2010-06-XX (exactly FNAppln + 21 d on all 31/31 fields; treated as second N split SNAppln)
	sn_date <- vapply(strsplit(r$PKAppln, "/"), \(v) sprintf("2010-%02d-%02d", as.integer(v[1]) - 1L, as.integer(v[3]) - 2000L), character(1))

	d$fertilizer_date <- NA_character_
	d$fertilizer_date[d$P_fertilizer > 0 | d$K_fertilizer > 0] <- d$planting_date[d$P_fertilizer > 0 | d$K_fertilizer > 0]
	hasN <- d$N_fertilizer > 0
	d$fertilizer_date[hasN] <- paste(d$planting_date[hasN], fn_date[hasN], sn_date[hasN], sep=";")
	
	d <- d[!(is.na(d$yield) & is.na(d$yield_adj)), ]
	d$seed_weight[d$seed_weight > 600] <- NA

	d$yield_isfresh <- NA

	# the same plots are in the compilations C6DIIC and OTFXKE; found by field, treatment and yield
	d$duplicate_in <- "doi_10.7910_DVN_C6DIIC;doi_10.7910_DVN_OTFXKE"

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
}


