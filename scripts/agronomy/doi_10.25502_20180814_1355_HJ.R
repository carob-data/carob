# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
The AFSIS project aimed to establish an Africa Soil Information system. Data was collected in sentinel sites across sub-Saharan Africa using the Land Degradation Surveillance framework and included also multi-location diagnostic trials in selected sentinel sites to determine nutrient limitations and response to improved soil management practices (soil amendments).
"

notes <- "
	AfSIS Phase 1 multi-location diagnostic (nutrient omission) trials at Nkhata Bay, Malawi, Season 2 (2010/2011).
	Previously rejected under the assumption that doi_10.7910_DVN_UNLRGC included AfSIS (UNLRGC only writes FAO).
	Companion lab soil wet chemistry is in soil_samples/doi_10.7910_DVN_C6DIIC (32/32 fields match on FieldID).
	Flat and Flong are swapped in nkhata-bay_s2_field.csv (Flat = 34.18..34.28 E, Flong = -11.66..-11.58 S).
	Planting dates are not given directly in field.csv and are back-calculated per field from plant.csv
	  (measurement Date minus Period in days after planting, using earliest Period = 14).
	Nutrient rates per treatment follow Kihara et al. (2016) doi:10.1016/j.agee.2016.05.012 Table 2:
	  100 N, 30 P, 60 K kg/ha; NPK+MN adds 10 Ca, 5 Mg, 5 S, 3 Zn kg/ha; NPK+Lime adds 500 kg/ha lime;
	  NPK+Manure adds 10,000 kg/ha farmyard manure (dry weight basis).
	TGrainYld and TStoverYld are observed dry weights in t/ha (confirmed against doi:10.7910/DVN/C6DIIC dictionary).

	Missing: harvest_date: not reported in field.csv; plant measurements run only to 91 DAP.

	Not processed: nkhata-bay_s2_plant.csv: repeated plant height / leaf count / basal diameter measurements (used only to back-calculate planting_date).
	Not processed: nkhata-bay_s2_field.csv historical/administrative fields (DH, Postn, YrsCult, FalTyp, CS, P2Crop..P5Crop, FType1, Famt, FertMet, ManYrs, MType1, MAmt1, Yield, Comment).
	Not processed: nkhata-bay_s2_plot.csv intermediate harvest sub-sample weights and adjusted yields (AdjHarea, StoverFW, StSSFW, StDWSS, StFW5Plants, AdjTStoverYld, CobNo, CobFW, SSCobFW, GrainFWSS, GrainDWSS, TGrainYld_adj).
"

	uri <- "doi:10.25502/20180814/1355/HJ"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		publication = "doi:10.1016/j.agee.2016.05.012",
		project = "AfSIS",
		data_organization = "IITA;ICRISAT;ABC",
		data_type = "on-farm experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;Ca_fertilizer;Mg_fertilizer;S_fertilizer;Zn_fertilizer;lime;OM_amount",
		response_vars = "yield",
		related_to = "soil:doi_10.7910_DVN_C6DIIC;season:doi_10.7910_DVN_C6DIIC;overlaps:doi_10.7910_DVN_C6DIIC",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2023-02-19"
	)

	f1 <- ff[tolower(basename(ff)) == "nkhata-bay_s2_field.csv"]
	f2 <- ff[tolower(basename(ff)) == "nkhata-bay_s2_plot.csv"]
	f3 <- ff[tolower(basename(ff)) == "nkhata-bay_s2_plant.csv"]
	r1 <- read.csv(f1, na.strings=c("", "NA"))
	r2 <- read.csv(f2, na.strings=c("", "NA"))
	r3 <- read.csv(f3, na.strings=c("", "NA"))

	# Back-calculate planting date per (Cluster, Field) from earliest plant measurement Date - Period (DAP)
	p3 <- r3[r3$Period == 14 & !is.na(r3$Date), c("Cluster", "Field", "Date")]
	p3$pdate <- as.Date(p3$Date, format="%m/%d/%Y") - 14L
	pdate_fld <- aggregate(pdate ~ Cluster + Field, data=p3, FUN=function(x) as.character(min(x, na.rm=TRUE)))

	d1 <- data.frame(
		trial_id = trimws(r1$FieldID),
		Cluster = r1$Cluster,
		Field = r1$Field,
		site = trimws(r1$Site),
		location = carobiner::fix_name(trimws(r1$Village), "title"),
		# Flat and Flong are swapped in the raw file
		longitude = as.numeric(r1$Flat),
		latitude = as.numeric(r1$Flong),
		crop = tolower(trimws(r1$TCrop)),
		soil_texture = tolower(trimws(gsub("\\s*soil\\s*$", "", r1$Soil.texture.class, ignore.case=TRUE))),
		previous_crop = tolower(trimws(r1$PCrop1)),
		previous_crop_residue_management = tolower(trimws(r1$CRM)),
		land_prep_method = ifelse(tolower(trimws(r1$LPMethod)) == "ridging", "ridge tillage", NA_character_)
	)
	d1 <- merge(d1, pdate_fld, by=c("Cluster", "Field"), all.x=TRUE)
	d1$planting_date <- ifelse(is.na(d1$pdate), "2010", d1$pdate)
	d1$pdate <- NULL

	p <- d1$previous_crop
	p <- gsub("\\s*(&|,)\\s*", ";", p)
	p <- gsub("s/potatoes|s/potato", "sweetpotato", p)
	p <- gsub("g/nuts", "groundnut", p)
	p <- gsub("cowpeas", "cowpea", p)
	p[p == "fallow"] <- "none"
	d1$previous_crop <- p

	# Merge plot onto field by (Cluster, Field) because FieldID has inconsistent zero-padding in plot.csv
	d2 <- data.frame(
		Cluster = r2$Cluster,
		Field = r2$Field,
		plot_id = trimws(r2$PlotID),
		rep = as.integer(r2$Rep),
		treatment = trimws(r2$TrtDesc),
		plot_area = as.numeric(r2$Harea),
		plant_density = ifelse(r2$Harea > 0 & r2$Pno > 0, 10000 * r2$Pno / r2$Harea, NA_real_),
		yield = as.numeric(r2$TGrainYld) * 1000,
		dmy_residue = as.numeric(r2$TStoverYld) * 1000
	)

	d <- merge(d1, d2, by=c("Cluster", "Field"))
	d$Cluster <- d$Field <- NULL
	d <- d[!is.na(d$yield), ]

	# Fertilizer & amendment rates from Kihara et al. (2016) doi:10.1016/j.agee.2016.05.012 Table 2
	d$N_fertilizer <- ifelse(grepl("N", d$treatment), 100, 0)
	d$P_fertilizer <- ifelse(grepl("P", d$treatment), 30, 0)
	d$K_fertilizer <- ifelse(grepl("K", d$treatment), 60, 0)
	d$Ca_fertilizer <- ifelse(d$treatment == "NPK+MN", 10, 0)
	d$Mg_fertilizer <- ifelse(d$treatment == "NPK+MN", 5, 0)
	d$S_fertilizer <- ifelse(d$treatment == "NPK+MN", 5, 0)
	d$Zn_fertilizer <- ifelse(d$treatment == "NPK+MN", 3, 0)
	d$lime <- ifelse(d$treatment == "NPK+Lime", 500, 0)
	d$lime_used <- d$treatment == "NPK+Lime"
	d$OM_amount <- ifelse(d$treatment == "NPK+Manure", 10000, 0)
	d$OM_used <- d$treatment == "NPK+Manure"
	d$OM_type <- ifelse(d$treatment == "NPK+Manure", "farmyard manure", NA_character_)
	d$fertilizer_used <- d$treatment != "Control"

	d$country <- "Malawi"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$geo_from_source <- TRUE
	d$row_spacing <- 75
	d$plant_spacing <- 25
	d$yield_part <- "grain"
	d$yield_moisture <- 0
	d$yield_isfresh <- FALSE

	carobiner::write_files(path, meta, d, notes=notes)
}
