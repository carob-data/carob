# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Africa Soil Information System - Phase 1, Tuchila S1

The AFSIS project aimed to establish an Africa Soil Information system. Data was collected in sentinel sites across sub-Saharan Africa using the Land Degradation Surveillance framework and included also multi-location diagnostic trials in selected sentinel sites to determine nutrient limitations and response to improved soil management practices (soil amendments).
"

notes <- "
	AfSIS Phase 1 multi-location diagnostic (nutrient omission) trials at Thuchila, Malawi, Season 1 (2009/2010).
	Season 2 at Thuchila is in doi_10.25502_20180814_1554_HJ; companion lab soil wet chemistry is in
	  soil_samples/doi_10.7910_DVN_C6DIIC (joinable on trial_id = FieldID for 29/29 harvested fields).
	Nutrient rates per treatment follow Kihara et al. (2016) doi:10.1016/j.agee.2016.05.012 Table 2:
	  100 N, 30 P, 60 K kg/ha; NPK+MN adds 10 Ca, 5 Mg, 5 S, 3 Zn kg/ha; NPK+Lime adds 500 kg/ha lime.
	  There is no NPK+Manure treatment at Thuchila S1 (MType1/MType2 record prior farmer manure history).
	PlntDa and EmDate in the raw file are shifted +4 years + 1 day (Mac 1904 Excel date bug); PlntDa_mac and
	  EMDate_mac give the true 2009 dates. HarvDa has the same +1462-day shift for 2014 dates (corrected to 2010);
	  two garbled \"1/14/2004\" / \"2/14/2004\" entries are set to NA.
	TGrainYld and TStoverYld are observed dry weights in t/ha (confirmed against doi:10.7910/DVN/C6DIIC dictionary).

	Not processed: tuchila_s1_plant.csv: repeated plant height / leaf count measurements (could be added as long table).
	Not processed: tuchila_s1_field.csv historical/administrative fields (DH, Postn, YrsCult, FalTyp, CS, Freq_OR, FType1, FType2, MType1, MType2, FertMet, ThinDa_mac, FNAppln_mac, PKAppln_mac, SNAppln_mac, WdgFda_mac, WdgSDa_mac).
	Not processed: tuchila_s1_plot.csv intermediate harvest sub-sample weights and adjusted yields (AdjHarea, TStoverFW, StoverFW, StFWbp, StFWSS, StDWSS, AdjStoverYld, CobNo, CobFW, CobFWbp, TCobFW, SSCobFW, GrainFWSS, GrainDWSS, TGrainYld_adj, GrainFWbp, GrainDWbp, StgPltsinWP, BirdD, TermiteD, Lodged).
"

	uri <- "doi:10.25502/20180814/1514/HJ"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRISAT;ABC",
		publication = "doi:10.1016/j.agee.2016.05.012",
		project = "AfSIS",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;Ca_fertilizer;Mg_fertilizer;S_fertilizer;Zn_fertilizer;lime",
		response_vars = "yield",
		related_to = "soil:doi_10.7910_DVN_C6DIIC;season:doi_10.25502_20180814_1554_HJ;overlaps:doi_10.7910_DVN_C6DIIC",
		carob_contributor = "Blessing Dzuda",
		carob_date = "2026-08-16",
		carob_completion = 85,
		carob_effort = 6
	)

	f1 <- ff[tolower(basename(ff)) == "tuchila_s1_field.csv"]
	f2 <- ff[tolower(basename(ff)) == "tuchila_s1_plot.csv"]
	r1 <- read.csv(f1, na.strings=c("", "NA"))
	r2 <- read.csv(f2, na.strings=c("", "NA"))

	# Correct +1462-day Mac-1904 Excel date shift in HarvDa; drop garbled 2004 dates
	hdt <- as.Date(r1$HarvDa, format="%m/%d/%y")
	hdt[!is.na(r1$HarvDa) & grepl("2004", r1$HarvDa)] <- NA
	hdt <- hdt - 1462L

	d1 <- data.frame(
		trial_id = trimws(r1$FieldID),
		site = trimws(r1$Site),
		location = carobiner::fix_name(r1$Village, "title"),
		latitude = as.numeric(r1$Flat),
		longitude = as.numeric(r1$Flong),
		crop = tolower(trimws(r1$TCrop)),
		variety = trimws(r1$TCVariety),
		previous_crop = tolower(trimws(r1$PCrop1)),
		previous_crop_residue_management = tolower(trimws(r1$CRM)),
		planting_date = as.character(as.Date(r1$PlntDa_mac, format="%m/%d/%y")),
		emergence_date = as.character(as.Date(r1$EMDate_mac, format="%m/%d/%y")),
		harvest_date = as.character(hdt)
	)

	p <- d1$previous_crop
	p <- gsub("\\s*-\\s*", ";", p)
	p <- gsub("ground nuts|groundnuts", "groundnut", p)
	p <- gsub("sweet potatoes", "sweetpotato", p)
	d1$previous_crop <- p

	d2 <- data.frame(
		trial_id = trimws(r2$FieldID),
		plot_id = trimws(r2$PlotID),
		rep = as.integer(r2$Rep),
		treatment = trimws(r2$TrtDesc),
		plot_area = as.numeric(r2$Harea),
		plant_density = ifelse(r2$Harea > 0 & r2$PNoHvst > 0, 10000 * r2$PNoHvst / r2$Harea, NA_real_),
		yield = as.numeric(r2$TGrainYld) * 1000,
		dmy_residue = as.numeric(r2$TStoverYld) * 1000
	)

	d <- merge(d1, d2, by="trial_id")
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
	d$fertilizer_used <- d$treatment != "Control"
	d$OM_used <- FALSE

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
