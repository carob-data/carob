# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Crop cut survey in 2015 conducted by EIAR and CIMMYT. Replicated crop cuts of 16m2 in farmers fields along with additional data on nutrient use and variety, and soil sample. (2015)"

issues <- "
	Fertilizer amounts such as 50.5, 100.1 and 50.25 kg are used as plain numbers. This is an interpretation.
	The paper did the same: its range for West Shoa (51-404 kg/ha) is 50.5 kg on 1 and on 0.125 ha.
	In hdl:11529/10548214 (related survey) such numbers are the amounts of two products (50 and 50, 100 and 100 kg).
	If that is also the case here, these rates are too low by about half.
	Fertilizer amounts below 2 kg per field (0.1, 0.1, 0.5, 1.5 and 1.5) were set to NA; the unit is probably wrong.
	Record 106 quadrat 1: the cob sample of 96321 kg was read as 0.96321 kg; yield changed from 355 to 10855 kg/ha.
	The cob sample weight is impossible in 3 more quadrats; yield and fwy_cobs set to NA. The original values are:
	record 178 q1 (sample 10.62 kg, yield 647.3), 178 q2 (36 kg, 224.4) and 184 q3 (0.06 kg, 89337.8 kg/ha).
	In record 178 the total weight seems to be entered as sample weight; in 184 a digit is probably missing.
	Other very high yields (up to 24 t/ha in one quadrat) and plant counts (up to 412 per 16 m2) were kept.
	Yield is air-dried cob weight * 0.81; the grain moisture is not given.
	Zones are only listed in the metadata, not by record; adm1 and adm2 are missing.
"

notes <- "
	The xls and xlsx files have the same data. Paper: Balemi et al. 2019.
	Fertilizer amounts are kg per field (codebook); divided by the field area.
	Organic amounts were in tonnes or quintal (100 kg) per field; converted to kg/ha.
	d has the mean of the three quadrats of 16 m2; the long table has the quadrats (rep).
	19 fields without a yield (samples not weighed) are kept; 5 records with \"No maize in the radius\" were removed.
	Soil EC is given in dS/m but has values of 20-100; these must be uS/cm, and were divided by 1000.
	Soil P is extractable P (Mehlich-3, the method of the TAMASA project; not in the file) and not total P; C and N are total C and N. Depth 0-20 cm.
	Data were collected from 15 October to 30 December 2015.
	Each record is a different farm; the record number is used as hhid.
	MISSING: planting date, fertilizer products.
	duplicate_in: all 230 records are also in hdl:11529/10548305, with rounded coordinates and fewer variables.
"

	uri <- "hdl:11529/10548215"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		related_to = "overlaps:hdl_11529_10548305",
		project = "TAMASA",
		publication = "doi:10.5897/AJAR2019.14338",
		data_organization = "CIMMYT;EIAR",
		data_type = "crop-cuts",
		design = NA,
		response_vars = "yield",
		treatment_vars = "none", 
		carob_contributor = "Samar Attaher",
		carob_date = "2024-06-07",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "ET_Baseline_EIAR_2015.xls"] 	
	r <- carobiner::read.excel(f, sheet = "Revised_data", na = c("", "n/a", "."))
	r$id <- 1:nrow(r)
	r <- r[r$Name.of.variety != "No maize in the radius", ]

	d <- data.frame(
		record_id = r$id,
		trial_id = as.character(r$id),
		hhid = as.character(r$id),
		country = "Ethiopia",
		latitude = r$Latitude,
		longitude = r$Longitude,
		elevation = r$Altitude,
		geo_from_source = TRUE,
		is_survey = TRUE,
		on_farm = TRUE,
		crop_cut = TRUE,
		plot_area = 16, #16 m2
		field_size = r$Field_area..ha.,
		farmer_gender = r$Gender,
		crop = "maize",
		variety = trimws(r$Name.of.variety),
		variety_type = gsub("_variety", "", tolower(r$Type.of.variety)),
		harvest_date = "2015",
		fertilizer_used = r$Fertilizer.type.inorganic %in% TRUE,
		OM_used = r$Fertilizer.type.organic %in% TRUE,
		yield_part = "grain",
		yield_isfresh = TRUE,
		depth_top = 0,
		depth_bottom = 20,
		soil_C_total = r$Carbon....,
		soil_N_total = as.numeric(r$Nitrogen....) * 10000, # from % to mg/kg
		soil_pH = r$pH,
		soil_EC = r$EC.S..dS.m. / 1000, # uS/cm to mS/cm, see notes
		soil_P = r$P...mg.kg.,
		soil_K = r$K...mg.kg., 
		soil_Ca = r$Ca...mg.kg., 
		soil_Mg = r$Mg...mg.kg., 
		soil_Na = r$Na...mg.kg., 
		soil_S = r$S...mg.kg.,
		soil_Al = r$Al..mg.kg.,
		soil_B = r$Boron...mg.kg.,
		soil_Fe = r$Fe...mg.kg., 
		soil_Mn = r$Mn...mg.kg.,
		soil_Zn = r$Zn...mg.kg.
	)
	d$field_size[d$field_size == 0] <- NA

	d$variety <- gsub("^[Bb][Hh] ?", "BH", d$variety)
	d$variety <- gsub("^Pioner ?3253$", "PHB3253", d$variety)
	d$variety <- gsub("^Pioner$", "Pioneer", d$variety)
	d$variety <- gsub("^Hawass?a$", "Awasa", d$variety)
	d$variety <- gsub("^kenya$|^Keyna$", "Kenya", d$variety)
	d$variety <- gsub("Dimtu/MINJAR", "Dimtu;Minjar", d$variety)
	d$variety[d$variety %in% c("Unknown Variety", "Local")] <- NA

	# amounts such as 50.5 are used as they are (as in the paper), and not as 50 and 50 kg of two products; see issues
	kg <- as.numeric(r$amount.of.Inorganic.fertilizer)
	kg[kg < 2] <- NA
	kg[!d$fertilizer_used] <- 0
	d$fertilizer_amount <- kg / d$field_size
	d$fertilizer_amount[!d$fertilizer_used] <- 0
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- ifelse(d$fertilizer_used, NA, 0)

	d$OM_amount <- as.numeric(r$Org_fert_qty) * ifelse(r$Org_fert_unit == "Tone", 1000, 100) / d$field_size
	d$OM_amount[!d$OM_used] <- 0

	# the three quadrats
	q1 <- data.frame(
		record_id = d$record_id, 
		rep = 1L, 
		plant_density = r$Quadrats.1..Crop.stand.count * 625,
		cob_density = r$Quadrats.1..num_cobs.16m2. * 625,
		fwy_cobs = (r$Quadrats.1..Fresh_wt_of.remaining.cobs + r$Quadrats.1..Fresh_wt_subsample..cobs) * 625,
		yield = r$Quadrant.1..Grain.yield.kg.ha,
		fresh = r$Quadrats.1..Fresh_wt_subsample..cobs,
		dry = r$Quadrant..1..Dry.weight.of.sub.sample
	)
	q2 <- data.frame(
		record_id = d$record_id, 
		rep = 2L, 
		plant_density = as.numeric(r$Quadrats.2..crop.stand.count) * 625,
		cob_density = as.numeric(r$Quadrats.2..num_cobs.16m2) * 625,
		fwy_cobs = (as.numeric(r$Quadrats.2..fresh_wt_of.remaining.cobs) + as.numeric(r$Quadrats.2..fresh_wt_subsample)) * 625,
		yield = as.numeric(r$Quadrant.2..Grain.yield.kg.ha),
		fresh = as.numeric(r$Quadrats.2..fresh_wt_subsample),
		dry = as.numeric(r$Quadrant..2..Dry.weight.of.sub.sample)
	)
	q3 <- data.frame(
		record_id = d$record_id, 
		rep = 3L, 
		plant_density = as.numeric(r$Quadrats.3..num_stands) * 625,
		cob_density = as.numeric(r$Grain.yield_survey.quadrats.3..num_cobs) * 625,
		fwy_cobs = (as.numeric(r$Quadrats.3..fresh_wt_of.remaining.cobs) + as.numeric(r$Quadrats.3..fresh_wt_subsample)) * 625,
		yield = as.numeric(r$Quadrant.3..Grain.yield.kg.ha),
		fresh = as.numeric(r$Quadrats.3..fresh_wt_subsample),
		dry = as.numeric(r$Quadrant..3..Dry.weight.of.sub.sample)
	)
	dlong <- rbind(q1, q2, q3)

	# lost decimal point: 96321 is 0.96321 kg
	i <- which(dlong$fresh == 96321)
	dlong$fresh[i] <- 0.96321
	dlong$fwy_cobs[i] <- (r$Quadrats.1..Fresh_wt_of.remaining.cobs[i] + 0.96321) * 625
	dlong$yield[i] <- dlong$fwy_cobs[i] * dlong$dry[i] / dlong$fresh[i] * 0.81

	# impossible weights of the cob sample
	bad <- which(dlong$fresh > 10 | dlong$dry > 1.1 * dlong$fresh)
	dlong$yield[bad] <- NA
	dlong$fwy_cobs[bad] <- NA
	dlong$fresh <- dlong$dry <- NULL

	means <- aggregate(dlong[, c("yield", "plant_density", "cob_density", "fwy_cobs")], dlong["record_id"], mean, na.rm=TRUE)
	d <- merge(d, means, by="record_id")
	d$yield[is.nan(d$yield)] <- NA

	soilmeta <- data.frame(
		variable = c("soil_P", "soil_K", "soil_Ca", "soil_Mg", "soil_Na", "soil_S", "soil_Al", "soil_B", "soil_Fe", "soil_Mn", "soil_Zn"),
		method = "Mehlich-3"
	)

	# the same fields are in 10548305, with rounded coordinates
	d$duplicate_in <- "hdl_11529_10548305"

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}
