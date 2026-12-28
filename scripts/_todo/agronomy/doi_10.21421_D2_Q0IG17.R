# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# filled_grains_panicle: filled grains per panicle
# root_length: root length per area (m/m2)
# root_volume: root volume per area (cm3/m2)
# actinomycetes_log10: actinomycetes in the soil (log10 CFU/g soil)

carob_script <- function(path) {

"
Data on plant growth-promoting traits of Streptomyces with biocontrol potential isolated from herbal vermicompost

This dataset contains the three Streptomyces (CAI-21, CAI-26 and MMA-32) were characterised for their physiological traits (tolerance of salinity, temperature, pH and resistance to antibiotics) and further evaluated in the field for their PGP of rice, grown by a system of rice intensification methods. When evaluated for their PGP activity on seedlings of   The crop was harvested manually and observed for plant height, number of tillers (m_2), panicle length, panicle weight, filled grain number, filled grain weight, 1000 seed weight, grain yield, stover yield and total dry matter. Root samples were collected from the top 15 cm soil profile and analysed for root length density, volume and dry weight. Soil samples were collected from 0 to 15 cm soil profile at 75 DAT and at harvesting. These were analysed for soil chemistry (% organic carbon, available phosphorous and total nitrogen as per the protocols and biological analysis (dehydrogenase activity, microbial biomass nitrogen and microbial biomass carbon. For actinomycete counts, the soil samples (10 g) were serially suspended in 90 ml of physiological saline (0.85% NaCl) in a flask and placed on an orbital shaker (at 100 rpm with 25 mm throw) at room temperature (28 to O28C) for 1 h. At the end of shaking, the soil samples were serially diluted 10-fold up to 106 dilution with physiological saline.
"

issues <- "
	Soil sampling is at 60 and 120 days in the data, but 75 days after transplanting and at harvest in the paper.
	The Dataverse dates (November 2011 to April 2012) do not match the paper (January to May 2011, used).
"

notes <- "
	Field trial of 3 Streptomyces strains and an untreated control on rice (system of rice intensification) at ICRISAT Patancheru.
	Variety, design, dates, spacing, irrigation, weeding and soil texture are from the paper.
	Planting date is the nursery sowing date: transplanting date minus 12 days (seedling age).
	Nitrogen (120 kg/ha) was applied as compost, vermicompost and organic manure; mineral fertilizer is therefore 0.
	Stover and grain are dry matter (as in sister trials LYDOZ7 and NWZJVP), therefore yield_moisture = 0.
	Total nitrogen and organic carbon at 60 days are exchanged in the data; corrected as in Table 5 of the paper.
	Tillers per m2 are stored as stem_density; the values are above the terminag maximum but normal for rice.
	Root length has the unit mm_2 in the metadata; it is m m-2, as in NWZJVP.
	Filled grains are per panicle (the metadata says per plant), as follows from the yield.
	Coordinates are the center of field B1 as outlined on the Google map linked in the dataset description.
	NOT PROCESSED: P (60) and K (40 kg/ha) in the organic manure, because it is not clear if these are P2O5 and K2O.
	NOT PROCESSED: seed germination test, and panicle and filled grain weight.
"

	uri <- "doi:10.21421/D2/Q0IG17"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICRISAT",
		publication = "doi:10.1080/09583157.2012.719151",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "inoculant",
		response_vars = "yield;dmy_residue;plant_height;seed_weight;stem_density;dmy_roots",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Effect of Streptomyces strains on the morphology.xlsx"]
	f2 <- ff[basename(ff) == "Effect of Streptomyces strains on soil chemical.xlsx"]

	r1 <- carobiner::read.excel(f1, fix_names=TRUE, na="NA")
	r2 <- carobiner::read.excel(f2, fix_names=TRUE, na="NA")

	trt <- trimws(r1$Treatment)
	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		location = "Patancheru",
		site = "ICRISAT field B1",
		longitude = 78.2705,
		latitude = 17.4948,
		geo_from_source = TRUE,
		geo_uncertainty = 100,
		geo_source = NA,
		trial_id = "Patancheru_2010",
		plot_id = paste(trt, r1$Replication.number, sep="-"),
		rep = as.integer(r1$Replication.number),
		crop = "rice",
		variety = "Sampada",
		treatment = trt,
		inoculant = ifelse(trt == "Control", "none", trt),
		inoculated = trt != "Control",
		season = "dry",
		planting_date = "2010-12-22",
		transplanting_date = "2011-01-03",
		transplanting_days = 12,
		harvest_date = "2011-05-31",
		planting_method = "transplanting",
		row_spacing = 25,
		plant_spacing = 25,
		plot_area = 75,
		irrigated = TRUE,
		irrigation_scheduling = "alternate wetting and drying",
		N_fertilizer = 0,
		P_fertilizer = 0,
		K_fertilizer = 0,
		OM_used = TRUE,
		OM_type = "compost;vermicompost;farmyard manure",
		N_organic = 120,
		weeding_times = 3L,
		weeding_dates = "2011-01-13;2011-01-23;2011-02-02",
		soil_texture = "sandy loam",
		soil_sand = 55,
		soil_silt = 17,
		soil_clay = 28,
		plant_height = r1$Plant.height,
		stem_density = r1$No.of.tillers * 10000,
		panicle_length = r1$Panicle.length,
		filled_grains_panicle = r1$Filled.grain,
		seed_weight = r1$Thousand.seed.weight,
		yield = r1$Grain.yield * 10,
		dmy_residue = r1$Stover.yield * 10,
		yield_part = "grain",
		yield_moisture = 0,
		on_farm = FALSE,
		is_survey = FALSE
	)

	droot <- data.frame(
		record_id = d$record_id,
		depth_top = 0,
		depth_bottom = 15,
		root_length = r1$Root.length,
		root_volume = r1$Root.volume,
		dmy_roots = r1$Root.dry.weight * 10
	)
	veg <- r2$Days.after.sowing == 60
	dsoil <- data.frame(
		record_id = d$record_id[match(paste(trimws(r2$Treatment), r2$Replication.number, sep="-"), d$plot_id)],
		DAP = as.integer(r2$Days.after.sowing),
		growth_stage = ifelse(veg, "vegetative", "harvest"),
		depth_top = 0,
		depth_bottom = 15,
		# the columns are exchanged at 60 days
		soil_SOC = ifelse(veg, r2$Nitrogen, r2$OC),
		soil_N_total = ifelse(veg, r2$OC, r2$Nitrogen),
		soil_P = r2$Phosphorus,
		actinomycetes_log10 = r2$Actinomycetes
	)
	dlong <- carobiner::bindr(droot, dsoil)
	stopifnot(!anyNA(dlong$record_id))

	soilmeta <- data.frame(variable="soil_P", method="Olsen")

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}
