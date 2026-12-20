# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# filled_grain: filled grains per plant.
# root_length: root length as recorded (metadata unit string "mm_2").
# root_volume: root volume (cm3/m2).
# actinomycetes_log10: rhizosphere actinomycete count (log10 CFU/g soil) at 60 and 120 DAS in long table.


carob_script <- function(path) {

"
Data on plant growth-promoting traits of Streptomyces with biocontrol potential isolated from herbal vermicompost

This dataset contains the three Streptomyces (CAI-21, CAI-26 and MMA-32) were characterised for their physiological traits (tolerance of salinity, temperature, pH and resistance to antibiotics) and further evaluated in the field for their PGP of rice, grown by a system of rice intensification methods. When evaluated for their PGP activity on seedlings of   The crop was harvested manually and observed for plant height, number of tillers (m_2), panicle length, panicle weight, filled grain number, filled grain weight, 1000 seed weight, grain yield, stover yield and total dry matter. Root samples were collected from the top 15 cm soil profile and analysed for root length density, volume and dry weight. Soil samples were collected from 0 to 15 cm soil profile at 75 DAT and at harvesting. These were analysed for soil chemistry (% organic carbon, available phosphorous and total nitrogen as per the protocols and biological analysis (dehydrogenase activity, microbial biomass nitrogen and microbial biomass carbon. For actinomycete counts, the soil samples (10 g) were serially suspended in 90 ml of physiological saline (0.85% NaCl) in a flask and placed on an orbital shaker (at 100 rpm with 25 mm throw) at room temperature (28 to O28C) for 1 h. At the end of shaking, the soil samples were serially diluted 10-fold up to 106 dilution with physiological saline.         Experiment location on Google Map
"

issues <- "
	Confirm the 60 DAS Nitrogen/OC column swap against the paper (doi:10.1080/09583157.2012.719151).
	Root length metadata unit string is \"mm_2\" (ambiguous; kept as recorded under root_length).
"

notes <- "
	SRI rice trial of three Streptomyces strains (CAI-21, CAI-26, MMA-32) and control at ICRISAT Patancheru.
	Grain, stover, and root dry weight converted from g/m2 to kg/ha (stover mapped to fwy_residue); tillers/m2 x10000 -> stem_density (5.8-6.0M/ha > terminag valid_max, plausible for rice).
	Rhizosphere soil (0-15 cm) at 60 DAS (\"Vegitative\", N and OC swapped back to match units) and 120 DAS stored in long.
	Plots with NA grain yield but other measurements are kept as recorded.
	ICRISAT Patancheru coordinates (17.511, 78.275; geo_from_source = FALSE, geo_uncertainty = 2000 m) assigned.
	Missing: Variety, year/dates, fertilizer rates, irrigation, yield_moisture, and experimental design are not reported.
	Not processed: Effect of Streptomyces strains on Rice seed.xlsx: laboratory seed germination assay (10 reps).
	Not processed: Panicle weight and Filled grain weight (g/plant): plant density is unreported, so cannot convert to kg/ha.
"

	uri <- "doi:10.21421/D2/Q0IG17"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICRISAT",
		publication = "doi:10.1080/09583157.2012.719151",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "inoculant;inoculated",
		response_vars = "yield;fwy_residue;plant_height;stem_density;dmy_roots",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f2 <- ff[basename(ff) == "Effect of Streptomyces strains on soil chemical.xlsx"]
	f3 <- ff[basename(ff) == "Effect of Streptomyces strains on the morphology.xlsx"]

	r2 <- carobiner::read.excel(f2, na="NA")
	r3 <- carobiner::read.excel(f3, na="NA")

	trt <- trimws(as.character(r3$Treatment))
	d <- data.frame(
		record_id = seq_len(nrow(r3)),
		treatment = trt,
		rep = as.integer(r3[["Replication number"]]),
		plant_height = as.numeric(r3[["Plant height"]]),
		stem_density = as.numeric(r3[["No of tillers"]]) * 10000,
		panicle_length = as.numeric(r3[["Panicle length"]]),
		filled_grain = as.numeric(r3[["Filled grain"]]),
		seed_weight = as.numeric(r3[["Thousand seed weight"]]),
		yield = as.numeric(r3[["Grain yield"]]) * 10,
		fwy_residue = as.numeric(r3[["Stover yield"]]) * 10,
		root_length = as.numeric(r3[["Root length"]]),
		root_volume = as.numeric(r3[["Root volume"]]),
		dmy_roots = as.numeric(r3[["Root dry weight"]]) * 10,
		inoculated = trt != "Control",
		inoculant = ifelse(trt == "Control", "none", trt),
		crop = "rice",
		yield_part = "grain",
		country = "India",
		adm1 = "Telangana",
		adm2 = "Sangareddy",
		location = "Patancheru",
		latitude = 17.511,
		longitude = 78.275,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "gazetteer",
		trial_id = "Patancheru_rice",
		on_farm = FALSE,
		is_survey = FALSE
	)

	veg <- trimws(as.character(r2$Stage)) == "Vegitative"
	# 60 DAS Nitrogen and OC columns are transposed relative to the stated units (ppm vs %)
	oc <- as.numeric(r2$OC)
	nn <- as.numeric(r2$Nitrogen)
	oc[veg] <- as.numeric(r2$Nitrogen[veg])
	nn[veg] <- as.numeric(r2$OC[veg])

	dkey <- paste(d$treatment, d$rep, sep="|")
	skey <- paste(trimws(as.character(r2$Treatment)), as.integer(r2[["Replication number"]]), sep="|")
	dlong <- data.frame(
		record_id = d$record_id[match(skey, dkey)],
		DAP = as.integer(r2[["Days after sowing"]]),
		growth_stage = ifelse(veg, "vegetative", "harvest"),
		depth_top = 0,
		depth_bottom = 15,
		soil_SOC = oc,
		soil_N_total = nn,
		soil_P = as.numeric(r2$Phosphorus),
		actinomycetes_log10 = as.numeric(r2$Actinomycetes)
	)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
