# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# trap_crop: border/perimeter trap crop species surrounding main plot
# tunnelling_length: mean stemborer tunnel length across 20 maize stems (cm)
# landscape_complexity: landscape complexity gradient class (simple, intermediate, complex)
# predator_formicidae: count of Formicidae predators
# predator_araneae: count of Araneae predators
# predator_coccinellidae: count of Coccinellidae predators
# predator_staphylinidae: count of Staphylinidae predators
# predator_total: total count of stemborer predators
# egg_predation: area of stemborer eggs predated (%)

carob_script <- function(path) {

"
Unpacking the push-pull system: Assessing the contribution of companion crops along a gradient of landscape complexity

The push-pull system, a stimulo-deterrent cropping strategy consisting of intercropping cereals with herbaceous legumes and surrounded by fodder grasses, is presented as a promising crop diversification strategy for smallholder farmers in Africa as it may contribute to maize stemborer Busseola fusca (Fuller) suppression, while improving soil fertility and providing feed for livestock. The push-pull system has often been assessed at plot level and as a package (e.g., maize+Desmodium+Napier grass). However, it is unclear how the system performs in different landscape settings or when companion crops are changed to better meet household needs. Here we evaluate the potential of the push-pull system to suppress maize stemborer infestations in three landscapes in the Rift Valley region of Ethiopia along a gradient of landscape complexity. Within each landscape, experimental plots were established on four representative smallholder farms. At each farm we used a split-plot factorial design with main plots surrounded or not by Napier grass, and subplots consisting of sole maize, maize-bean or maize-Desmodium. We assessed stemborer infestation level and maize grain and stover yields during two years, as well as natural enemies abundance and egg predation at two maize development stages in the second year. In the simple landscape, which was dominated by maize, all treatments had high stemborer infestation levels, irrespective of within-field crop diversity; the presence of Napier grass was associated with higher predator abundance, while egg predation rates were the highest in the maize-bean intercrop. In the intermediate complexity landscape, subplots with sole maize had higher stemborer infestation levels compared to maize-bean or maize-Desmodium. In the complex landscape, infestation levels were low in all treatments. However, none of these effects led to significant differences in maize grain and stover yields among treatments in any of the landscapes. The benefits of the push-pull system accrued from the companion crops (bean, Desmodium and Napier), rather than from stemborer suppression per se. Our findings highlight the importance of the surrounding landscape in mediating the performance of the push-pull system, provide new insights on the contribution of the different components of push-pull system and can guide the design of ecologically intensive agroecosystems.
"

notes <- "
	Coordinates taken from sheet Land_Use (geo_from_source = TRUE).
	Natural enemy counts and egg predation (2015, GrainFilling and Maturity) stored in long; 4 plots lacking yield rows added to d.
	DryGrainYield_T_ha mapped to yield with yield_isfresh = FALSE (moisture percentage not stated).
	MISSING: planting_date, harvest_date, fertilizer rates, and maize stover yield (mentioned in abstract but absent from file).
	NOT PROCESSED
	Land_Use sheet: district-level land-cover composition percentages (3 rows).
"

	uri <- "doi:10.7910/DVN/FRAGBD"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		publication = "doi:10.1016/j.agee.2018.09.012",
		project = NA,
		design = "split-plot factorial",
		data_type = "on-farm experiment",
		treatment_vars = "intercrops;trap_crop",
		response_vars = "tunnelling_length;yield",
		carob_contributor = "Blessing Dzuda",
		carob_date = "2026-09-25",
		carob_completion = 95,
		carob_effort = 4
	)

	f <- ff[basename(ff) == "Kebede et al 2018b.xlsx"]

	r1 <- carobiner::read.excel(f, sheet="Infestation&Yield")
	r2 <- carobiner::read.excel(f, sheet="Land_Use")
	r3 <- carobiner::read.excel(f, sheet="Natural_enemies", na="NA")

	d1 <- data.frame(
		date = as.character(r1$Year),
		farm_id = as.integer(r1$FarmID),
		adm3 = r1$DistrictName,
		landscape_complexity = tolower(r1$LandscapeComplexity),
		napier = ifelse(r1$Napier == "With Napier", "Yes", "No"),
		cs = r1$CroppingSystem,
		tunnelling_length = r1$LengthTunnelling,
		yield = r1$DryGrainYield_T_ha * 1000
	)

	# 2015 natural enemy observations cover 4 plots missing from Infestation&Yield
	ne_plots <- unique(data.frame(
		date = "2015",
		farm_id = as.integer(r3$FarmID),
		adm3 = r3$DistrictName,
		landscape_complexity = tolower(r3$LandscapeComplexity),
		napier = r3$Napier,
		cs = r3$CroppingSystem
	))
	key_cols <- c("date", "farm_id", "adm3", "landscape_complexity", "napier", "cs")
	d <- merge(d1, ne_plots, by=key_cols, all=TRUE)
	d$record_id <- seq_len(nrow(d))

	dlong <- data.frame(
		date = "2015",
		farm_id = as.integer(r3$FarmID),
		adm3 = r3$DistrictName,
		landscape_complexity = tolower(r3$LandscapeComplexity),
		napier = r3$Napier,
		cs = r3$CroppingSystem,
		growth_stage = ifelse(r3$SamplingPeriod == "GrainFilling", "grain filling", tolower(r3$SamplingPeriod)),
		predator_formicidae = as.integer(r3$Formicidae),
		predator_araneae = as.integer(r3$Araneae),
		predator_coccinellidae = as.integer(r3$Coccinellidae),
		predator_staphylinidae = as.integer(r3$Staphylinidae),
		predator_total = as.integer(r3$TotalPredators),
		egg_predation = as.numeric(r3$EggPredation)
	)
	dlong <- merge(dlong, d[, c(key_cols, "record_id")], by=key_cols, all.x=TRUE)
	dlong <- dlong[, c("record_id", "growth_stage", "predator_formicidae", "predator_araneae",
		"predator_coccinellidae", "predator_staphylinidae", "predator_total", "egg_predation")]

	d$country <- "Ethiopia"
	d$trial_id <- paste(d$farm_id, d$date, sep="_")
	d$crop <- "maize"
	d$intercrops <- ifelse(d$cs == "MD", "desmodium", ifelse(d$cs == "MB", "common bean", "none"))
	d$trap_crop <- ifelse(d$napier == "Yes", "napier grass", "none")
	d$treatment <- paste0(
		ifelse(d$cs == "M", "sole maize", ifelse(d$cs == "MB", "maize + common bean", "maize + desmodium")),
		ifelse(d$napier == "Yes", " + napier grass", "")
	)
	d$farm_id <- d$napier <- d$cs <- NULL

	d$adm3 <- carobiner::replace_values(d$adm3, c("WondoGenet", "HawassaZuria"), c("Wondo Genet", "Hawassa Zuria"))
	geo <- data.frame(
		adm3 = r2$Site,
		latitude = r2$N,
		longitude = r2$E
	)
	d <- merge(d, geo, by="adm3", all.x=TRUE)
	d$geo_from_source <- TRUE

	d$pest_species <- "Busseola fusca"
	d$borer_trial <- TRUE
	d$yield_part <- "grain"
	d$yield_isfresh <- FALSE
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE

	carobiner::write_files(path, meta, d, long=dlong, notes=notes)
}
