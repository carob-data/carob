# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weeding_pass: weeding intervention pass within the crop cycle (first, second)
# weeding_traction: power source / traction class of weeding equipment (none, manual, animal, engine-powered hand tool, 2 wheel tractor, power tiller)

carob_script <- function(path) {

"
Mechanical weed control trials in Mexico

On-farm trials across 4 Mexican states (Chiapas, Oaxaca, Quintana Roo,
Yucatan) and 6 sites, evaluating small-scale farm equipment (hoe, machete,
plow, cultivator, minitiller, rototiller, roto-weeder, trimmer, sprayer,
and an untreated control) for mechanical weed control in maize. For each
tool, the trials measured: weed density before and after each weeding
intervention (plants/m2), maize grain yield sub-samples and moisture, and
the tool's work capacity (area covered, time, and fuel consumption per
treatment). A separate cost-model reference table estimates the annual
ownership, maintenance, and operating cost of each tool.
"

issues <- "
	Soil_preparation codes AC/LC/RQ inferred as reduced tillage, conventional, and slash and burn.
	Tierra Blanca has multiple same-named localities in Chiapas; best-guess coordinates used.
	El Armadillo control rows (12 rows) have no weed density measurements.
	weeding_cost includes only fuel and labour from Weed_Control_Costs_VF.xlsx assumptions, excluding tool ownership/repair.
"

notes <- "
	Sites georeferenced manually (geo_from_source = FALSE).
	Work capacity and fuel consumption (r4b, no Rep) averaged per site x treatment x intervention and merged into d.
	Before/after weeding weed densities (plants/m2 x10000 to plants/ha) stored in long with order and timing.
	Spanish terms translated (Primera/Segunda -> first/second; Criollo -> landrace).
	MISSING: yield, planting_date, harvest_date, and N/P/K fertilizer rates.
	NOT PROCESSED
	Maize_Grain_Yield_VF.xlsx: sub-sample grain weights without sub-sample harvest area.
	Weed_Control_Costs_VF.xlsx: tool cost-model reference table (only fuel price and wage rate used for operating cost).
"

	uri <- "doi:10.71682/10549432"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "weeding_method",
		response_vars = "weeding_time;weeding_cost",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-07-24",
		carob_completion = 70,
		carob_effort = 4
	)

	f3 <- ff[basename(ff) == "Weed_Density_VF.xlsx"]
	f4 <- ff[basename(ff) == "Work_Capacity_and_Fuel_Consumption_VF.xlsx"]

	r3b <- carobiner::read.excel(f3, sheet="Data", na="NA")
	r4b <- carobiner::read.excel(f4, sheet="Data", na="NA")

	# Map weed density base table; keep Density_Ini/Density_fin attached before any merge
	d3b <- data.frame(
		record_id = seq_len(nrow(r3b)),
		country = "Mexico",
		adm1 = r3b$State,
		location = gsub("_", " ", r3b$Site),
		trial_id = r3b$Site,
		# AC = Agricultura de Conservacion; LC = Labranza Convencional; RQ = Roza y Quema
		land_prep_method = carobiner::replace_values(
			r3b$Soil_preparation,
			c("AC", "LC", "RQ"),
			c("reduced tillage", "conventional", "slash and burn")
		),
		variety = r3b$Maize_variety,
		variety_type = ifelse(grepl("Criollo", r3b$Maize_variety), "landrace", "improved"),
		row_spacing = r3b$Row_spacing * 100, # m to cm
		weeding_method = ifelse(r3b$Treatment == "Ctrl", "none", tolower(r3b$Treatment)),
		weeding_traction = carobiner::replace_values(
			r3b$Treatment,
			c("Ctrl", "Hoe", "Machete", "Sprayer", "Plow", "Rototiller", "Minitiller", "Cultivator", "RotoWeeder", "Trimmer"),
			c("none", "manual", "manual", "manual", "animal", "2 wheel tractor", "power tiller", "engine-powered hand tool", "engine-powered hand tool", "engine-powered hand tool")
		),
		weeding_times = as.integer(r3b$N_interv_perf),
		weeding_done = r3b$N_interv_perf > 0,
		weeding_pass = ifelse(r3b$Intervention == "Primera", "first",
			ifelse(r3b$Intervention == "Segunda", "second", r3b$Intervention)),
		rep = as.integer(r3b$Rep),
		dens_ini = r3b$Density_Ini * 10000, # plants/m2 to plants/ha
		dens_fin = r3b$Density_fin * 10000
	)

	# Long format for before/after weed density (extracted directly from d3b before merging)
	d_before <- data.frame(
		record_id = d3b$record_id,
		order = 1L,
		timing = ifelse(is.na(d3b$weeding_pass), "before weeding", paste("before", d3b$weeding_pass, "weeding")),
		weed_density = d3b$dens_ini
	)
	d_after <- data.frame(
		record_id = d3b$record_id,
		order = 2L,
		timing = ifelse(is.na(d3b$weeding_pass), "after weeding", paste("after", d3b$weeding_pass, "weeding")),
		weed_density = d3b$dens_fin
	)
	d_long <- rbind(d_before, d_after)
	d_long <- d_long[!is.na(d_long$weed_density), ]
	d3b$dens_ini <- d3b$dens_fin <- NULL

	geo <- data.frame(
		location = c("El Armadillo", "Tierra Blanca", "Guelache", "Puerto Arturo", "Tixmehuac", "Tlanichico"),
		longitude = c(-93.3867, -92.1759, -96.777457, -89.0664, -89.0850, -96.8064),
		latitude = c(16.7013, 15.3940, 17.214845, 19.6595, 20.2483, 16.9717)
	)
	d3b <- merge(d3b, geo, by="location", all.x=TRUE)
	d3b$geo_from_source <- FALSE

	# r4b has multiple timing readings per site x treatment x intervention without Rep; average before merging
	r4b$Time <- as.numeric(r4b$Time)
	r4b$Fuel_consumption <- as.numeric(r4b$Fuel_consumption)
	d4b <- aggregate(Area ~ State + Site + Treatment + Intervention, data=r4b, FUN=mean)
	d4b_time <- aggregate(Time ~ State + Site + Treatment + Intervention, data=r4b, FUN=function(x) mean(x, na.rm=TRUE))
	d4b_fuel <- aggregate(Fuel_consumption ~ State + Site + Treatment + Intervention, data=r4b, FUN=function(x) mean(x, na.rm=TRUE))
	d4b <- merge(d4b, d4b_time, by=c("State", "Site", "Treatment", "Intervention"), all.x=TRUE)
	d4b <- merge(d4b, d4b_fuel, by=c("State", "Site", "Treatment", "Intervention"), all.x=TRUE)

	to_ha <- 10000 / d4b$Area
	d4 <- data.frame(
		adm1 = d4b$State,
		location = gsub("_", " ", d4b$Site),
		weeding_method = ifelse(d4b$Treatment == "Ctrl", "none", tolower(d4b$Treatment)),
		weeding_pass = ifelse(d4b$Intervention == 1, "first",
			ifelse(d4b$Intervention == 2, "second", as.character(d4b$Intervention))),
		plot_area = d4b$Area,
		weeding_time = to_ha * (d4b$Time / 60), # minutes to hr/ha
		weeding_fuel = to_ha * (d4b$Fuel_consumption / 1000) # mL to L/ha
	)

	# Operating cost (fuel + labour only) from Weed_Control_Costs_VF.xlsx general assumptions
	fuel_price_usd_per_L <- 1.18
	hourly_wage_usd <- 13.33 / 8
	d4$weeding_fuel_cost <- d4$weeding_fuel * fuel_price_usd_per_L
	d4$weeding_labour_cost <- d4$weeding_time * hourly_wage_usd
	d4$weeding_cost <- ifelse(is.na(d4$weeding_fuel_cost), 0, d4$weeding_fuel_cost) + d4$weeding_labour_cost
	d4$currency <- "USD"

	# use the accepted names
	d3b$weeding_method <- carobiner::replace_values(d3b$weeding_method, c(
		"hoe" = "hoeing", "plow" = "plough", "rotoweeder" = "rotary weeder", "sprayer" = "herbicide"
	))
	d4$weeding_method <- carobiner::replace_values(d4$weeding_method, c(
		"hoe" = "hoeing", "plow" = "plough", "rotoweeder" = "rotary weeder", "sprayer" = "herbicide"
	))

	d <- merge(d3b, d4, by=c("adm1", "location", "weeding_method", "weeding_pass"), all.x=TRUE)
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$crop <- "maize"

	carobiner::write_files(path, meta, d, long=d_long, issues=issues, notes=notes)
}
