# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# production_cost: total cost of production, including inputs, land, equipment, and family and hired labour (currency/ha)
# n_equipment: number of types of farm equipment used

carob_script <- function(path) {

"
Replication Data for: Assessing rice production sustainability performance indicators and their gaps in twelve sub-Saharan African countries

In this paper, we quantified five sustainability performance indicators (grain yield, net profit, labor productivity, and nitrogen (N) and phosphorus (P) use efficiencies) to benchmark rice production systems in SSA.
"

issues <- "
	All values are based on farmer recall, and fertilizer rates of up to 500 kg N/ha remain; kept as reported.
	Seven records are exact copies of another record. They were kept, because the paper also has 2907 farmers and many of the values are averages for a hub.
	The source of most coordinates is not known. They are 37 km from the town of Tillaberi and 31 km from Kano in GeoNames, but the hubs are large areas.
"

notes <- "
	The survey was about the rainy season of 2013-2014 (paper, Methods). The dataset metadata say 2019-2021, which must be wrong as the paper used the same 2907 farmers.
	The data have no farmer identifier; hhid is the row number in the source file.
	A trial_id is a hub.
	N, P and K were rounded to whole kg/ha in the source. fertilizer_used is also TRUE if the rate is 0 after rounding but the nutrient use efficiency is larger than 0.
	Set to NA: N, P and K of the three records with more than 600 kg N/ha (N was 976, 836, 774; P 105, 51, 81; K 199, 97, 153), as these amounts cost far more than the total production cost that is given.
	Set to NA: production costs that do not match yield, price and profit (13054.06 and 8858.347 in Ndop, -59.56029 in Kano), and a crop price of 0 (Ambohibary).
	The coordinates of Ambohibary were in the Itasy region. They were replaced with those of the commune in Vakinankaratra.
	NOT PROCESSED
	laborprod, nue, pue: computed from yield, labour, N and P.
	applyN, applyP, applyK: the same as N, P or K being larger than 0.
"

	uri <- "doi:10.7910/DVN/6K4AB4"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "AfricaRice",
		publication = "doi:10.1016/j.fcr.2021.108263",
		project = "AfricaRice",
		carob_date = "2025-09-07",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;net_benefit;labour",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100,
		carob_LLM = "Claude Opus 5.6"
	)

	f <- ff[basename(ff) == "Assessing rice production sustainability performance indicators.xls"]
	r <- carobiner::read.excel(f)

	d <- data.frame(
		hhid = as.character(1:nrow(r)),
		trial_id = paste(r$country, r$hub, sep="-"),
		country = r$country,
		location = r$hub,
		season = "wet",
		planting_date = "2013",
		irrigated = r$domain == "Irrigated",
		# all systems are lowland rice: irrigated or rainfed (paper, Tables 1 and 2)
		landscape_position = "lowland",
		N_fertilizer = r$elementalN,
		P_fertilizer = r$elementalP,
		K_fertilizer = r$elementalK,
		fertilizer_used = (r$elementalN > 0) | (r$elementalP > 0) | (r$elementalK > 0) | (!is.na(r$nue) & r$nue > 0) | (!is.na(r$pue) & r$pue > 0),
		seed_rate = r$qseed,
		seed_source = ifelse(r$certified == "Yes", "certified", "not certified"),
		herbicide_used = r$useherb == "Yes",
		insecticide_used = r$useinect == "Yes",
		labour = r$laborinput,
		n_equipment = as.integer(r$equipments),
		yield = r$yield,
		crop_price = r$sprice,
		production_cost = r$TCP,
		net_benefit = r$profit,
		currency = "USD",
		on_farm = TRUE,
		is_survey = TRUE,
		crop = "rice",
		yield_part = "grain",
		yield_moisture = as.numeric(NA),
		# production as recalled by the farmer
		yield_isfresh = TRUE
	)

	# clear errors, see notes
	i <- which(d$N_fertilizer > 600)
	d[i, c("N_fertilizer", "P_fertilizer", "K_fertilizer")] <- NA
	d$production_cost[which(d$production_cost > 8000 | d$production_cost < 0)] <- NA
	d$crop_price[which(d$crop_price == 0)] <- NA

	geo <- data.frame(
		location = c("Ndop", "Man", "Gagnoa", "Navrongo", "Kumasi", "Ambohibary", "Ankazomiriotra", "Sikasso", "Tillabéri", "Nassarawa", "Kano", "Kahama", "Région des Plateaux", "Région Maritime", "Glazoue", "Kouroumari", "Dagana", "Bo (South) and Kenema (East)"),
		longitude = c(10.4447, -7.5517, -5.9862, -1.068, -1.6233, 47.146, 46.4908, -5.6778, 1.3432, 7.7055, 8.3791, 32.6012, 1.1682, 1.4135, 2.2439, -6.0384, -15.5040, -11.1960),
		latitude = c(6.0009, 7.4547, 6.1015, 10.8586, 6.6986, -19.617, -19.6918, 11.3166, 14.5198, 8.5338, 11.7554, -3.829, 7.5056, 6.2566, 7.9733, 14.9073, 16.5103, 7.863),
		country = c("Cameroun", "Cote d'ivoire", "Cote d'ivoire", "Ghana", "Ghana", "Madagascar", "Madagascar", "Mali", "Niger", "Nigeria", "Nigeria", "Tanzania", "Togo", "Togo", "Benin", "Mali", "Senegal", "Sierra Leone"),
		geo_from_source = FALSE,
		geo_source = "source not recorded"
	)
	geo$geo_source[geo$location == "Ambohibary"] <- "https://en.wikipedia.org/wiki/Ambohibary,_Antsirabe_II"

	d <- merge(d, geo, by=c("country", "location"), all.x=TRUE)

	d$country[d$country == "Cameroun"] <- "Cameroon"
	d$country[d$country == "Cote d'ivoire"] <- "Côte d'Ivoire"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
