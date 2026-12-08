# R script for "carob"
# license: GPL (>=3)

## NOTES
# Long-term organic cropping system experiment ("Bodemkwaliteit op zand", BKZ) at WUR-proeflocatie Vredepeel, Netherlands (2000-2016).
# Two systems are compared: standard organic (BIO, 2000-2016) and organic with extra compost (BIOcompost, 2011-2016 on plots 34.1a and 34.2b).
# Yield is the gross fresh weight of the main product from machine harvest of the field and hand harvest of four plots of ca. 2-9 m2 per field (report 2.2.2.1). Marketable yield is corrected for harvest losses, tare and non-marketable parts (spring barley to 15% moisture, canning pea to TM-number 120).
# Fresh main-product yield (Hoofdproduct Vers opbrengst, kg/ha) is stored as yield, dry main-product yield as yield_dry, and dry-matter fraction is converted to yield_moisture = 100 * (1 - DM).
# Marktbare opbrengst is stored as yield_marketable except for silage maize, lucerne, and grass-clover, where the source reports dry matter in that column.
# Organic manure (MEST), irrigation (NEERSLAGOVERSCHOT, 1 Mar-1 Mar hydrological year), and soil chemistry (BODEM) are joined by system, year, and plot. Four plot-years (2000-2003) grew sequential pea and green bean on the same plot, so plot-year manure, irrigation, and soil values apply to both crops.
# Synthetic N, P and K fertilizer (kunstmest) is 0 across all plots. The report (2.1.4.2) also lists borax (10 kg/ha) for all crops, rock salt for sugar beet, epsom salt (bitterzout, Epso Microtop) for carrot (Peen), leek and spring barley, and Mantrac (manganese) for spring barley; these are recorded in fertilizer_type without amounts (except borax in this note). OM_amount is the sum of the manure and compost gifts in kg/ha (see ISSUES for the units); organic P2O5 and K2O are converted to elemental P and K.
# Soil (BODEM) was sampled by Eurofins Agro with 30 cores per field from 0-30 cm in November after harvest (report 2.2.3.2); P, K, Mg and Na are CaCl2-extractable. The soil is a veldpodzol (report 2.1.1).
# Coordinates are for WUR Proeflocatie Vredepeel (51.5429 N, 5.8493 E; not given in the deposit), so geo_from_source = FALSE. geo_uncertainty (2000 m) is a rough estimate, not given in the source: the report only says that the farm is ca. 8 km west of Venray. The source of the coordinates is not documented.

## ISSUES
# Planting and harvest dates are not in the workbook; they are taken from Bijlage 4 of the report (doi:10.18174/440225). Dates written in italics in the report are assumptions based on other years or crops, but the italics are not visible in the text version, so assumed dates are not flagged.
# Two apparent typos in Bijlage 4 are corrected using the neighbouring dates: harvest of spring barley on plot 34.1 in 2013 (2-aug-15 -> 2013-08-02) and planting of carrot on plot 33.1 in 2016 (26-mei-15 -> 2016-05-26).
# For lucerne, grass-clover and hedgerow nursery stock the report gives dates that span more than one year; harvest_date is the final harvest listed in Bijlage 4 and can be later than the year of the row. Boshaag jr1 (not harvested in year 1) has no harvest_date.
# Bijlage 4 gives one set of dates per field and crop. The BIOcompost plots (34.1a, 34.2b) are on the same fields as BIO plots (report 3.12), and they are given the dates of the BIO plot. The report does not state that the compost plots were sown and harvested on the same days, so this is not verified.
# Pea and green bean (2000-2003) are two crops on the same plot in one year; each has its own dates (pea first, then green bean).
# The workbook has Grasklaver as crop for plot 32.2a in 2009 and for plot 32.1b in 2010, but Bijlage 4 lists Luzerne for both and Table 2 of the report lists luzerne for 32.2 in 2009 and grasklaver for 32.1 in 2010 (text 2.1.3.4: lucerne was replaced by grass-clover in 2010). The workbook crop is kept (clover) and the Bijlage 4 dates are used.
# Astilbe and Boshaag (woody hedgerow nursery stock; not harvested in year 1) are not in the terminag crop vocabulary; they are kept as "astilbe" and "hedgerow".
# Grasklaver (grass-clover) as a main crop (2009-2010) is mapped to crop = "clover" with intercropped = TRUE (grass species not named for these years).
# Gras-klaver as cover crop is English ryegrass + white clover from 2011 (report, section 2.1.3.3) and is mapped to "rye grass; white clover". For 2009-2010 the species are not stated, so it stays "clover".
# Vinassekali (VK, potassium vinasse) is not in the terminag OM vocabulary; kept as "vinasse".
# Fresh vegetables have yield_moisture above 90% (up to 92.4%); silage maize fresh yield reaches 62.4 t/ha; K_organic reaches 512.8 kg/ha (liquid cattle manure + vinassekali).
# The micronutrient/magnesium fertilizers are described for the system in general, not per year or plot; they are assumed to apply to every year in which the named crop was grown. Waspeen (2000-2003) is not included for epsom salt because the report only names Peen.
# The report abstract says 2001-2016, whereas the report title and the workbook cover 2000-2016.
# BIOcompost 2011-2013 rows (5 rows) and Boshaag jr1 (2 rows) have NA yield because yields were not recorded / not harvested.
# An empty cover crop cell in GEWAS was compared with the green manure sowing dates (Groenbemesterzaai) in Bijlage 4. In 15 plot-years Bijlage 4 gives a sowing date although the GEWAS cell is empty (green bean 2000 and 2002, barley 2002 and 2013, maize 2008, silage maize 2011-2016, pea 2011-2012, potato 2011, carrot 2014); there cover_crop is NA (species not given) and cover_crop_used is TRUE. All other empty cells agree with Bijlage 4 (no sowing date) and are read as no cover crop (cover_crop = "none"). The pea/bean rows of 2000-2003 are split over several lines in the text of Bijlage 4 and were read by hand.
# In 17 plot-years GEWAS names a cover crop although Bijlage 4 gives no green manure sowing date (e.g. lucerne after potato or leek in 2006-2010, grass-clover after leek in 2011-2016, spring barley after maize 2002 and broccoli 2007). These may be crops sown after the harvest or under-sown, but this is not stated in the report; the GEWAS value is kept.
# Soil clay values "<1" / "< 1" and soil Na values "< 1" / "<6" in BODEM are set to half the detection limit (0.5 and 3; soil_Na = 0.5 is below terminag valid_min of 1).
# The workbook labels all manure gifts (MEST) as m3/ha. Report 2.1.4.2 gives solid manure in tons/ha (25 t/ha for potato and silage maize) and the workbook medians for these crops (25 and 26) agree, so for solid manure (VRM) *1000 gives kg/ha. For liquid manure (RDM) and vinasse (VK) the density is not given and 1000 kg/m3 is assumed.
# Weather (wth): monthly values from Tables 32-35 of the report. Precipitation is from the Vredepeel station, temperature from KNMI Volkel (ca. 20 km away), so the two stations have separate rows. Station coordinates are not given in the report: Vredepeel uses the same estimate as d, and Volkel (51.6586 N, 5.7067 E) is the position of Volkel Airport (WMO 06375) in the KNMI Data Platform station list (dataset waarneemstations, file of 2026-06-15), which is about 16 km from the Vredepeel coordinates (the report says ca. 20 km). It is the current position, not necessarily the one in 2000-2016. Monthly precipitation sums differ by up to 7 mm from the annual totals in Table 32 (cause not stated in the report).
# Mean temperature (Table 35) for 2000 is set to NA: for May-Nov the value exceeds the monthly maximum (Table 34) and for Feb-Dec it differs by 1.2-6.3 degrees C from the mean of Tmin and Tmax, whereas the other years agree to within 1 degree C. Tmin and Tmax of 2000 are kept.

## NEW VARIABLES
# None.

## NOT PROCESSED
# GEWAS: quality parameters (suiker%, vocht%, WIN, TM-getal, owg, tarra%), fresh-weight nutrient concentrations (g N, P2O5, K2O per kg), calculated NPK removal and N fixation formulas, EOS supply calculations, and N-nawerking columns.
# MEST: per-application manure composition, application months/methods, NH3 volatilization, and working/humification coefficients (totals are processed).
# BODEM: seasonal N-min stocks (0-30, 30-60, 60-90 cm), Pw / P-AL, CEC cation saturation percentages, soil S/Ca stocks, and soil B (mixed mg/kg and ug/kg units in source).
# NEMATODEN: plant-parasitic nematode counts per 100 ml soil (2000-2016).
# NAWERKING: calculated nitrogen mineralization after-effects.
# NEERSLAGOVERSCHOT: rainfall, evaporation and precipitation surplus; rainfall is for the 1 Mar-1 Mar hydrological year (same for all plots in a year), whereas terminag "rain" is rainfall between planting and harvest, so it is not mapped. The sheet value equals the March-February sum of the monthly precipitation measured at the Vredepeel station (Bijlage 3, Table 32 of the report; also temperature from KNMI Volkel, ca. 20 km away); these monthly values are in the separate weather table (wth).
# Bijlage 3, Tables 32-35: the long-term mean column (langjarig gem.) and the annual total and mean rows are not processed; they are summaries of the monthly values, not separate observations. The report says that the long-term means (including the precipitation means) are from KNMI Volkel.
# Bijlage 4: cover crop sowing and incorporation dates (Groenbemesterzaai, Groenbemester inwerk) and emergence dates (Opkomst).
# NO3 GRONDWATER: groundwater nitrate concentrations (mg N-NO3/l).
# GRONDWATERSTAND: winter groundwater table depth (2015-2017).
# OS 1998-2016: historical soil organic matter time series starting in 1988.
# OVERZICHT / OVERZICHT COMPOST: summary pivot tables derived from the detail sheets.
# Data rapport _csv_/*.csv: CSV exports of the same Excel sheets (per Readme.txt, formatting/notes are lost in CSV).


carob_script <- function(path) {

"
Biologische teelt op een zuidelijke zandgrond: opbrengst, bemesting, bodemkwaliteit en stikstofverliezen

In deze dataset en het bijbehorende rapport worden de resultaten van het biologische bedrijfssysteem op WUR-proeflocatie Vredepeel in de periode 2001-2016 gepresenteerd met focus op gewasopbrengst, bodemkwaliteit, bemesting en stikstofuitspoeling.
"

	uri <- "doi:10.17026/dans-x3n-64rp"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "WUR",
		publication = "doi:10.18174/440225",
		project = "Bodemkwaliteit op zand",
		design = "six adjacent fields (32.1-34.2), each split into a ploughed half (a or b, the only part reported here) and, since 2011, a non-inversion tillage half. There is no replication (system-level experiment). The BIOcompost plots are on two of the ploughed halves (34.1a, 34.2b) and receive compost with 3000 kg effective organic matter per ha per year (report 2.1.2, Table 30).",
		data_type = "experiment",
		treatment_vars = "treatment;OM_type;OM_amount",
		response_vars = "yield;dmy_total;dmy_residue",
		carob_contributor = "Kudzaishe M. Muzata",
		carob_LLM = "Gemini 4 Neon; Claude Sonnet 5.5",
		carob_date = "2026-12-04",
		carob_completion = 90,
		carob_effort = 5
	)

	f <- ff[basename(ff) == "Data rapport Bodemkwaliteit op zand 2000-2016_Biologisch_Definitief.xlsx"]

	r1 <- carobiner::read.excel(f, sheet="GEWAS", skip=7, col_names=FALSE)
	r1 <- r1[!is.na(r1[[2]]), ]

	crop_map <- c(
		"Aardappel" = "potato",
		"Waspeen" = "carrot",
		"Peen" = "carrot",
		"Suikerbiet" = "sugar beet",
		"Snijmaïs" = "silage maize",
		"Korrelmais" = "maize",
		"Triticale" = "triticale",
		"Conservenerwt" = "pea",
		"Zomergerst" = "barley",
		"Prei" = "leek",
		"Broccoli" = "broccoli",
		"Stamslaboon" = "green bean",
		"Luzerne" = "lucerne",
		"Grasklaver" = "clover",
		"Astilbe" = "astilbe",
		"Boshaag jr1" = "hedgerow",
		"Boshaag jr2" = "hedgerow"
	)
	part_map <- c(
		potato = "tubers",
		carrot = "roots",
		"sugar beet" = "roots",
		"silage maize" = "aboveground biomass",
		maize = "grain",
		triticale = "grain",
		pea = "seed",
		barley = "grain",
		leek = "aboveground biomass",
		broccoli = "flowers",
		"green bean" = "pod",
		lucerne = "aboveground biomass",
		clover = "aboveground biomass",
		astilbe = "aboveground biomass",
		hedgerow = "aboveground biomass"
	)
	cc_map <- c(
		"Gras-klaver" = "clover",
		"Grasklaver" = "clover",
		"Japanse haver" = "black oats",
		"Klaver" = "clover",
		"Luzerne" = "lucerne",
		"Triticale" = "triticale",
		"Zomergerst" = "barley",
		"Zomergerst erwt mengsel" = "barley; pea"
	)

	raw_crop <- trimws(as.character(r1[[5]]))
	cn <- unname(crop_map[raw_crop])
	raw_cc <- trimws(as.character(r1[[30]]))
	
	# Marktbare opbrengst is dry weight for forage maize, lucerne, and grass-clover; keep fresh-weight marketable yield only
	mkt <- as.numeric(r1[[7]])
	mkt[raw_crop %in% c("Snijmaïs", "Luzerne", "Grasklaver")] <- NA_real_

	# Micronutrient and magnesium fertilizers named in the report (section 2.1.4.2); amounts are only given for borax (10 kg/ha)
	ft <- rep("Borax", length(raw_crop))
	ft[raw_crop == "Suikerbiet"] <- "Borax; rock salt"
	ft[raw_crop %in% c("Peen", "Prei", "Zomergerst")] <- "Borax; Magnesium sulfate (epsom salt)"
	ft[raw_crop == "Zomergerst"] <- "Borax; Magnesium sulfate (epsom salt); Mantrac"

	d <- data.frame(
		treatment = trimws(as.character(r1[[1]])),
		year = as.integer(r1[[2]]),
		plot_id = trimws(as.character(r1[[3]])),
		trial_id = paste0("Vredepeel_", as.integer(r1[[2]])),
		LTE_name = "Bodemkwaliteit op zand",
		country = "Netherlands",
		adm1 = "Limburg",
		adm2 = "Venray",
		location = "Vredepeel",
		# classification given in the report (2.1.1): topsoil 93% sand, 4.5% silt, 2.2% clay
		soil_type = "veldpodzol",

		# WUR Proeflocatie Vredepeel experimental farm coordinates
		longitude = 5.8493,
		latitude = 51.5429,
		geo_from_source = FALSE,
		geo_source = "WUR Proeflocatie Vredepeel (location of the experimental farm; coordinates are not in the deposit)",

		# rough radius (m); to be confirmed by curator
		# geo_uncertainty = 2000,
		crop = cn,
		fertilizer_used = TRUE,
		fertilizer_type = ft,
		intercropped = raw_crop == "Grasklaver",
		cover_crop = unname(cc_map[raw_cc]),
		cover_crop_used = !is.na(raw_cc),
		yield = as.numeric(r1[[13]]),
		yield_isfresh = TRUE,
		yield_moisture = (1 - as.numeric(r1[[14]])) * 100,
		yield_dry = as.numeric(r1[[42]]),
		yield_marketable = mkt,
		yield_part = unname(part_map[cn]),
		fwy_residue = as.numeric(r1[[18]]),
		dmy_residue = as.numeric(r1[[43]]),
		dmy_total = as.numeric(r1[[41]]),
		land_prep_method = ifelse(trimws(as.character(r1[[6]])) == "ploegen", "ploughing", NA_character_),
		on_farm = FALSE,
		is_survey = FALSE
	)

	# From 2011 the grass-clover cover crop is English ryegrass + white clover (report, section 2.1.3.3)
	d$cover_crop[raw_cc %in% c("Gras-klaver", "Grasklaver") & d$year >= 2011] <- "rye grass; white clover"
	# Plot-years where Bijlage 4 gives a green manure sowing date (Groenbemesterzaai) but the GEWAS cover crop cell is empty: the species is not given
	gm <- c(
		"2000;34.1;green bean",
		"2002;33.1;green bean",
		"2002;33.2;barley",
		"2008;34.2;maize",
		"2011;33.1;silage maize",
		"2011;34.1;pea",
		"2011;34.2;potato",
		"2012;33.2;silage maize",
		"2012;34.2;pea",
		"2013;32.2;silage maize",
		"2013;34.1;barley",
		"2014;32.1;silage maize",
		"2014;34.1;carrot",
		"2015;34.1;silage maize",
		"2016;34.2;silage maize"
	)
	gm_rows <- is.na(raw_cc) & paste(d$year, sub("[ab]$", "", d$plot_id), d$crop, sep=";") %in% gm
	d$cover_crop[gm_rows] <- NA
	d$cover_crop_used[gm_rows] <- TRUE
	d$cover_crop[is.na(d$cover_crop)] <- "none"

	# Planting (Zaai/plant datum) and harvest (Oogst) dates from Bijlage 4 of the report (doi:10.18174/440225), by year, plot and crop.
	# Plot numbers in the report have no a/b suffix, so the suffix is removed from plot_id to match. Matching ignores treatment, so BIOcompost plots get the dates of the BIO plot (not verified, see ISSUES).
	dates <- read.csv(text=c(
		"year;plot;crop;planting_date;harvest_date",
		"2000;32.1;carrot;2000-05-30;2000-10-20",
		"2000;32.2;sugar beet;2000-04-18;2000-09-27",
		"2000;33.1;silage maize;2000-04-28;2000-09-21",
		"2000;33.2;triticale;1999-10-25;2000-07-21",
		"2000;34.1;green bean;2000-06-27;2000-09-05",
		"2000;34.1;pea;2000-03-21;2000-06-16",
		"2000;34.2;potato;2000-04-20;2000-07-27",
		"2001;32.1;green bean;2001-07-05;2001-09-14",
		"2001;32.1;pea;2001-04-04;2001-06-27",
		"2001;32.2;maize;2001-05-02;2001-10-20",
		"2001;33.1;carrot;2001-06-07;2001-11-10",
		"2001;33.2;potato;2001-04-05;2001-08-28",
		"2001;34.1;sugar beet;2001-04-18;2001-09-24",
		"2001;34.2;barley;2001-03-06;2001-07-25",
		"2002;32.1;sugar beet;2002-04-15;2002-09-17",
		"2002;32.2;potato;2002-04-03;2002-08-02",
		"2002;33.1;green bean;2002-07-02;2002-08-31",
		"2002;33.1;pea;2002-03-16;2002-06-25",
		"2002;33.2;barley;2002-03-27;2002-07-27",
		"2002;34.1;maize;2002-04-23;2002-10-31",
		"2002;34.2;carrot;2002-05-30;2002-12-18",
		"2003;32.1;maize;2003-04-30;2003-10-16",
		"2003;32.2;barley;2003-03-21;2003-07-15",
		"2003;33.1;sugar beet;2003-04-23;2003-09-16",
		"2003;33.2;carrot;2003-05-27;2003-12-11",
		"2003;34.1;potato;2003-04-04;2003-06-30",
		"2003;34.2;green bean;2003-06-30;2003-09-08",
		"2003;34.2;pea;2003-03-18;2003-06-19",
		"2004;32.1;potato;2004-04-13;2004-07-19",
		"2004;32.2;maize;2004-05-19;2004-10-20",
		"2004;33.1;maize;2004-05-19;2004-10-20",
		"2004;33.2;barley;2004-04-14;2004-07-29",
		"2004;34.1;barley;2004-04-14;2004-07-29",
		"2004;34.2;sugar beet;2004-04-14;2004-09-20",
		"2005;32.1;broccoli;2005-06-29;2005-09-19",
		"2005;32.2;sugar beet;2005-04-05;2005-09-15",
		"2005;33.1;barley;2005-03-23;2005-07-19",
		"2005;33.2;hedgerow;2005-04-15;2007-02-07",
		"2005;34.1;lucerne;2005-04-21;2006-06-02",
		"2005;34.2;potato;2005-03-23;2005-08-02",
		"2006;32.1;barley;2006-03-24;2006-07-21",
		"2006;32.2;astilbe;2006-04-22;2006-09-15",
		"2006;33.1;potato;2006-04-06;2006-08-08",
		"2006;33.2;hedgerow;2005-04-15;2007-02-07",
		"2006;34.1;leek;2006-07-07;2006-11-27",
		"2006;34.2;lucerne;2005-08-15;2006-10-16",
		"2007;32.1;hedgerow;2007-04-23;2008-11-26",
		"2007;32.2;barley;2007-04-02;2007-07-16",
		"2007;33.1;lucerne;2006-08-18;2008-05-27",
		"2007;33.2;potato;2007-03-28;2007-07-04",
		"2007;34.1;broccoli;2007-07-06;2007-11-13",
		"2007;34.2;leek;2007-06-28;2007-12-11",
		"2008;32.1;hedgerow;2007-04-23;2008-11-26",
		"2008;32.2;potato;2008-04-11;2008-08-08",
		"2008;33.1;leek;2008-06-12;2008-12-10",
		"2008;33.2;lucerne;2007-08-15;2008-10-31",
		"2008;34.1;broccoli;2008-05-06;2008-08-07",
		"2008;34.2;maize;2008-04-22;2008-10-10",
		"2009;32.1;potato;2009-04-02;2009-08-01",
		"2009;32.2;clover;2008-08-11;2009-10-15",
		"2009;33.1;maize;2009-04-25;2009-10-10",
		"2009;33.2;leek;2009-06-15;2009-12-10",
		"2009;34.1;barley;2009-03-19;2009-08-01",
		"2009;34.2;broccoli;2009-04-10;2009-08-07",
		"2010;32.1;clover;2009-08-18;2010-10-15",
		"2010;32.2;leek;2010-06-24;2010-11-01",
		"2010;33.1;leek;2010-05-14;2010-09-14",
		"2010;33.2;silage maize;2010-05-08;2010-10-14",
		"2010;34.1;potato;2010-04-02;2010-09-01",
		"2010;34.2;barley;2010-03-25;2010-08-10",
		"2011;32.1;leek;2011-06-22;2011-10-24",
		"2011;32.2;barley;2011-03-22;2011-08-01",
		"2011;33.1;silage maize;2011-05-02;2011-09-30",
		"2011;33.2;carrot;2011-05-25;2011-11-29",
		"2011;34.1;pea;2011-04-09;2011-06-28",
		"2011;34.2;potato;2011-03-30;2011-07-12",
		"2012;32.1;barley;2012-03-15;2012-07-24",
		"2012;32.2;carrot;2012-05-23;2012-11-19",
		"2012;33.1;potato;2012-03-23;2012-07-26",
		"2012;33.2;silage maize;2012-05-07;2012-09-29",
		"2012;34.1;leek;2012-06-27;2012-11-01",
		"2012;34.2;pea;2012-03-16;2012-06-22",
		"2013;32.1;carrot;2013-05-23;2013-11-01",
		"2013;32.2;silage maize;2013-05-08;2013-10-16",
		"2013;33.1;pea;2013-04-01;2013-06-28",
		"2013;33.2;potato;2013-04-10;2013-08-28",
		"2013;34.1;barley;2013-04-04;2013-08-02",
		"2013;34.2;leek;2013-06-28;2013-11-27",
		"2014;32.1;silage maize;2014-05-02;2014-10-02",
		"2014;32.2;potato;2014-03-28;2014-08-11",
		"2014;33.1;leek;2014-06-26;2014-11-14",
		"2014;33.2;pea;2014-03-21;2014-06-20",
		"2014;34.1;carrot;2014-05-21;2014-10-09",
		"2014;34.2;barley;2014-03-17;2014-07-26",
		"2015;32.1;potato;2015-04-11;2015-08-25",
		"2015;32.2;pea;2015-04-16;2015-07-09",
		"2015;33.1;barley;2015-03-24;2015-08-01",
		"2015;33.2;leek;2015-06-25;2015-11-16",
		"2015;34.1;silage maize;2015-05-05;2015-10-12",
		"2015;34.2;carrot;2015-05-29;2015-11-16",
		"2016;32.1;pea;2016-03-22;2016-06-13",
		"2016;32.2;leek;2016-07-08;2016-11-01",
		"2016;33.1;carrot;2016-05-26;2016-11-24",
		"2016;33.2;barley;2016-03-21;2016-07-25",
		"2016;34.1;potato;2016-04-08;2016-08-05",
		"2016;34.2;silage maize;2016-05-04;2016-09-20"
	), sep=";", colClasses="character")

	i <- match(paste(d$year, sub("[ab]$", "", d$plot_id), d$crop), paste(dates$year, dates$plot, dates$crop))
	d$planting_date <- dates$planting_date[i]
	d$harvest_date <- dates$harvest_date[i]
	# hedgerow nursery stock is not harvested in year 1 (the harvest in the report is at the end of year 2)
	d$harvest_date[raw_crop == "Boshaag jr1"] <- NA

	# Organic manure and synthetic fertilizer (sheet MEST)
	r2 <- carobiner::read.excel(f, sheet="MEST", skip=7, col_names=FALSE)
	r2 <- r2[r2[[1]] %in% c("BIO", "BIOcompost"), ]
	om_map <- c(RDM = "liquid manure", VRM = "farmyard manure", compost = "compost", VK = "vinasse")
	om_types <- mapply(function(x1, x2, x3) {
		v <- unique(unname(om_map[c(x1, x2, x3)]))
		v <- v[!is.na(v)]
		if (length(v) == 0) "none" else paste(v, collapse="; ")
	}, trimws(as.character(r2[[6]])), trimws(as.character(r2[[21]])), trimws(as.character(r2[[36]])), USE.NAMES=FALSE)

	# Gifts are labelled m3/ha in the workbook, but solid manure is in tons/ha (report 2.1.4.2); *1000 is exact for solid manure and assumes 1000 kg/m3 for liquid manure and vinasse. Compost is in ton/ha (* 1000 kg/t)
	g1 <- as.numeric(r2[[7]]); g1[is.na(g1)] <- 0
	g2 <- as.numeric(r2[[22]]); g2[is.na(g2)] <- 0
	gc <- as.numeric(r2[[37]]); gc[is.na(gc)] <- 0
	om_amt <- (g1 + g2 + gc) * 1000

	d_mest <- data.frame(
		treatment = trimws(as.character(r2[[1]])),
		year = as.integer(r2[[2]]),
		plot_id = trimws(as.character(r2[[3]])),
		N_fertilizer = as.numeric(r2[[59]]),
		P_fertilizer = as.numeric(r2[[60]]),
		K_fertilizer = as.numeric(r2[[61]]),
		N_organic = as.numeric(r2[[51]]),
		P_organic = as.numeric(r2[[52]]) / 2.29,
		K_organic = as.numeric(r2[[53]]) / 1.2051,
		OM_type = om_types,
		OM_amount = om_amt,
		OM_used = om_amt > 0
	)
	d <- merge(d, d_mest, by=c("treatment", "year", "plot_id"), all.x=TRUE)

	# Rainfall (1 Mar - 1 Mar hydrological year) and irrigation (sheet NEERSLAGOVERSCHOT)
	r3 <- carobiner::read.excel(f, sheet="NEERSLAGOVERSCHOT", skip=6, col_names=FALSE)
	r3 <- r3[r3[[1]] %in% c("BIO", "BIOcompost"), ]
	d_irr <- data.frame(
		treatment = trimws(as.character(r3[[1]])),
		year = as.integer(r3[[2]]),
		plot_id = trimws(as.character(r3[[3]])),
		irrigation_amount = as.numeric(r3[[6]]),
		irrigated = as.numeric(r3[[6]]) > 0
	)
	d <- merge(d, d_irr, by=c("treatment", "year", "plot_id"), all.x=TRUE)

	# Soil fertility measurements (sheet BODEM)
	r4 <- carobiner::read.excel(f, sheet="BODEM", skip=6, col_names=FALSE)
	r4 <- r4[r4[[1]] %in% c("BIO", "BIOcompost"), ]
	clay_chr <- trimws(as.character(r4[[47]]))
	clay_chr[clay_chr %in% c("<1", "< 1")] <- "0.5"
	na_chr <- trimws(as.character(r4[[41]]))
	na_chr[na_chr == "< 1"] <- "0.5"
	na_chr[na_chr == "<6"] <- "3"
	d_soil <- data.frame(
		treatment = trimws(as.character(r4[[1]])),
		year = as.integer(r4[[2]]),
		plot_id = trimws(as.character(r4[[3]])),
		soil_SOM = as.numeric(r4[[16]]),
		soil_N_total = as.numeric(r4[[17]]),
		# g/kg -> %
		soil_C_total = as.numeric(r4[[20]]) / 10,
		soil_P = as.numeric(r4[[25]]),
		soil_K = as.numeric(r4[[27]]),
		# mmol+/kg -> cmol(+)/kg
		soil_CEC = as.numeric(r4[[30]]) / 10,
		soil_pH_KCl = as.numeric(r4[[36]]),
		soil_Mg = as.numeric(r4[[40]]),
		soil_Na = as.numeric(na_chr),
		soil_clay = as.numeric(clay_chr),
		soil_silt = as.numeric(r4[[48]]),
		soil_sand = as.numeric(r4[[49]])
	)

	# P, K, Mg and Na are CaCl2-extractable (Eurofins Agro; report 2.2.3.2)
	# The soil lab (Eurofins Agro) measured P, K, Mg and Na by extracting them with a calcium chloride solution.
	
	d_soil$soil_P_method <- ifelse(is.na(d_soil$soil_P), NA_character_, "CaCl2")
	# soil was sampled in November after harvest
	has_soil <- rowSums(!is.na(d_soil[, grep("^soil_", names(d_soil))])) > 0
	d_soil$soil_sample_date <- ifelse(has_soil, paste0(d_soil$year, "-11"), NA_character_)
	d <- merge(d, d_soil, by=c("treatment", "year", "plot_id"), all.x=TRUE)

	# Monthly weather (report Bijlage 3): precipitation measured at the Vredepeel station (Table 32);
	# minimum, maximum and mean temperature from KNMI station Volkel, ca. 20 km away (Tables 33-35).
	# Monthly precipitation is the total for the month; temperatures are monthly means of the daily values.
	w <- read.csv(text=c(
		"year;month;prec;tmin;tmax;temp",
		"2000;1;50;1.3;7.5;NA",
		"2000;2;106;2.6;9;NA",
		"2000;3;66;3.3;10.2;NA",
		"2000;4;57;5.9;15.7;NA",
		"2000;5;95;10.7;20.5;NA",
		"2000;6;66;11.9;22.3;NA",
		"2000;7;83;12.1;19.9;NA",
		"2000;8;65;12.5;23.1;NA",
		"2000;9;60;12.1;20;NA",
		"2000;10;91;7.8;14.2;NA",
		"2000;11;60;5;9.9;NA",
		"2000;12;57;2.5;6.5;NA",
		"2001;1;63;0.3;5.3;2.8",
		"2001;2;70;1.9;7.8;4.7",
		"2001;3;90;2.9;8.8;5.9",
		"2001;4;78;5;12.2;8.6",
		"2001;5;20;9.4;20.6;15",
		"2001;6;38;10.3;20.5;15.4",
		"2001;7;68;14;24.4;19.2",
		"2001;8;71;13.5;24.6;19.1",
		"2001;9;175;10.1;16.7;13.4",
		"2001;10;52;10.3;18;14.1",
		"2001;11;75;3.1;9.2;6.2",
		"2001;12;72;-0.2;5.2;2.5",
		"2002;1;75;2;6.5;4.3",
		"2002;2;128;3.9;10;6.7",
		"2002;3;34;3;11.5;7.3",
		"2002;4;53;4.6;14.6;9.6",
		"2002;5;60;9.3;18.4;13.8",
		"2002;6;60;12.1;22.4;17.3",
		"2002;7;94;13.1;23.2;18.1",
		"2002;8;87;14;24.3;19.1",
		"2002;9;39;9.9;19.9;14.9",
		"2002;10;65;5.8;13.5;9.7",
		"2002;11;92;5.9;10.6;8.2",
		"2002;12;115;0.9;6;3.5",
		"2003;1;89;-0.7;5;2.2",
		"2003;2;15;-1.7;6.8;2.5",
		"2003;3;43;2.7;13.7;8.2",
		"2003;4;53;4.7;16.1;10.4",
		"2003;5;89;9.7;18.5;14.1",
		"2003;6;69;13.3;25.1;19.2",
		"2003;7;52;14;24.8;19.4",
		"2003;8;47;13.6;26.2;19.9",
		"2003;9;30;9;21.4;15.2",
		"2003;10;83;3.3;11.5;7.4",
		"2003;11;43;4.9;10.9;7.9",
		"2003;12;81;0.6;6.6;3.6",
		"2004;1;92;1.2;5.5;3.3",
		"2004;2;73;1.3;7.5;4.4",
		"2004;3;51;1.5;10.2;5.9",
		"2004;4;63;5.9;16.2;11.1",
		"2004;5;48;7.5;18;12.7",
		"2004;6;74;11.4;20.5;15.9",
		"2004;7;98;12.9;21.9;17.4",
		"2004;8;96;14.8;24.3;19.5",
		"2004;9;83;10.9;20.3;15.6",
		"2004;10;39;7.7;15.3;11.5",
		"2004;11;96;2.7;8.9;5.8",
		"2004;12;65;0.1;4.8;2.5",
		"2005;1;62;2.5;6.9;4.7",
		"2005;2;87;-0.7;4.6;1.9",
		"2005;3;48;3.3;10.5;6.9",
		"2005;4;60;5.8;16;10.9",
		"2005;5;50;7.9;18.6;13.3",
		"2005;6;64;11.8;23.2;17.5",
		"2005;7;94;13.9;23.3;18.6",
		"2005;8;66;12.1;21.3;16.7",
		"2005;9;34;10.4;22.1;16.3",
		"2005;10;34;9.4;18.4;13.9",
		"2005;11;59;3;9;6",
		"2005;12;33;1.3;5.1;3.2",
		"2006;1;22;-2;4;1",
		"2006;2;78;0.6;4.5;2.5",
		"2006;3;73;0.8;7.8;4.3",
		"2006;4;36;4.3;13.1;8.7",
		"2006;5;110;10.1;19.5;14.8",
		"2006;6;19;11.9;22.7;17.3",
		"2006;7;18;16.1;29.7;22.9",
		"2006;8;157;12.4;20.6;16.5",
		"2006;9;8;13;23.8;18.4",
		"2006;10;84;10;17.1;13.5",
		"2006;11;82;5.8;11.8;8.8",
		"2006;12;76;3.7;8.8;6.3",
		"2007;1;106;4.3;8.8;6.5",
		"2007;2;97;3.5;9.2;6.1",
		"2007;3;50;3.6;12.3;7.9",
		"2007;4;0;6;21.3;13.7",
		"2007;5;122;10.2;19.3;14.8",
		"2007;6;83;14.1;22.6;18.4",
		"2007;7;134;12.7;21.4;17",
		"2007;8;66;12.6;21.9;17.2",
		"2007;9;52;9.3;18.1;13.7",
		"2007;10;45;6;14.2;10.1",
		"2007;11;68;3.7;9.1;6.4",
		"2007;12;56;1.2;6;3.6",
		"2008;1;68;3.5;8.1;5.8",
		"2008;2;51;1.5;9.4;5.5",
		"2008;3;88;3;8.6;5.8",
		"2008;4;39;4.6;14;9.3",
		"2008;5;86;10.2;22.2;16.2",
		"2008;6;38;11.9;22.4;17.1",
		"2008;7;98;13.7;23.2;18.5",
		"2008;8;76;13.8;22.6;18.2",
		"2008;9;58;9.1;18.9;14",
		"2008;10;61;6;14.1;10",
		"2008;11;49;4.3;9.1;6.7",
		"2008;12;26;-0.6;4.6;2",
		"2009;1;44;-3.3;3.5;0.1",
		"2009;2;59;1;6.3;3.6",
		"2009;3;64;2.3;10.2;6.2",
		"2009;4;27;6.9;19.2;13",
		"2009;5;24;9;19.7;14.3",
		"2009;6;72;11.2;21.2;16.2",
		"2009;7;101;13.7;24.1;18.9",
		"2009;8;34;13;25.1;19.1",
		"2009;9;21;10;20.5;15.2",
		"2009;10;103;6.1;14.3;10.2",
		"2009;11;138;6.6;12.1;9.3",
		"2009;12;87;-0.3;4.9;2.3",
		"2010;1;37;-2.9;1.7;-0.6",
		"2010;2;67;-0.5;4.4;1.9",
		"2010;3;64;2.5;10.3;6.4",
		"2010;4;20;3.7;16.2;10",
		"2010;5;73;6.5;15.5;11",
		"2010;6;9;11.1;23.4;17.3",
		"2010;7;74;14.6;26.5;20.6",
		"2010;8;159;11.9;21.4;16.6",
		"2010;9;85;9.2;17.8;13.5",
		"2010;10;70;5.8;14.2;10",
		"2010;11;145;3.2;8.3;5.8",
		"2010;12;41;-4.7;0.4;-2.2",
		"2011;1;84;0.5;5.7;3.1",
		"2011;2;61;1.5;6.7;3.9",
		"2011;3;22;1.8;11.8;6.8",
		"2011;4;15;6.6;19.9;13.3",
		"2011;5;14;9.3;20.5;14.9",
		"2011;6;62;11.7;21.6;16.7",
		"2011;7;100;12;20.5;16.3",
		"2011;8;135;12.4;22.6;17.5",
		"2011;9;36;10.7;20.9;15.8",
		"2011;10;86;7.3;15.7;11.5",
		"2011;11;13;3.5;11.6;7.5",
		"2011;12;146;4;7.9;5.9",
		"2012;1;110;1.8;6.8;4.3",
		"2012;2;17;-3;4;0.5",
		"2012;3;19;3.5;13.3;8.4",
		"2012;4;75;5;13.1;9",
		"2012;5;104;10.3;20;15.2",
		"2012;6;105;11.2;19.7;15.4",
		"2012;7;158;13.1;22.3;17.7",
		"2012;8;45;13.4;24.6;19",
		"2012;9;68;9.2;19.1;14.2",
		"2012;10;68;6.8;15.3;11",
		"2012;11;40;3.9;10.3;7.1",
		"2012;12;143;2.6;7.6;5.1",
		"2013;1;47;-0.2;4.5;2.2",
		"2013;2;70;-0.4;4;1.8",
		"2013;3;30;-0.6;6.8;3.1",
		"2013;4;28;4.4;14.5;9.4",
		"2013;5;49;8.4;17.3;12.8",
		"2013;6;46;11.9;22.1;17",
		"2013;7;32;15.4;26.5;20.9",
		"2013;8;22;13.7;25.2;19.5",
		"2013;9;122;10.1;20.1;15.1",
		"2013;10;92;9.8;17.1;13.4",
		"2013;11;85;3.7;9.2;6.5",
		"2013;12;88;3.2;8.7;6",
		"2014;1;44;3.1;8.8;6",
		"2014;2;40;3.9;10.4;7.2",
		"2014;3;18;3.7;15.4;9.5",
		"2014;4;26;7.5;18.8;13.1",
		"2014;5;122;9.6;18.8;14.2",
		"2014;6;66;11.6;22.6;17.1",
		"2014;7;172;16.2;26.2;21.2",
		"2014;8;141;11.8;21.3;16.5",
		"2014;9;21;11.9;22.3;17.1",
		"2014;10;79;10.6;17.9;14.3",
		"2014;11;37;5.5;12.1;8.8",
		"2014;12;110;2.7;7;4.8",
		"2015;1;124;1.7;6.4;4",
		"2015;2;51;0.1;6.6;3.4",
		"2015;3;77;2.2;11;6.6",
		"2015;4;23;3.7;16.1;9.9",
		"2015;5;46;8.8;19.2;14",
		"2015;6;36;11.9;22.6;17.3",
		"2015;7;66;14.5;25.1;19.8",
		"2015;8;151;14.4;25.3;19.9",
		"2015;9;91;9.6;19.1;14.4",
		"2015;10;45;6.4;14.7;10.5",
		"2015;11;119;7.3;13.4;10.3",
		"2015;12;49;7.3;12.4;9.8",
		"2016;1;137;1.6;6.6;4.1",
		"2016;2;126;2.5;8.6;5.5",
		"2016;3;61;1.9;10.1;6",
		"2016;4;55;4.5;14.7;9.6",
		"2016;5;86;10.4;21.2;15.8",
		"2016;6;185;14.6;23.1;18.8",
		"2016;7;56;14.7;25.1;19.9",
		"2016;8;52;13.4;24.2;18.8",
		"2016;9;21;12.1;25;18.6",
		"2016;10;41;6.8;14.7;10.8",
		"2016;11;82;2.8;9.4;6.1",
		"2016;12;24;2;8.4;5.2"
	), sep=";")
	w$date <- sprintf("%d-%02d", w$year, w$month)
	# Station coordinates are not in the report. Vredepeel: same estimate as in d (the experimental farm).
	# Volkel: 51.6586 N, 5.7067 E, the position of "Volkel Airport" (WMO 06375, WIGOS 0-20000-0-06375) in the KNMI Data Platform station list (dataset waarneemstations, file STD___OPER_P___OBS_____L2_20260615.nc). This is the current station position and may differ from the position in 2000-2016.
	w1 <- data.frame(station_id="Vredepeel", station_name="WUR Proeflocatie Vredepeel", date=w$date, prec=w$prec,
		longitude=5.8493, latitude=51.5429)
	w2 <- data.frame(station_id="Volkel", station_name="KNMI Volkel", date=w$date, tmin=w$tmin, tmax=w$tmax, temp=w$temp,
		longitude=5.7067, latitude=51.6586)
	wth <- merge(w1, w2, all=TRUE)

	d$year <- NULL
	carobiner::write_files(path, meta, d, wth=wth)
}
