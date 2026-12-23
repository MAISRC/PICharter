#CREATING FROM THE DB (AS CREATED BY DBCLEANUPLEGACYJAN2024.R ORIGINALLY AND BY THE SUBMISSION APPROVAL PROCESS THEREAFTER) THE LAKES_SUMMARIES OBJECTS NEEDED FOR THE OVERVIEW TAB OF THE APP. ALSO, THE OBJS NEEDS FOR THE SELECTORS ON THAT TAB AND THE DFS USED ON THE LEADERBOARD TAB.

#LOAD PACKAGES
library(tidyverse)
library(sf)
library(arrow)

#ESTABLISH CONVENIENCE FUNCTIONS
tidyName <- function(x) {
  base::tolower(
    stringr::str_replace_all(x,
                             pattern = "([\\.\\(\\)\\-\\/\\?])|([_]+)|([\\s]+)",
                             replacement = "_")
  )
}

firstup <- function(x) {
  substr(x, 1, 1) <- toupper(substr(x, 1, 1))
  x
}

split.str_dupe_hunts = function(x) { 
  tmp1 = str_split_1(x, ",") 
  tmp2 = duplicated(tmp1)
  tmp3 = tmp1[tmp2]
  tmp4 = toString(tmp3)
  return(tmp4)
}

#DO SMART TYPE INFERENCE ON THE COLUMNS OF A DF
convert_column_types <- function(df) {
  suppressWarnings(lapply(df, function(column) {
    #ATTEMPT TO CONVERT TO LOGICAL IF NO NAS
    logical_column <- as.logical(column)
    if (!anyNA(logical_column)) {
      return(logical_column)
    }
    #ATTEMPT TO CONVERT TO NUMERIC NEXT
    numeric_column <- as.numeric(column)
    if (!anyNA(numeric_column)) {
      return(numeric_column)
    }
    
    #OTHERWISE DEFAULT TO CHARACTER
    return(as.character(column))
  }))
}

#READ IN MOST RECENT CLEAN DB--THE PATH TO THIS SHOULD NEVER CHANGE NOW.
data2summ = read_parquet("upstream/db_unified.parquet", mmap = FALSE)

if(any(data2summ$SURVEYORS == "NA")) { stop("Alex, you left NAs in the DB file for surveyors!") }

#READ IN TAXONOMIC/NOT COLUMN NAMES FILE
newfieldnames = read.csv("inputs/Dynamic/column_name_lookup.csv") %>% 
  dplyr::mutate(fieldname = tidyName(fieldname)) %>%
  dplyr::select(fieldname, newfieldname, taxonomic) %>%
  dplyr::distinct()

#READ IN LIST OF PROTECTED SPECIES
protecteds = read.csv("inputs\\Static\\protected_nameskey.csv")

#GET LIST OF NONTAXONOMIC COLS
nontaxonomic = newfieldnames %>% 
  filter(taxonomic == "N") %>% 
  select(newfieldname) %>% 
  mutate(newfieldname = tidyName(newfieldname)) %>% 
  pull() %>%
  unique()

#FIRST STEP--REMOVE ALL COL NAMES NOT TAXONOMIC
data2summ = data2summ %>% 
  select_if(!names(data2summ) %in% nontaxonomic) %>% 
  select(-any_of("multipartsurvey"), -SUBMITTER_EMAIL, -RAKE_MAX, -SUBMIT_TIME, -sta_nbr.1, -plant_height.1, -unk_sp, -unk_sp.1) #^^^IF ANY MORE COLUMN NAMES ENTER THE DB THAT ARE NOT IN THE COL_NAME_LOOKUP FILE LIKE THESE, THEY WOULD NEED TO BE ADDED HERE. SOMETHING TO CONSIDER DURING APPROVALS.

data2summ[,5:ncol(data2summ)] = data.frame(
  suppressWarnings(lapply(data2summ[,5:ncol(data2summ)], as.numeric))
)#CAN NOW SAFELY CONVERT ALL REMAINING COLS TO NUMERIC

#FIND ALL ROWS FOR SURVEYS SUBMITTED BY DNR. 
data2summDNR = data2summ[grepl("DNR|Minnesota Department of Natural Resources", data2summ$SUBMITTER_NAME),]
data2summDNR$SURVEYORS[is.na(data2summDNR$SURVEYORS)] = "NA"

#COUNT UP HOW MANY SURVEYORS WE ARE ANONYMIZING.
test = lapply(data2summDNR$SURVEYORS, function(x) {
  str_split_1(x, ",")
})
test2 = unlist(lapply(test, function(x) {
  length(x)
}))

#FOR EACH DATA RECORD, PASTE TOGETHER AN ANONYMIZED STRING THAT MANY TIMES.
newSurv = sapply(test2, function(x) {
  paste(c(rep("MN DNR Surveyor", times = x)), collapse = ",")
})

data2summ$SURVEYORS[which(grepl("DNR|Minnesota Department of Natural Resources", data2summ$SUBMITTER_NAME))] = newSurv

#GROUP BY LAKE AND SURVEY, COLLAPSE METADATA, COLLAPSE RAKE SCORES FOR EACH TAXON (LAST STEP)
lakes.summ.new1 = data2summ %>% 
  group_by(DOW, SURVEY_START) %>% 
  summarize(SURVEYORS = first(SURVEYORS),
            SUBMITTER_NAME = first(SUBMITTER_NAME),
            across(!c(SUBMITTER_NAME:SURVEYORS), .fns = function(x) { sum(x, na.rm = T) }) #MUST REMAIN UNNAMED.
  ) 

#UNIFY TAXA FOUND COL FOR EACH SURVEY BY FINDING EVERY TAXONOMIC COL W/ DATA >0 AND UNIFYING THEIR NAMES INTO ONE STRING. ^^^ASSUMES COLS 1-4 ARE METADATA. 
taxacol = apply(lakes.summ.new1[,-(1:4)], 1, function(x) {
  y = names(lakes.summ.new1)[-(1:4)] 
  ind = which(x > 0)  
  taxafound = paste(y[ind], collapse=",") 
})
lakes.summ.new1$taxafound = taxacol

#CUT ALL UNNEEDED COLS
lakes.summ.new2 = lakes.summ.new1 %>% 
  select(DOW, SURVEY_START, SURVEYORS, SUBMITTER_NAME, taxafound)

#FURTHER COLLAPSE FILE TO PRODUCE THE NEW SUMMARIZED FIELDS BY LAKE FOR THE LAKES_SUMMARY FILES.
lakes.summ.new3 = lakes.summ.new2 %>%
  group_by(DOW) %>%
  summarize(
    DOW = first(DOW),
    nyears = length(unique(str_sub(SURVEY_START, start=1, end=4))), #SURVEY YEAR
    nsurveys = length(unique(SURVEY_START)), 
    surveylist = paste(sort(unique(SURVEY_START)), collapse = ","), #ORDERED SURVEY DATES
    datasource = paste(SUBMITTER_NAME, collapse = ","), #SUBMITTER
    taxalist = paste(taxafound, collapse = ","), #ALL TAXA FOUND AT LEAST ONCE, SORTED, DUPES NOT YET REMOVED.
    ntaxa = length(unique(str_split_1(taxalist, ","))), #COUNT UP UNIQUE TAXA FOUND.
    surveyorlist = paste(SURVEYORS, collapse = ",") #SURVEYORS
  )

#Getting the entire lake polygon object from the state hydrology dataset. Kept for reference
# LAKE_POLY = st_read("../dnr_hydro_features_all.shp") #NO NEED TO RUN...
# LAKE_POLY = LAKE_POLY %>%
#   filter(!is.na(LAKE_POLY$dowlknum)) %>%
#   select(dowlknum, map_label, cty_name, center_utm, center_u_1) %>%
#   st_drop_geometry()
# saveRDS(LAKE_POLY, "upstream/UpstreamInputs/LAKE_POLY")

#LOAD LAKES SPATIAL DATA FILE
LAKE_POLY = readRDS("upstream/UpstreamInputs/LAKE_POLY")

#CONVERT DOW DATA TO CHARACTER, REPAIR THOSE LACKING LEADING 0.
lakes.summ.new3$DOW = as.character(lakes.summ.new3$DOW)
lakes.summ.new3$DOW[nchar(lakes.summ.new3$DOW) == 7] = 
  paste0("0", lakes.summ.new3$DOW[nchar(lakes.summ.new3$DOW) == 7])

#JOIN SPATIAL DATA TO SURVEY SUMMARIES BY DOW TO ADD NEW FIELDS.
LAKE_POLY2 = LAKE_POLY %>% 
  filter(!duplicated(.$dowlknum)) #PREVENT MANY-TO-MANY MATCHES
lakes.summ.new4 = left_join(lakes.summ.new3, LAKE_POLY2, by = c("DOW" = "dowlknum")) %>% 
  rename(LAKE_NAME = map_label)

#REPAIR BIG SOB'S METADATA--AD HOC CASE
lakes.summ.new4$center_utm[lakes.summ.new4$DOW == "10027600"] = 441812.1
lakes.summ.new4$center_u_1[lakes.summ.new4$DOW == "10027600"] = 4968990.1
lakes.summ.new4$cty_name[lakes.summ.new4$DOW == "10027600"] = "Carver"
lakes.summ.new4$LAKE_NAME[lakes.summ.new4$LAKE_NAME == "big sob"] = "Zen Pond/Big Sob"

#LOSE LAKES W/O SPATIAL DATA, PRUNE COLS
lakes.summ.new5 = lakes.summ.new4 %>% 
  dplyr::select(DOW, LAKE_NAME, nyears, nsurveys, surveylist, datasource, ntaxa, taxalist, cty_name, center_utm, center_u_1, surveyorlist) %>% 
  filter(complete.cases(.))

#RECONFIG TAXA DATA TO MAKE SPLITTING EASIER.
lakes.summ.new6 = lakes.summ.new5 %>% 
  rowwise() %>% 
  mutate(
    taxalist = paste0(taxalist, ",")
  )

#WORK OVER THE TAXONOMIC DATA
lakes.summ.new6$taxalist = apply(
  data.frame(lakes.summ.new6$taxalist), 
  1,  #FOR EACH ENTRY IN EACH COLUMN
  function(x) {
    gsub("sp(?=,|$)", "spp.", #SWAP SP SUBSTRINGS
                   paste0( #STRING ALL BACK TOGETHER. 
                     toString( 
                       unique( #REMOVE DUPLICATE TAXA
                         sort( #SORT ALPHABETICALLY
                           gsub(".2", "", #ELIMINATE ALL NUMERIC SUB-DESIGNATORS
                                     gsub(".1", "", 
                                          trimws( #TRIM WHITESPACE
                                          gsub("_", " ", #UNDERSCORES TO SPACES
                                               firstup( #CAP FIRST LETTER
                                                 trimws( 
                                                   unlist( #TURN FROM LIST TO VECTOR
                                                     strsplit(x, #SPLIT STRING ALONG COMMAS
                                                       ",")
                                                   ))), fixed = T)),
                                          fixed=T),
                                     fixed=T)))),
                     ","),
         perl = T)
  })

#ANONYMIZE ANY PROTECTED SPECIES, USING PROTECTED SPECIES LOOKUP FILE
for(r in 1:nrow(protecteds)) {
  lakes.summ.new6$taxalist = gsub(pattern = protecteds$TAXON[r], 
                                   replacement = protecteds$new_name[r],
                                   x = lakes.summ.new6$taxalist)
}

#SAFETY CHECK--LOOK FOR DUPE RECORDS ***WOULD THIS ACTUALLY CATCH DUPES, IF ALL THE RECORDS FROM TWO SURVEYS WITH THE SAME METADATA HAD ALREADY BEEN SMOOSHED TOGETHER BY THIS POINT?
duped_records = unlist(apply(data.frame(lakes.summ.new6$surveylist), 1, split.str_dupe_hunts))
dupe.surveys = as.vector(duped_records[(duped_records != "")])
dupe.dows = as.vector(lakes.summ.new6$DOW[(duped_records != "")])
data.frame(dupe.dows, dupe.surveys)

#SOME SURVEYS WILL NOW HAVE SPACE/COMMA/BOTH IN FRONT OF FIRST TAXON NAME, LIKELY DUE TO REMOVAL OF DUPES. REMOVE THESE.
lakes.summ.new6$taxalist[grepl(",", str_sub(lakes.summ.new6$taxalist,1,2))] = 
  str_sub(lakes.summ.new6$taxalist[grepl(",", str_sub(lakes.summ.new6$taxalist,1,2))], 3)


###CREATING SELECTOR CHOICE OBJECTS FOR THE OVERVIEW TAB


#FIND ALL UNIQUE TAXA OBSERVED TO POPULATE TAXON SELECTOR.
selector_taxa = unique(trimws(str_split_1(paste(lakes.summ.new6$taxalist, collapse = ","), ",")))

selector_taxa = selector_taxa[!grepl("Protected Species", selector_taxa)] #REMOVE PROTECTED SPECIES.
selector_taxa = selector_taxa[-which(selector_taxa == "")] #REMOVE ANY BLANKS
db_allSearchableTaxa = sort(selector_taxa) #ARRANGE ALPHABETICALLY
db_allSearchableTaxa = 
  db_allSearchableTaxa[!grepl(" taxa", db_allSearchableTaxa, ignore.case = T)] #REMOVE FAMILIES USING TAXA SUBSTRING

#REPLACE SPP SUBSTRING WITH ANY WHICH WILL ALLOW GENUS NAMES TO PULL BACK RECORDS WITH ANY OBSERVED SPECIES WITHIN THOSE GENERA.
db_allSearchableTaxa = gsub(" spp.", " (any)", db_allSearchableTaxa, fixed = T) 

#FIX SOME AD HOC COUNTY NAME ISSUES. 
lakes.summ.new6$cty_name[lakes.summ.new6$DOW=="32002400"] = "Jackson" #WAS "IOWA"
lakes.summ.new6$cty_name[lakes.summ.new6$DOW=="41011000"] = "Lincoln" #WAS "SD"

#CREATE VEC OF ALL COUNTIES FOR COUNTY SELECTOR.
db_allCounties = sort(unique(lakes.summ.new6$cty_name)) 

#CREATE VEC OF ALL LAKES W/ RECORDS, WITH NAMES SUTURED ON IN ()S TO MAKE SEARCHING EASIER.
d3 = paste0(lakes.summ.new6$DOW, " (", tools::toTitleCase(lakes.summ.new6$LAKE_NAME), ")")
db_allDOWs = sort(unique(d3))

#CREATE SECOND SUMMARY OBJ W/ SPATIAL DATA FOR PLOTTING.
lakes.summary.sf = lakes.summ.new6 %>% 
  st_as_sf(coords = c("center_utm",
                      "center_u_1"), 
           crs = 26915) %>% #UTM Zone 15N projection.
  st_sf() %>% 
  st_transform(crs=4326) #BUT FOR MAPPING, LAT/LONG IS BETTER, SO TRANSFORM.

lakes.summary.definitive = lakes.summ.new6 #SAVE NON-SPATIAL VERSION ALSO.


###LEADERBOARDS OBJECTS

#CREATE DF OF SURVEYORS, DELIMITED BY ,S
people.list = paste(lakes.summary.definitive$surveyorlist, collapse = ",")
people.list2 = trimws(unlist(str_split(people.list, ",", simplify = FALSE))) #THEN SPLIT BY COMMAS.

#COUNT UP ALL BY # APPEARANCES.
surveyors.leaderboard.df = data.frame(table(people.list2)) %>% 
  arrange(desc(Freq))

names(surveyors.leaderboard.df) = c("Surveyor", "Number of surveys") #NICE COL NAMES

surveyors.leaderboard.df = surveyors.leaderboard.df %>% 
  filter(Surveyor != "") #ELIMINATE BLANK ENTRY

#CREATE DF FOR SUBMITTER LEADERBOARD 
submitter_leaderboard = {
  tmp1 = toString(paste0(lakes.summary.definitive$datasource, collapse=",")) #UNIFY NAMES IN STRING, DELIMITED BY ,S
  tmp2 = trimws(str_split_1(tmp1, ",")) #SPLIT ALONG ,S INTO VEC AND GET RID OF ANY WHITE SPACES THAT RESULT.
  tmp3 = table(tmp2) #TABULATE # OF UNIQUE APPEARENCES.
  tmp4 = data.frame(tmp3) #TURN TO DF
  tmp5 = tmp4 %>%  #SORT AND RENAME COLS
    arrange(desc(Freq)) %>% 
    rename(Submitter = tmp2, `Number of submissions` = Freq)
  tmp5 = tmp5 %>% #HANDLE SOME AD HOC QUIRKS (LIKE STRINGS SPLIT BY INTENDED COMMAS)
    filter(Submitter != " LLC")
  tmp5$Submitter = as.character(tmp5$Submitter)
  tmp5$Submitter[tmp5$Submitter == "Endangered Resource Services"] = "Endangered Resource Services LLC"
  tmp5
}


### WRITE OUT FINAL FILES


{saveRDS(surveyors.leaderboard.df, "inputs/MadeUpstream/surveyors_leaderboard_df")
  saveRDS(lakes.summary.definitive, "inputs/MadeUpstream/lakes_summary_definitive")
  saveRDS(db_allDOWs, "inputs/MadeUpstream/db_allDOWs")
  saveRDS(db_allCounties, "inputs/MadeUpstream/db_allCounties")
  saveRDS(db_allSearchableTaxa, "inputs/MadeUpstream/db_allSearchableTaxa")
  saveRDS(lakes.summary.sf, "inputs/MadeUpstream/lakes_summary_sf")
  saveRDS(submitter_leaderboard, "inputs/MadeUpstream/submitter_leaderboard")
}

###COPY OVER THE DB FILE TO WHERE IT WILL SHIP WITH THE APP.

file.copy("upstream/db_unified.parquet", "inputs/MadeUpstream/db_unified.parquet", overwrite = TRUE)


###MAKE A VERSION OF THE DB FILE THAT IS FIT FOR SERVING DIRECTLY IN ITS ENTIRETY FROM THE RECORDS TAB.

df = read_parquet("upstream/db_unified.parquet", mmap = FALSE)

df[df == ""] = NA #REPLACE ALL BLANKS WITH NAS

#REPLACE BAD FALSES AND TRUES WITH REAL TRUES/FALSES
df <- lapply(df, function(x) {
  if(is.character(x)) {
    x <- ifelse(x == "TRUE", TRUE, ifelse(x == "FALSE", FALSE, x))
  } else {
    x
  }
})

#FUNCTION FOR DETERMINING IF ALL THE CONTENTS OF A COLUMN ARE SOME MIXTURE OF NAS, BLANKS, FALSES, 0S, ETC.
is_mixed_excludable <- function(column) {
  all(column %in% c(0, FALSE, "FALSE", "0", NA), na.rm=T)
}

replace_names <- function(strings, toreplace, replacements) {
  
  replacement.vec <- setNames(replacements, toreplace) #Make a named vector with the replacements as the names.
  
  stringr::str_replace_all(strings, replacement.vec) #Use this function to do the string replacements.
}

df <- as.data.frame(df) # CONVERT LIST BACK TO DF

#HAVE TO REMOVE THE .1 AND .2 SUBSTRINGS AS NEEDED.
adjusted_names = names(df)
adjusted_names = gsub(".1", "", adjusted_names)
adjusted_names = gsub(".2", "", adjusted_names)

taxonomic = newfieldnames %>%  #FILTER TO ONLY TAXONOMIC COL NAMES
  filter(taxonomic == "Y") %>% 
  pull()

is.taxonomic = which(adjusted_names %in% tidyName(taxonomic)) #WHICH COLS TAXONOMIC?
df[, is.taxonomic] = convert_column_types(df[, is.taxonomic]) #DO SMART TYPE CONVERSION ON ALL TAXONOMIC COLS TO SIMPLIFY THEM TO NUMERIC IF POSSIBLE

protected_species = read.csv("inputs/Static/protected_nameskey.csv") #A list of protected species we must scrub from records.
protected_species$taxon_tidy = tidyName(protected_species$TAXON) #Tidy the scientific names for column name matching.

#REDACT ANY PROTECTED SPECIES FROM THE TABLE AND ALSO THE OUTPUTTED FILE.
df = df %>% 
  dplyr::select_if(.predicate = !adjusted_names %in% protected_species$taxon_tidy) %>% 
  dplyr::select_if(~!is_mixed_excludable(.)) #REMOVE ANY COLUMNS THAT ARE ENTIRELY NA OR 0 or FALSE FOR NEATER REPORTING BUT MAINTAIN ANY TEXT VALUES FOR NOW.

#IF ANY MN DNR DATA ARE HERE, REDACT THE SURVEYORS' NAMES.
df$SURVEYORS[grepl("DNR|Minnesota Department of Natural Resources", df$SUBMITTER_NAME)] = "[Redacted--contact the supervisor of the MN DNR program listed in the 'SUBMITTER_NAME' field for more information]"

#ELIMINATE TRIBAL DATA FROM CENSORED VERSION
tribal_DOWs = readRDS("inputs/Static/tribal_DOWs.rds")
df2 = df %>%
  filter(!DOW %in% tribal_DOWs)
#CONFIRM THAT NO TRIBAL RECORDS REMAIN BEFORE WRITING.
stopifnot(!any(df2$DOW %in% tribal_DOWs))

#ELIMINATE SUBMITTER EMAIL ADDRESSES
df2 = select(df2, -SUBMITTER_EMAIL)

write_parquet(as.data.frame(df2), sink = "inputs/MadeUpstream/db_unified_censored.parquet")



# BtS Output --------------------------------------------------------------



#INVASIVES THAT ACTUALLY EXIST IN OUR CURRENT DB
BtSInvasivesList = read.csv("H:\\Shared drives\\MAISRC\\Quantification, Data, and Computation\\Projects\\Beating the Spread\\inputs\\Static\\invasives_list_revised_2026_v2.csv")

BtsNames = tidyName(BtSInvasivesList$scientific)
PICNames = tidyName(db_allSearchableTaxa[!grepl("(any)", db_allSearchableTaxa)])

invasives2match = BtsNames[which(BtsNames %in% PICNames)]

base.dat = "inputs/MadeUpstream/db_unified_censored.parquet" %>% 
  arrow::open_dataset() %>% 
  select(all_of(invasives2match), DOW, SURVEY_START) %>% #GO GET ALL RELEVANT DATA ON INVASIVE PLANTS.
  dplyr::collect() 

base.dat$SURVEY_START[base.dat$SURVEY_START == "2013-XX-XX"] = 2013 #MANUAL CORRECTION FOR ONE SURVEY WE ARE UNSURE OF THE DATE FOR.

base.dat = base.dat %>% 
  mutate(year = year(suppressWarnings(as_date(SURVEY_START))),.keep = "unused") %>% #PULL YEARS FROM START DATES.
  filter(!is.na(year)) %>% #DOESN'T LOSE ANYTHING USEFUL AT TIME OF WRITING, THANKS TO MANUAL CORRECTION ABOVE.
  pivot_longer(cols = c(-DOW, -year), #PIVOT TO LONG FORM.
               names_to = "species", 
               values_to = "obsVal", 
               values_transform = as.character) %>% 
  mutate(implied_status = case_when(
    is.na(obsVal) | obsVal == "0" ~ "negative", #THESE ARE NON-OBSERVATIONS AT SPECIFIC POINTS.
    TRUE ~ "positive"
  ), .keep = "unused") %>% 
  summarize(.by = c(DOW, species, year),
            yearly_status = ifelse(any(implied_status == "positive"), "positive", "negative")) %>% #IF AN ENTIRE YEAR'S OBSERVATIONS AT A WB ARE NEGATIVE, THEN IT WAS A POSSIBLE EXTIRPATION EVENT. 
  distinct(DOW, species, year, yearly_status) #THERE SHOULD BE BUT ONE POSSIBLE STATUS BY YEAR NOW, SO WE CAN REMOVE ALL DUPLICATES.

#SPLIT OPERATE COMBINE--TWO DIFFERENT ACTIONS IF THERE WERE ANY NEGATIVE YEARS. 
any.negs = base.dat %>% 
  filter(.by = c(DOW, species),
         any(yearly_status == "negative"))
no.negs = base.dat %>% 
  filter_out(.by = c(DOW, species),
         any(yearly_status == "negative"))

#IN NO NEGS, KEEP ONE OF EACH POSITIVE YEAR (FOR POSSIBLY RESETTING THE INFESTATION AFTER A NEGATIVE)
no.negs.done = no.negs %>% 
  distinct(DOW, species, year, .keep_all = TRUE) %>% 
  mutate(last_neg_year = NA)

#IN ANY NEGS, MUST KEEP THE LAST NEG PLUS ONE OF EACH POSITIVE.
any.negs.done = any.negs %>% 
  mutate(last_neg_year = max(year[yearly_status == "negative"]), #LAST NEG YEAR IS THE KEY.
         .by = c(DOW, species)) %>% 
  filter_out(yearly_status == "negative" & year != last_neg_year) %>%  #NO NEED TO KEEP ANY OTHER NEGATIVE YEARS.
  distinct(DOW, species, year, yearly_status, last_neg_year) #SHOULD KEEP ALL POSITIVES + THE ONE REMAINING NEGATIVE.

#PUT BACK TOGETHER.  
all.done = bind_rows(no.negs.done, any.negs.done)

all.done$species = tolower(replace_names(all.done$species, 
                                          BtsNames,
                                          BtSInvasivesList$common))

all.done$source = "P.I. Charter Database"

lakesDBsimple = readRDS("H:\\Shared drives\\MAISRC\\Quantification, Data, and Computation\\Projects\\Beating the Spread\\inputs/Static/allMNlakecentroids.rds")

piCharterSupp_sf = left_join(all.done, 
                             lakesDBsimple, 
                             relationship = "many-to-one", 
                             by = "DOW")

piCharterSupp_sf$connected = FALSE
 
saveRDS(piCharterSupp_sf, "H:/Shared drives/MAISRC/Quantification, Data, and Computation/Projects/Beating the Spread/inputs/Dynamic/PI_Charter-current.rds")
