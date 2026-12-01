

# Test 6: Household Tool Testing ####

devtools::load_all()
library(phrutils)
library(phr)
library(phrindicators)

survey <- readxl::read_xlsx(path = "inst/resources/tool_household_iphra_v2.xlsx", sheet = "survey")
choices <- readxl::read_xlsx(path = "inst/resources/tool_household_iphra_v2.xlsx", sheet = "choices")
settings <- readxl::read_xlsx(path = "inst/resources/tool_household_iphra_v2.xlsx", sheet = "settings")

hh_tool <- HouseholdTool$new(name = "test_tool", survey = survey, choices = choices, settings = settings)

head(hh_tool$get(field = "..survey"))
head(hh_tool$get(field = "..revised_survey"))

head(hh_tool$get(field = "..choices"))
head(hh_tool$get(field = "..revised_choices"))

head(hh_tool$get(field = "..settings"))
head(hh_tool$get(field = "..revised_settings"))

hh_tool$get("..change_log")

indicators <- c(10000, 10500, 10001, 10002, 10307, 10303, 10304, 10305, 10101, 10501)

hh_tool$filter_survey_by_indicator(indicator_codes = indicators)

View(hh_tool$get(field = "..survey"))
View(hh_tool$get(field = "..revised_survey"))

View(hh_tool$get(field = "..choices"))
View(hh_tool$get(field = "..revised_choices"))

hh_tool$validate()
hh_tool$get(field = "..issues")

# Community KII Tool Testing ####

ki_survey <- readxl::read_xlsx(path = "inst/resources/tool_kii_community_iphra_v2.xlsx", sheet = "survey")
ki_choices <- readxl::read_xlsx(path = "inst/resources/tool_kii_community_iphra_v2.xlsx", sheet = "choices")
ki_settings <- readxl::read_xlsx(path = "inst/resources/tool_kii_community_iphra_v2.xlsx", sheet = "settings")

ki_tool <- KeyInformantTool$new(name = "test_tool_kii",
                                survey = ki_survey,
                                choices = ki_choices,
                                settings = ki_settings)


