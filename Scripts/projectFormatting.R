# Functions for formatting UI inputs
formatTopicsListUI <- function(projects) {
  # Pull topics entered for existing projects
  topics <- unlist(lapply(projects$topics, function(x) { unlist(strsplit(x, ",")) }))
  topicsOther <- unlist(lapply(projects$topics_other, function(x) { unlist(strsplit(x, ",")) }))
  topicsOther <- unlist(lapply(topicsOther, function(x) { ifelse(str_count(x, " ") > 3, NA, x) }))
  
  # Combine columns and format strings to user-facing 
  topicsCombinedVals <- unique(c(topics, topicsOther))
  topicsCombined <- unlist(lapply(topicsCombinedVals, function(x) { str_to_title(gsub('([[:upper:]])', ' \\1', x)) }))
  
  # Create named list
  names(topicsCombinedVals) <- topicsCombined
  
  # Remove 'NA' and 'Other' from selection
  topicsCombinedVals <- sort(topicsCombinedVals[!topicsCombinedVals %in% c(NA, "other")])
  
  return(topicsCombinedVals)
}

formatPIListUI <- function(projects) {
  # Pull project leads entered for existing projects
  leads <- projects$projectLead
  leadsOther <- projects$projectLead_other
  
  # Combine columns and format strings to user-facing
  leadsCombinedVals <- unique(c(leads, leadsOther))
  leadsCombined <- unlist(lapply(leadsCombinedVals, function(x) { str_to_title(gsub('([[:upper:]])', ' \\1', x)) }))
  
  # Create named list
  names(leadsCombinedVals) <- leadsCombined
  
  # Remove 'NA' and 'Other' from selection
  leadsCombinedVals <- sort(leadsCombinedVals[!leadsCombinedVals %in% c(NA, "other")])
  
  return(leadsCombinedVals)
}

# Functions for formatting popup details
# Format project lead name
formatProjectLead <- function(project) {
  lead <- project$projectLead
  if (lead == "other") {
    lead <- project$projectLead_other # Free text parameter
  } else {
    lead <- gsub('([[:upper:]])', ' \\1', lead) # Str split at uppercase
  }
  return(str_to_title(lead)) # Return name, formatted as a title
}

# Format project associate names
formatProjectAssociates <- function(project) {
  associates <- unlist(lapply(project$projectAssociates, function(x) { unlist(strsplit(x, ",")) }))
  associatesOther <- unlist(lapply(project$projectAssociates_other, function(x) { unlist(strsplit(x, ",")) }))
  
  # Combine columns and format strings to user-facing
  associatesCombined <- unique(c(associates, associatesOther))
  associatesCombined <- unlist(lapply(associatesCombined, function(x) { gsub('([[:upper:]])', ' \\1', x) }))
  
  # Remove 'NA' and 'Other' from selection
  associatesCombined <- sort(associatesCombined[!associatesCombined %in% c(NA, "other")])
  
  # Format character string
  if (length(associatesCombined) == 0) {
    return("None")
  } else {
    return(paste(str_to_title(as.character(associatesCombined)), collapse=", "))
  }
}

formatTopics <- function(project) {
  # Pull topics entered for existing projects
  topics <- unlist(lapply(project$topics, function(x) { unlist(strsplit(x, ",")) }))
  topicsOther <- unlist(lapply(project$topics_other, function(x) { unlist(strsplit(x, ",")) }))
  topicsOther <- unlist(lapply(topicsOther, function(x) { ifelse(str_count(x, " ") > 3, NA, x) }))
  
  # Combine columns and format strings to user-facing 
  topicsCombined <- unique(c(topics, topicsOther))
  topicsCombined <- unlist(lapply(topicsCombined, function(x) { str_to_title(gsub('([[:upper:]])', ' \\1', x)) }))
  
  # Remove 'NA' and 'Other' from selection
  topicsCombined <- sort(topicsCombined[!topicsCombined %in% c(NA, "Other")])
  
  # Format character string
  if (length(topicsCombined) == 0) {
    return("NA")
  } else {
    return(paste(str_to_title(as.character(topicsCombined)), collapse=", "))
  }
  
  return(topicsCombined)
}

# Format status (active vs. inactive)
formatStatus <- function(project) {
  startYear <- as.numeric(project$yearStart) # Project start year
  endYear <- as.numeric(project$yearEnd) # Project end year
  
  currentYear <- as.numeric(format(as.Date(Sys.Date(), format = "%Y-%m-%d"), "%Y")) # Current year
  
  status <- ifelse((startYear <= currentYear) && (currentYear <= endYear), "In Progress", "Complete")
  return(status)
}
