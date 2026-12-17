
#' Resolve a location to coordinates
#'
#' Resolves a user-provided location to latitude/longitude. Prefer explicit
#' coordinates when available; optionally fall back to AI/geocoding rules if needed.
#'
#' @param location_input Character. Free-text location description (e.g. "Wagga Wagga, NSW").
#' @param latitude Numeric. Latitude if already known.
#' @param longitude Numeric. Longitude if already known.
#' @param use_ai Logical. Whether to use AI fallback when no coordinates are provided. Default: TRUE.
#' @param use_cache Logical. Whether to use caching for AI responses. Default: TRUE.
#'
#' @return A list with latitude (numeric or NULL), longitude (numeric or NULL), display_name (character or NULL), 
#'   source (resolution method: "provided_coordinates", "ai_resolution", or "unknown"), 
#'   confidence (confidence level: "high" or "low"), raw_input (original input), and 
#'   assumptions (any assumptions made during resolution).
#' 
#' @examples
#' # Resolve location from explicit coordinates
#' result <- resolve_location(latitude = -35.1, longitude = 147.4, location_input = "Wagga Wagga")
#' 
#' # Resolve location from text description using a configured Azure AI backend
#' \dontrun{
#' result <- resolve_location("Wagga Wagga, NSW", use_ai = TRUE)
#' }
#' @export
resolve_location <- function(
    location_input = NULL, latitude = NULL, longitude = NULL,
    use_ai = TRUE, use_cache = TRUE) {
    stopifnot(is.null(location_input) || is.character(location_input), length(location_input) <= 1)
    stopifnot(is.null(latitude) || (is.numeric(latitude) && length(latitude) == 1 && latitude >= -90 && latitude <= 90))
    stopifnot(is.null(longitude) || (is.numeric(longitude) && length(longitude) == 1 && longitude >= -180 && longitude <= 180))
    
    stopifnot(is.logical(use_ai), length(use_ai) == 1)
    stopifnot(is.logical(use_cache), length(use_cache) == 1)

    # If coords already provided, accept them
    if (!is.null(latitude) && !is.null(longitude)) {
        stopifnot(is.numeric(latitude), is.numeric(longitude))
        stopifnot(length(latitude) == 1, length(longitude) == 1)
        stopifnot(latitude >= -90, latitude <= 90, longitude >= -180, longitude <= 180)
        return(list(
            latitude = as.numeric(latitude),
            longitude = as.numeric(longitude),
            display_name = if (!is.null(location_input)) location_input else NULL,
            source = "provided_coordinates",
            confidence = "high",
            raw_input = location_input,
            assumptions = NULL
        ))
    }

    # If no coords, attempt deterministic lookup (optional)
    if (!is.null(location_input)) {
        raw <- trimws(location_input)

        # (Optional) deterministic gazetteer lookup could go here
        # match <- lookup_gazetteer(raw)

        if (use_ai) {
            loc <- .resolve_location_with_ai(raw, use_cache = use_cache)
            if (!is.null(loc$latitude) && !is.null(loc$longitude)) {
                return(loc)
            }
        }
    }

    warning("Unable to resolve location to coordinates: ", location_input %||% "<NULL>")
    
    list(
        latitude = NULL, 
        longitude = NULL,
        display_name = NULL,
        source = "unknown",
        confidence = "low",
        raw_input = location_input,
        assumptions = "Location unresolved"
    )
}




#' Internal: Use LLM to resolve location
#'
#' @param raw_input Character. The user input.
#' @param use_cache Logical. Whether to use caching for AI responses.
#' @return A list with latitude, longitude, display_name, source, confidence, raw_input, assumptions.
.resolve_location_with_ai <- function(raw_input, use_cache = TRUE) {
    stopifnot(is.character(raw_input), length(raw_input) == 1)
    prompt <- sprintf('

You are extracting a canonical Australian place name from a farmer\'s free-text location.

Farmer input:
"%s"

Task:

Return a single place name (town or well-known region) suitable for geocoding.

If you cannot identify a place, return "unknown".

Rules:

- Do not explain
- Return ONLY valid JSON for latitude, longitude and display_name
- If unsolved return unknown {"type":"unknown"}

Example output format:
{
    latitude = -20,
    longitude = 111,
    display_name = Wagga Wagga,
    source = "ai_resolution",
    confidence = "low",
    raw_input = "%s",
    assumptions = "Location is likely in NSW based on common farming regions"
}
    ', raw_input, raw_input)

    response <- llm_chat(prompt, use_cache = use_cache)
    reply <- tidyllm::get_reply(response)
    # Attempt to parse JSON
    parsed <- tryCatch(jsonlite::fromJSON(reply), error = function(e) NULL)
    if (is.null(parsed)) {
        warning("LLM response could not be parsed as JSON: ", reply)
        return(
            list(
                type = "unknown",
                raw_input = raw_input,
                source = "ai_resolution",
                assumptions = "LLM response was not valid JSON"
            )
        )
    }
    return(parsed)
}
