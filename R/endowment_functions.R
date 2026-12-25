# Check that categorical investment_usd entries sum to total_investments_usd

#' Validate investment_usd categories
#' Determines if investment_usd categories sum to total_investments_usd
#' @param institution_id A string corresponding to an institution_id entry
#' @param fiscal_year An integer corresponding to a fiscal_year entry
#' @param data A data frame containing the financial statement data
#' @returns A matrix with relevant institution_id and fiscal_year entries, along with a true/false Boolean indicating whether investment_usd categories sum to total_investments_usd
#' @export
#' @examples
#' validate_investments("cornell")
#' validate_investments("yale", 2026)
validate_investments <- function(institution_id, fiscal_year = NULL, data = financial_statement_data) {

  working_df <- data[data$institution_id == institution_id, ]

  # Check if a fiscal year is specified; if so, restrict working_df accordingly
  if (!is.null(fiscal_year)) {
    working_df <- working_df[working_df$fiscal_year == fiscal_year, ]
  }

  # Handle errors
  if (nrow(working_df) == 0) {
    stop("There are no entries for the parameters given.")
  }

  working_validation <- rowSums(working_df[, c("public_equities_investment_usd", "fixed_income_investment_usd", "private_equity_investment_usd","hedge_fund_investment_usd", "real_asset_investment_usd", "cash_and_equivalents_investment_usd", "other_investment_usd")], na.rm = TRUE) == working_df$total_investments_usd

  output_matrix <- cbind(
    institution_id = working_df$institution_id,
    fiscal_year = working_df$fiscal_year,
    validated = working_validation
  )
  colnames(output_matrix) <- c("institution_id", "fiscal_year", "validated")

  return(output_matrix)
}



#Scale categorical investment_usd entries to endowment_usd entries in endowment_data wrt endowment_usd

#' Scale investment_usd categories to endowment_usd
#' Scales investment_usd categories by multiplying each entry by the ratio of endowment_usd to total_investments_usd
#' @param institution_id A string corresponding to an institution_id entry
#' @param fiscal_year An integer corresponding to a fiscal_year entry
#' @param data A data frame containing the financial statement data
#' @returns A matrix with relevant institution_id and fiscal_year entries, endowment_usd, and investment_usd categories scaled by multiplying each entry by the ratio of endowment_usd to total_investments_usd
#' @export
#' @examples
#' scale_investments_to_endowment("cornell")
#' scale_investments_to_endowment("yale", 2026)
scale_investments_to_endowment <- function(institution_id, fiscal_year = NULL, data = financial_statement_data) {

  working_df <- data[data$institution_id == institution_id, ]

  # Check if a fiscal year is specified; if so, restrict working_df accordingly
  if (!is.null(fiscal_year)) {
    working_df <- working_df[working_df$fiscal_year == fiscal_year, ]
  }

  # Handle errors
  if (nrow(working_df) == 0) {
    stop("There are no entries in the dataframe for the institution_id given.")
  }

  endowment_investment_ratio <- (working_df[, "endowment_usd"]) / (working_df[, "total_investments_usd"])

  scaled_public_equities_usd <- endowment_investment_ratio * (working_df[, "public_equities_investment_usd"])
  scaled_fixed_income_usd <- endowment_investment_ratio * (working_df[, "fixed_income_investment_usd"])
  scaled_private_equity_usd <- endowment_investment_ratio * (working_df[, "private_equity_investment_usd"])
  scaled_hedge_fund_usd <- endowment_investment_ratio * (working_df[, "hedge_fund_investment_usd"])
  scaled_real_asset_usd <- endowment_investment_ratio * (working_df[, "real_asset_investment_usd"])
  scaled_cash_and_equivalents_usd <- endowment_investment_ratio * (working_df[, "cash_and_equivalents_investment_usd"])
  scaled_other_usd <- endowment_investment_ratio * (working_df[, "other_investment_usd"])

  output_matrix <- cbind(
    institution_id = working_df$institution_id,
    fiscal_year = working_df$fiscal_year,
    endowment_usd = working_df$endowment_usd,
    endowment_scaled_public_equities_usd = scaled_public_equities_usd,
    endowment_scaled_fixed_income_usd = scaled_fixed_income_usd,
    endowment_scaled_private_equity_usd = scaled_private_equity_usd,
    endowment_scaled_hedge_fund_usd = scaled_hedge_fund_usd,
    endowment_scaled_real_asset_usd = scaled_real_asset_usd,
    endowment_scaled_cash_and_equivalents_usd = scaled_cash_and_equivalents_usd,
    endowment_scaled_other_usd = scaled_other_usd
  )
  colnames(output_matrix) <- c("institution_id", "fiscal_year", "endowment_usd", "endowment_scaled_public_equities_usd", "endowment_scaled_fixed_income_usd", "endowment_scaled_private_equity_usd", "endowment_scaled_hedge_fund_usd", "endowment_scaled_real_asset_usd", "endowment_scaled_cash_and_equivalents_usd", "endowment_scaled_other_usd")

  return(output_matrix)
}



# Compute endowment_usd to total_investments_usd ratio

#' Compute endowment_usd to total_investments_usd ratio
#' Computes the ratio of endowment_usd to total_investments_usd
#' @param institution_id A string corresponding to an institution_id entry
#' @param fiscal_year An integer corresponding to a fiscal_year entry
#' @param data A data frame containing the financial statement data
#' @returns A matrix with relevant institution_id and fiscal_year entries and the computed ratio(s).
#' @export
#' @examples
#' endowment_to_investments_ratio("cornell")
#' endowment_to_investments_ratio("yale", 2026)
endowment_to_investments_ratio <- function(institution_id, fiscal_year = NULL, data = financial_statement_data) {

  working_df <- data[data$institution_id == institution_id, ]

  # Check if a fiscal year is specified; if so, restrict working_df accordingly
  if (!is.null(fiscal_year)) {
    working_df <- working_df[working_df$fiscal_year == fiscal_year, ]
  }

  # Handle errors
  if (nrow(working_df) == 0) {
    stop("There are no entries in the dataframe for the institution_id given.")
  }

  working_ratio <- (working_df[, "endowment_usd"]) / (working_df[, "total_investments_usd"])

  output_matrix <- cbind(
    institution_id = working_df$institution_id,
    fiscal_year = working_df$fiscal_year,
    ratio = working_ratio
  )
  colnames(output_matrix) <- c("institution_id", "fiscal_year", "ratio")

  return(output_matrix)
}


# Compute endowment allocations by category

#' Compute endowments allocation percentages
#' Computes endowment allocation percentages for each category
#' @param institution_id A string corresponding to an institution_id entry
#' @param fiscal_year An integer corresponding to a fiscal_year entry
#' @param data A data frame containing the financial statement data
#' @returns A matrix with relevant institution_id and fiscal_year entries and the computed allocation percentages (alloc_pct)
#' @export
#' @examples
#' compute_endowment_allocations("cornell")
#' compute_endowment_allocations("yale", 2026)
compute_endowment_allocations <- function(institution_id, fiscal_year = NULL, data = endowment_data) {

  working_df <- data[data$institution_id == institution_id, ]

  # Check if a fiscal year is specified; if so, restrict working_df accordingly
  if (!is.null(fiscal_year)) {
    working_df <- working_df[working_df$fiscal_year == fiscal_year, ]
  }

  # Handle errors
  if (nrow(working_df) == 0) {
    stop("There are no entries in the dataframe for the institution_id given.")
  }

  public_equities_allocation <- ((working_df[, "endowment_scaled_public_equities_usd"]) / (working_df[, "endowment_usd"]))
  fixed_income_allocation <- ((working_df[, "endowment_scaled_fixed_income_usd"]) / (working_df[, "endowment_usd"]))
  private_equity_allocation <- ((working_df[, "endowment_scaled_private_equity_usd"]) / (working_df[, "endowment_usd"]))
  hedge_fund_allocation <- ((working_df[, "endowment_scaled_hedge_fund_usd"]) / (working_df[, "endowment_usd"]))
  real_asset_allocation <- ((working_df[, "endowment_scaled_real_asset_usd"]) / (working_df[, "endowment_usd"]))
  cash_and_equivalents_allocation <- ((working_df[, "endowment_scaled_cash_and_equivalents_usd"]) / (working_df[, "endowment_usd"]))
  other_allocation <- ((working_df[, "endowment_scaled_other_usd"]) / (working_df[, "endowment_usd"]))

  output_matrix <- cbind(
    institution_id = working_df$institution_id,
    fiscal_year = working_df$fiscal_year,
    public_equities_alloc_pct = public_equities_allocation,
    fixed_income_alloc_pct = fixed_income_allocation,
    private_equity_alloc_pct = private_equity_allocation,
    hedge_fund_alloc_pct = hedge_fund_allocation,
    real_asset_alloc_pct = real_asset_allocation,
    cash_and_equivalents_alloc_pct = cash_and_equivalents_allocation,
    other_alloc_pct = other_allocation
  )
  colnames(output_matrix) <- c("institution_id", "fiscal_year", "public_equities_alloc_pct", "fixed_income_alloc_pct", "private_equity_alloc_pct", "hedge_fund_alloc_pct", "real_asset_alloc_pct", "cash_and_equivalents_alloc_pct", "other_alloc_pct")

  return(output_matrix)
}
