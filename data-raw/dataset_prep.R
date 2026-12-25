library(readxl)

# ENDOWMENT METADATA (IMPORT)
endowment_metadata <- read_excel("data-raw/raw_datasets.xlsx", sheet = "endowment_metadata")

# Change ipeds_unitid from a numerical value to a string
endowment_metadata$ipeds_unitid <- as.character(endowment_metadata$ipeds_unitid)



# FINANCIAL STATEMENT DATA (IMPORT)
financial_statement_data <- read_excel("data-raw/raw_datasets.xlsx", sheet = "financial_statement_data")

# Append _usd to the investment columns
names(financial_statement_data)[names(financial_statement_data) == "public_equities_investment"] <- "public_equities_investment_usd"
names(financial_statement_data)[names(financial_statement_data) == "fixed_income_investment"] <- "fixed_income_investment_usd"
names(financial_statement_data)[names(financial_statement_data) == "private_equity_investment"] <- "private_equity_investment_usd"
names(financial_statement_data)[names(financial_statement_data) == "hedge_fund_investment"] <- "hedge_fund_investment_usd"
names(financial_statement_data)[names(financial_statement_data) == "real_asset_investment"] <- "real_asset_investment_usd"
names(financial_statement_data)[names(financial_statement_data) == "cash_and_equivalents_investment"] <- "cash_and_equivalents_investment_usd"
names(financial_statement_data)[names(financial_statement_data) == "other_investment"] <- "other_investment_usd"



# ENDOWMENT DATA (COMPUTE)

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

endowment_data <- as.data.frame(scale_investments_to_endowment("brown"))
endowment_data <- rbind(endowment_data, as.data.frame(scale_investments_to_endowment("columbia")))
endowment_data <- rbind(endowment_data, as.data.frame(scale_investments_to_endowment("cornell")))
endowment_data <- rbind(endowment_data, as.data.frame(scale_investments_to_endowment("dartmouth")))
endowment_data <- rbind(endowment_data, as.data.frame(scale_investments_to_endowment("harvard")))
endowment_data <- rbind(endowment_data, as.data.frame(scale_investments_to_endowment("penn")))
endowment_data <- rbind(endowment_data, as.data.frame(scale_investments_to_endowment("yale")))

working_df_allocs <- as.data.frame(compute_endowment_allocations("brown"))
working_df_allocs <- rbind(working_df_allocs, as.data.frame(compute_endowment_allocations("columbia")))
working_df_allocs <- rbind(working_df_allocs, as.data.frame(compute_endowment_allocations("cornell")))
working_df_allocs <- rbind(working_df_allocs, as.data.frame(compute_endowment_allocations("dartmouth")))
working_df_allocs <- rbind(working_df_allocs, as.data.frame(compute_endowment_allocations("harvard")))
working_df_allocs <- rbind(working_df_allocs, as.data.frame(compute_endowment_allocations("penn")))
working_df_allocs <- rbind(working_df_allocs, as.data.frame(compute_endowment_allocations("yale")))

endowment_data <- cbind(endowment_data, working_df_allocs)

rm(working_df_allocs)

endowment_data <- endowment_data[, -c(11, 12)]


# EXPORT COMPLETE DATASETS
usethis::use_data(endowment_metadata, financial_statement_data, endowment_data, overwrite = TRUE)
