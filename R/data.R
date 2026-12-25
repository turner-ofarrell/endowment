#' Endowment Metadata
#' A dataset containing fixed metadata for the endowments included in the other datasets.
#' @format A data frame with 7 rows and 4 variables:
#' \describe{
#'  \item{institution_name}{Full name of the institution}
#'  \item{institution_id}{A unique identifier manually assigned to each institution}
#'  \item{ipeds_unitid}{IPEDS UnitID corresponding to each institution}
#'  \item{control}{Type of institutional control (public or private)}
#' }
#' @source institution_id was manually assigned; ipeds_unitid and control taken from the Integrated Postsecondary Education Data System, National Center for Education Statistics.
#'  \url{https://nces.ed.gov/ipeds/}
#' @examples
#' head(endowment_metadata)
"endowment_metadata"

#' Financial Statement Data
#' A dataset containing data on endowment value, total investments, and standardized categorical investments pulled from the audited financial statements of the institutions included.
#' @format A data frame with 21 rows and 12 variables:
#' \describe{
#' \item{institution_id}{A unique identifier manually assigned to each institution}
#' \item{fiscal_year}{Fiscal year}
#' \item{fiscal_year_end_date}{Date on which the fiscal year (as in fiscal_yeaer) ended}
#' \item{endowment_usd}{Value of the endowment, in USD, as reported in the audited financial statements}
#' \item{total_investments_usd}{Total value of all investments, in USD, as reported in the audited financial statements}
#' \item{public_equities_investment_usd}{Value of public equities investments, in USD, as reported in the audited financial statements}
#' \item{fixed_income_investment_usd}{Value of fixed income investments, in USD, as reported in the audited financial statements}
#' \item{private_equity_investment_usd}{Value of private equity investments, in USD, as reported in the audited financial statements}
#' \item{hedge_fund_investment_usd}{Value of hedge fund investments, in USD, as reported in the audited financial statements}
#' \item{real_asset_investment_usd}{Value of real asset investments, in USD, as reported in the audited financial statements}
#' \item{cash_and_equivalents_investment_usd}{Value of cash and cash equivalent investments, in USD, as reported in the audited financial statements}
#' \item{other_investment_usd}{Value of other investments, in USD, as reported in the audited financial statements}
#' }
#' @source institution_id was manually assigned; all other data was pulled from the audited financial statements of each institution for each fiscal year.
#' @examples
#' head(financial_statement_data)
"financial_statement_data"
