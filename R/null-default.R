#  Copyright (c) 2024 Merck & Co., Inc., Rahway, NJ, USA and its affiliates.
#  All rights reserved.
#
#  This file is part of the r2rtf program.
#
#  r2rtf is free software: you can redistribute it and/or modify
#  it under the terms of the GNU General Public License as published by
#  the Free Software Foundation, either version 3 of the License, or
#  (at your option) any later version.
#
#  This program is distributed in the hope that it will be useful,
#  but WITHOUT ANY WARRANTY; without even the implied warranty of
#  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
#  GNU General Public License for more details.
#
#  You should have received a copy of the GNU General Public License
#  along with this program.  If not, see <http://www.gnu.org/licenses/>.

#' Default value for `NULL`
#'
#' `%||%` is part of base R only since R 4.4.0. This internal definition keeps
#' the package working on every R version allowed by `Depends` in `DESCRIPTION`.
#'
#' @param x,y If `x` is `NULL`, return `y`; otherwise return `x`.
#'
#' @noRd
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}
