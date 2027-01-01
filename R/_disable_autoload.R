# SPDX-License-Identifier: AGPL-3.0-or-later
# Copyright (C) 2026 Julio Bauer Cantuaria
# Shiny would otherwise source every R/*.R file before app.R, then app.R sources
# the same modules again. app.R already loads engine-modules.txt, so autoload
# only repeats that work before HTTP is ready.
