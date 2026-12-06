#!/usr/bin/env bash
# shared-expenses, from Ward Cunningham's Expense Calculator
# <https://c2.com/doc/expense/>

# Input should be a receipt file like:

# 	Jackson Hole Expenses
# 	    February, '81

# Cal Diller ...

# 71.25  Cowboy Steak House
# 24  M/M
# 26  Mexican
# 60  Lift Tickets
# 13.50  Pizza
# -------
# CAL

# Bill Pooley ...

# 48 * 3  Lift Tickets
# 14.04  Breakfast
# 368.16  Room
# 29.31  Drinks
# -------
# BILL

# Ward Cunningham ...

# 14.73  Gas
# 14.2
# 13.86
# 17
# 14.5
# 13.76
# -------
# GAS  Total Gas

# 15  Blue Lion
# 48  Lift
# 30.55  Anthonys
# 69.24  Alpenhof
# GAS  Total Gas
# -------
# WARD


# Total Shared Expenses ...

# CAL  Cal Diller
# BILL  Bill Pooley
# WARD  Ward Cunningham
# -------
# TOTAL / 3
# -------
# SHARE  Individual Share


# Individual Balances ...

# BILL  Bill's Expenses
# SHARE DB
# -------
# SUM
# 3.86  Telephone, Cal
# 6.01  Telephone, Ward
# -------
# DB  Due Bill


# CAL  Cal's Expenses
# SHARE DB
# -------
# SUM
# 3.86 DB  Telephone
# -------
# DC  Due Cal


# WARD  Ward's Expenses
# SHARE DB
# -------
# SUM
# 6.01 DB  Telephone
# -------
# DW  Due Ward


# Doublechecking ...

# DB
# DC
# DW
# -------
# ERROR  Unaccounted Funds



exec awk '
$1 ~ /^[A-Z]+[A-Z0-9]*$/ {
	if (sums[$1] == "" || $1 == "SUM") {
		sums[$1] = sum			# Define Symbol
		$1 = sum
		sum = 0
	}
	else {
		$1 = sums[$1]			# Dereference Symbol
	}
}

($1+0) != 0	{$1 = sprintf("%7.2f", $1)}	# Pretty Print
		{print}

$2 == "*"	{$1 *= $3}			# Explicit Calculations
$2 == "/"	{$1 /= $3}
$2 == "DB"	{$1 = -$1}
$2 == "CR"	{$1 = -$1}

NF == 0		{sum = 0}			# Implicit Summation
		{sum += $1}
' $1
