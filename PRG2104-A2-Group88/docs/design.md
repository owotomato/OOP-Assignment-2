# Design

Date: 17 Dec 2026

## 1. Project Overview

We are group 88 and are working on Dataset 4 (NYC Restaurants - Food Ordering and Delivery). 
Our Parameters are N=6, AGG=median, P=20 and Q4 twist=change. We chose D1 (Composable query API)
as our Distinction Challenge.

## 2. Packages

Our code is split up into separate layers under package a2 so dependencies only go one way:

- a2.model: Stores our core data types (FoodOrder case class and DayType enum)
- a2.io: Reads the CSV safely using Using and Source, splits quoted fields, validates rows and makes the data quality report
- a2.analysis: Holds the Analysis[R] trait, the Q1-Q4 logic, generic helpers and our D1 Query API.
- a2.report: Formats the output sections using | to separate data.
- a2.Main: Reads the file path (uses data/dataset.csv by default) and connects io, analysis and report to print the final sections.

## 3. Traits

We use a common Analysis[R] trait for all four questions so that Main can loop over one list of analyses and run them uniformly.
For D1, our Query[-A, +B] trait lets us build and combine small transformation pipelines such as map, filter, andThen, to solve Questions 1-3.

## 4. Error ADT

Every row returns Either[ParseError, FoodOrder] instead of throwing runtime errors, allowing us to tally rejected rows in the data-quality report. 
ParseError is a sealed Scala 3 enum with 7 cases (WrongColumnCount, MissingField, InvalidInt, InvalidDouble, InvalidDayType, InvalidRating, OutOfRange), plus a planned DuplicateRow case for duplicate records.