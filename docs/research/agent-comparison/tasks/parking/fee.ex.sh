#!/bin/sh
# Usage: ./fee FILE. Prints the fee for each line of FILE, by `Parking.main/1`.
cd "$(dirname "$0")" && mix run -e 'Parking.main(System.argv())' -- "$1"
