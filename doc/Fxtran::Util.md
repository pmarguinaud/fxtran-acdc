# NAME

[Fxtran::Util](../lib/Fxtran/Util.pm)

# DESCRIPTION

This module provides various utilities.

# FUNCTIONS

## updateFile

Update a file with new contents. Do do write to the file if its 
content did not change.

## runCommand

Run an external command, save the command to a file
if debug mode is enabled.

## getIncludesAndMacros

Hook for `Getopt::Click`: extract `-I` and `-D` options from the command line and
store them in the `I` and `D` options.

## loadModule

Load a Perl module dynamically. The purpose 
of this function is to avoid loading all libraries
each time the software is run.

## slurp

Read the contents of a file.

# SEE ALSO

[Fxtran::Generate](Fxtran%3A%3AGenerate.md), [Fxtran::Finder](Fxtran%3A%3AFinder.md).

# AUTHOR

philippe.marguinaud@meteo.fr

# COPYRIGHT

Meteo-France 2025
