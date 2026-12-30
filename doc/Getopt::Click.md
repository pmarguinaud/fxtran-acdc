# NAME

[Getopt::Click](../lib/Getopt/Click.pm) - Attach command line options to Perl routines

# SYNOPSIS

Implement a `clickable` package:

    package clickable;

    use Getopt::Click;

    &click (<< "EOF");
      verbose|v                 -- This is a boolean option
      count=i                   -- This is an integer option      -- 1
      name=s                    -- This is a string option        -- default
      list=s@                   -- This is a list option          -- value1,value2
      hash=s%                   -- This is a hash option          -- key1=value1,key2=value2
      clist=s@,                 -- This is a compact list option  -- value1,value2
      chash=s%,                 -- This is a compact hash option  -- key1=value1,key2=value2
    EOF
    sub method1
    {
      my ($opts, @args) = @_;

      # $opts = {...} contains parsed options
      # @args contains the remaining arguments
    }

    1;

then a `clickme.pl` script:

    #!/usr/bin/env perl

    use clickable;

    'clickable'->run (@ARGV);

and run the script:

    $ ./clickme.pl method1 --verbose --count 3 --list a --list b --clist c,d file1 file2
    $ ./clickme.pl --help
    $ ./clickme.pl method1 --help

# DESCRIPTION

This module is similar to the Python _click_ module: it maps commands and options from the
command line to routines and arguments. Each call to `click` describes the options of the
routine which follows; the name of the command is the name of this routine.

Command lines are parsed by [Getopt::Long](Getopt%3A%3ALong.md), with its default configuration.

# DESCRIBING OPTIONS

`click` takes one or several strings, with an option per line:

    specification -- description -- default

The description and the default are optional. The specification is a name, optionally followed by
aliases (`verbose|v`), and by a type:

- nothing, or `!`

    Boolean option; `--name` and `--noname` are accepted.

- `+`

    Counter, incremented each time the option is seen.

- `=s`, `=i`, `=f`

    String, integer, real number.

- `:s`, `:i`, `:f`

    Same, but the value may be omitted.

- `=s@`, `=i@`, `=f@`

    List, as in [Getopt::Long](Getopt%3A%3ALong.md). The option is repeated: `--list a --list b`. Values may contain commas.

- `=s%`, `=i%`, `=f%`

    Hash, as in [Getopt::Long](Getopt%3A%3ALong.md). The option is repeated: `--hash a=1 --hash b=2`. The value is
    mandatory, and may contain `=` and commas.

- `=s@,`, `=i@,`, `=f@,`

    Compact list: a single string, with values separated by commas: `--clist a,b`.

- `=s%,`, `=i%,`, `=f%,`

    Compact hash: a single string, with `key=value` pairs separated by commas: `--chash a=1,b=2`.
    The value may contain `=`, and is 1 if omitted.

Compact lists and hashes may be overridden: if the option is repeated, then the last value replaces the previous
ones, and an empty string gives an empty list or hash. Their elements cannot contain commas.

Defaults of lists and hashes are always written in the compact form. Values from the command line
replace the default; they are not added to it.

A `help` option is added to all commands.

# ARGUMENTS OF ROUTINES

`Getopt::Click` reads the source code of the routine to find the names of its scalar arguments. It
recognizes `my (...) = @_;`, `my $x = shift;` and signatures, at the beginning of the routine. Each
argument receives the value of the option with the same name, except for:

- `$opts`

    A reference to a hash with all options.

- `$class` (first argument)

    The name of the package.

- `$self` or `$this` (first argument)

    An object of the package; see ["OBJECTS"](#objects.md).

If the routine has no `$opts` argument, then all options are passed as a list of keys and values after
the scalar arguments. The remaining arguments of the command line come last.

# OBJECTS

When the first argument of the routine is `$self`, an object is created. If the last argument of
`click` is an array reference, it contains the options to be passed to the constructor, and possibly
the names of the constructor (default is `new`) and of a method to be called at the end:

    &click (<< "EOF", ['path=s -- Path of the database', ctor => 'open', dtor => 'close']);
      limit=i   -- Maximum number of results  -- 10
    EOF
    sub search
    {
      my ($self, $opts, @args) = @_;
      ...
    }

# HOOKS

## clickHook

    &clickHook (before => sub { my ($opts, $argv, $method) = @_; ... });
    &clickHook (after  => sub { my ($opts, $argv, $method) = @_; ... });

Register hooks for all the commands of the current package. Hooks may be registered several times, and are
called in order.

- before

    Called before parsing. `$argv` is a reference to the arguments of the command, up to `--`; the hook may
    modify it. What the hook stores in `$opts` is added to the options, and supersedes parsed values.

- after

    Called after parsing. `$opts` contains all the options, and `$argv` the remaining arguments; the hook may
    modify both, or die if they are not valid.

For instance, to accept the `-I` and `-D` options of compilers:

    &clickHook
    (
      before => sub
      {
        my ($opts, $argv) = @_;
        for my $x (qw (I D))
          {
            $opts->{$x} = [grep { m/^-$x/ } @$argv];
            @$argv = grep { ! m/^-$x/ } @$argv;
          }
      },
    );

# RUNNING COMMANDS

## run

    'clickable'->run (@ARGV);

Exported in the clickable package. The first argument is the name of the command. `run` returns what the
routine returns, in the same context; use `exit ('clickable'->run (@ARGV))` if this is an exit code.

`run` dies if the command does not exist or if options are not valid; the routine is not called in these
cases. `--help` prints the options of all commands, or of a single one if it follows the name of a command,
and exits.

# CLASS METHODS

## getPackageList

    my @package = 'Getopt::Click'->getPackageList ();

Names of clickable packages.

## getMethodList

    my @method = 'Getopt::Click'->getMethodList ($package);

Names of the commands of a package.

## getOptionList

    my $hopts = 'Getopt::Click'->getOptionList (package => $package, method => $method);

Reference to a hash; keys are specifications for [Getopt::Long](Getopt%3A%3ALong.md) (such as `name=s`, `list=s@` or
`verbose|v!`), values are defaults, as they were written. Compact lists and hashes are strings (`clist=s`). If `method` is not present, then
options of all commands are returned.

## getMethodHelpAsString

    my $help = 'Getopt::Click'->getMethodHelpAsString ($package, $method);

## commandLineToHash

    my %opts = 'Getopt::Click'->commandLineToHash (package => $package, method => $method, argv => \@argv);

Parse a command line without running the command. Options are removed from `@argv`.

## hashToCommandLine

    my @argv = 'Getopt::Click'->hashToCommandLine (package => $package, method => $method, opts => \%opts);

Reverse operation; options which do not belong to the command, or whose value is not defined, are skipped.
Lists and hashes which are empty are skipped too, unless they are compact; in this case, the default will apply.

# LIMITS

The source code of the clickable package has to be readable, and the routine has to follow the call to
`click`; this does not work for code created with `eval`.

# SOURCE CODE

The source code is available at [https://github.com/pmarguinaud/Getopt-Click](https://github.com/pmarguinaud/Getopt-Click).

Please report bugs at [https://github.com/pmarguinaud/Getopt-Click/issues](https://github.com/pmarguinaud/Getopt-Click/issues).

# SEE ALSO

[Getopt::Long](Getopt%3A%3ALong.md), [Getopt::Long::Descriptive](Getopt%3A%3ALong%3A%3ADescriptive.md), [App::Cmd](App%3A%3ACmd.md)

# AUTHOR

pmarguinaud@hotmail.com

# COPYRIGHT AND LICENSE

Copyright (c) 2025-2026 Philippe Marguinaud

This library is free software; you can redistribute it and/or modify it under the same terms as Perl itself.
