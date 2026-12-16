<div align="center">

# Pacer

[![GitHub release (latest SemVer)](https://img.shields.io/github/v/release/tbidne/pacer?include_prereleases&sort=semver)](https://github.com/tbidne/pacer/releases/)
[![ci](http://img.shields.io/github/actions/workflow/status/tbidne/pacer/ci.yaml?branch=main)](https://github.com/tbidne/pacer/actions/workflows/ci.yaml)
[![MIT](https://img.shields.io/github/license/tbidne/pacer?color=blue)](https://opensource.org/licenses/MIT)

![linux](https://img.shields.io/static/v1?label=&message=linux&logo=linux&logoColor=white&labelColor=2f353e&color=blue)
![osx](https://img.shields.io/static/v1?label=&message=osx&logo=apple&labelColor=2f353e&color=blue)
![windows](https://img.shields.io/static/v1?label=&message=windows&logo=windows&labelColor=2f353e&color=blue)

</div>

---

### Table of Contents
- [Introduction](#introduction)
- [Commands](#commands)
  - [Basic](#basic)
    - [Convert](#convert)
    - [Derive](#derive)
    - [Scale](#scale)
  - [Training Calculators](#training-calculators)
    - [Cs](#cs)
    - [Nsm](#nsm)
    - [VDot](#vdot)
  - [Miscellaneous](#miscellaneous)
    - [Chart](#chart)
- [Installation](#installation)
- [Building](#building)
  - [Frontend](#frontend)
  - [Backend](#backend)
    - [Cabal](#cabal)
    - [Stack](#stack)
    - [Nix](#nix)
- [FAQ](#faq)

# Introduction

Pacer is a CLI application for runners. Pacer offers roughly two different services:

1. Taking running data and generating graphical charts e.g. plotting runs by distance.

2. Performing convenient calculations (e.g. deriving pace from a distance and time).

# Commands

## Basic

### Convert

The `convert` command converts quantities to different units.

#### Examples

```
$ pacer convert --distance 5km --unit mi
3.11 mi

$ pacer convert --pace '5m20s /mi' --unit km
3:19 /km

$ pacer convert --pace 5:00/km --rate speed
12 km/h
```

### Derive

The `derive` command derives a third quantity from two others.

#### Examples

```
# derives the pace from distance and time
$ pacer derive --distance marathon --time 3h15m
4:37 /km

# reverse of the above (slight difference due to rounding)
$ pacer derive --distance marathon --pace 4m37s
3:14:48

# we can also convert the final result to a different unit
$ pacer derive --distance marathon --time 3h15m -u mi
7:26 /mi

$ pacer derive --pace '5m45s /mi' --time 20m
3.48 mi
```

> [!NOTE]
>
> Built-in values like `marathon` assume unit `kilometers`, if nothing else is given.

### Scale

The `scale` command is used for scaling a single quantity.

#### Examples

```
$ pacer scale --distance marathon -k 0.5
21.10 km

# we can convert the final result
$ pacer scale --distance marathon -k 0.5 -u miles
13.11 mi

$ pacer scale --pace '4m15s /km' -k 1.1
4:40 /km

# pace units are optional
$ pacer scale --pace 4m15s -k 1.1
4:40

# Pace can be used without a factor, showing some default values.
$ pacer scale --pace 4m
0.80: 3:12
0.85: 3:24
0.90: 3:36
0.95: 3:48
1.00: 4:00
1.05: 4:12
1.10: 4:24
1.15: 4:36
1.20: 4:48

$ pacer scale --speed 5m/s -k 2
10 m/s

# Can print default values like --pace, though notice that the scale is
# backwards i.e. lesser values are slower speeds, but lesser paces are
# faster.
$ pacer scale --speed 15km/h
0.80: 12.00 km/h
0.85: 12.75 km/h
0.90: 13.50 km/h
0.95: 14.25 km/h
1.00: 15.00 km/h
1.05: 15.75 km/h
1.10: 16.50 km/h
1.15: 17.25 km/h
1.20: 18.00 km/h
```

## Training Calculators

### Cs

The `cs` command approximates 'critical speed' and derived paces from a 5km time.

These approximations are simplifications of John Davis' excellent apps:

- https://apps.runningwritings.com/cv-threshold-calculator/
- https://apps.runningwritings.com/lt1-zone2-calculator/

All credit is due to him, and please consider checking out his web and mobile apps, as they are more sophisticated and comprehensive.

See [here]((https://runningwritings.com/2024/01/critical-speed-guide-for-runners.html)) for more info on critical speed.

Note that times outside of the 13:00 - 30:00 range may behave unexpectedly.

#### Examples

```
$ pacer cs --time 20m
Paces | /km
----------------
CS+   | 4:04 /km
CS    | 4:11 /km
CS-   | 4:19 /km
LT1   | 4:48 /km
Easy  | 5:27 /km
```

### Nsm

The `nsm` command derives 'norwegian singles method'-style training paces.

#### Examples

```
$ pacer nsm --distance 5km --time 20m
V.O2: 49.8

Paces     | /km
----------------
Easy      | 5:53
Threshold | 4:16

Intervals | /km
-----------------------
Long      | 4:27 - 4:35
Medium    | 4:21 - 4:29
Short     | 4:15 - 4:23

# Using only --time will assume '--distance 5km'.
$ pacer nsm --time 18m
V.O2: 56.3

Paces     | /km
----------------
Easy      | 5:20
Threshold | 3:52

Intervals | /km
-----------------------
Long      | 4:00 - 4:08
Medium    | 3:55 - 4:02
Short     | 3:49 - 3:56
```

### VDot

The `vdot` command derives Jack Daniels' vdot score and paces, given a race performance.

#### Examples

```
$ pacer vdot --distance 5km --time 20m
V.O2: 49.8

Distance      | Time    | /km
------------------------------
Marathon      | 3:11:17 | 4:32
Half Marathon | 1:31:50 | 4:21
15 km         | 1:03:47 | 4:15
10 km         | 41:28   | 4:09
5 km          | 20:00   | 4:00
2 mi          | 12:30   | 3:53
3 km          | 11:35   | 3:52
1 mi          | 5:51    | 3:38
1500 m        | 5:25    | 3:37
1000 m        | 3:28    | 3:28
800 m         | 2:44    | 3:25

Paces | /km
-------------------
E     | 4:54 - 5:53
M     | 4:26 - 4:51
T     | 4:16 - 4:28
I     | 3:51 - 3:57
R     | 3:42 - 3:49

# Using only --time will assume '--distance 5km'.
$ pacer vdot --time 18m
V.O2: 56.3

Distance      | Time    | /km
------------------------------
Marathon      | 2:52:24 | 4:05
Half Marathon | 1:22:34 | 3:55
15 km         | 57:21   | 3:49
10 km         | 37:19   | 3:44
5 km          | 18:00   | 3:36
2 mi          | 11:13   | 3:29
3 km          | 10:24   | 3:28
1 mi          | 5:15    | 3:15
1500 m        | 4:51    | 3:14
1000 m        | 3:07    | 3:07
800 m         | 2:27    | 3:04

Paces | /km
-------------------
E     | 4:27 - 5:20
M     | 4:01 - 4:24
T     | 3:52 - 4:03
I     | 3:29 - 3:34
R     | 3:21 - 3:27
```

## Miscellaneous

### Chart

The `chart` command generates graphical chart data and runs a web server that displays this data in the browser, by default on `localhost:3000`.

Charts are generated from two inputs:

- An `activities` file(s) (`json` or garmin `csv`), containing a list of all activities the user may want to chart. Multiple files will be combined.
- A `chart-requests.json` file, that determines how to construct the chart(s). The html page will contain a chart for each request in the file.

#### Examples

Building the example here i.e.

```
$ pacer chart --data examples/
```

will run a server displaying several charts like this one:

![example_chart](examples/chart.png)

See the `examples/` directory and the [faq](documentation/faq.md) for more information.

# Installation

The [releases](https://github.com/tbidne/pacer/releases) page has binaries built for several platforms. If there are no binaries for your platform, it is possible to [build pacer](#building) yourself.

# Building

## Frontend

### Prerequisites

* [`nodejs 26+`](https://nodejs.org/en/download)

### Building

Once you have `nodejs`, the frontend can be built from the `web/` directory:

```
# Change to the web directory
$ cd web

# Install nodejs dependencies
$ npm install --save

# Build frontend
$ npm run build
```

## Backend

If you have never built a haskell program before, [`cabal`](#cabal) is probably the best choice.

> [!WARNING]
>
> With the exception of [`nix`](#nix), building the backend requires that the [`frontend`](#frontend) is built first.

### Cabal

#### Prerequisites

* [`frontend`](#frontend)
* [`cabal 2.4+`](https://www.haskell.org/cabal/download.html)
* [`ghc 9.10 - 9.14`](https://gitlab.haskell.org/ghc/ghc/-/wikis/GHC%20Status)

The easiest way to install these is generally [`ghcup`](https://www.haskell.org/ghcup/).

The current "blessed" version is `ghc-9.12.4`.

#### Build Pacer

Once you have `cabal` and `ghc`, `pacer` can be built locally with `cabal build` or installed globally (e.g. `~/.local/bin/pacer`) with `cabal install`.

> [!IMPORTANT]
>
> Pacer requires git information to be available at build time, for the purposes of including some data in the binary (e.g. commit hash). Cabal's vanilla install method interfers with this, though we have a workaround that relies on passing the current directory as an environment variable:
>
> ```sh
> $ export PACER_HOME=$(pwd); cabal install exe:pacer
> ```
>
> Nix does not require such a workaround, and stack does not seem to require it either.

For further reproducibility, an optional freeze file can be used for the "blessed" compiler.

```sh
cabal build --project-file cabal.ghc<XYZ>.project
```

### Stack

#### Prerequisites

* [`frontend`](#frontend)
* [`stack`](https://docs.haskellstack.org/en/stable/)

Like `cabal` and `ghc`, `stack` can be installed with [`ghcup`](https://www.haskell.org/ghcup/).

#### Build Pacer

Once you have `stack`, `pacer` can be built with `stack build` or installed globally (i.e. `~/.local/bin/pacer`) with `stack install`.

### Nix

#### Prerequisites

* [nix](https://nixos.org/download.html)

### Manually

Building with `nix` uses [flakes](https://nixos.wiki/wiki/Flakes). `pacer` can be built with `nix build`, which will compile and run the tests.

> [!TIP]
>
> Nix will automatically build the [frontend](#frontend), so there is no need to manually invoke `nodejs`.

### Nix expression

Because `pacer` is a flake, it can be built as part of a nix expression. For instance, if you want to add `pacer` to `NixOS`, your `flake.nix` should have:

```nix
# flake.nix
{
  inputs.pacer.url = "github:tbidne/pacer/main";
}
```

Then include this in the `systemPackages`:

```nix
# wherever your global packages are defined
{
  environment.systemPackages = [
    pacer.packages."${system}".default
  ];
}
```

# FAQ

See the [faq](documentation/faq.md).
