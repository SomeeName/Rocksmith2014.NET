# DLC Builder Extended

![Tests (Linux)](https://github.com/SomeeName/dlc-builder-extended/actions/workflows/test.yml/badge.svg) ![Release](https://github.com/SomeeName/dlc-builder-extended/actions/workflows/release.yml/badge.svg)

A desktop app for making custom songs (CDLC) for Rocksmith 2014, for Windows, macOS and Linux.

This is a fork of [DLC Builder](https://github.com/iminashi/Rocksmith2014.NET) by iminashi. It adds:

- Arrangements for seven- and eight-string guitar and five- and six-string bass. To play them you need the [RS Extended Range](https://github.com/SomeeName/rs-extended-range) mod.
- Import of [Charter](https://github.com/Lordszynencja/Charter) projects (.rscp) and .dcproj projects.

![DLC Builder screenshot](./.github/images/screenshot.png)

- [How to use it](samples/DLCBuilder/README.md)
- [Release notes](samples/DLCBuilder/RELEASE_NOTES.md)
- [Downloads](https://github.com/SomeeName/dlc-builder-extended/releases)

You can install it next to the original DLC Builder. Both use the same settings. Don't save projects with extended range arrangements in the original one, because it doesn't know them.

## Other Tools

### Misc Tools

Cross-platform desktop app mainly for testing the functionality of the libraries.

### Profile Debloater

Console app for removing obsolete IDs from profile files.

- [More information](samples/ProfileDebloater/README.md)

### Empty Title Fix

Console app for fixing empty Japanese titles in PSARCs created with a buggy version of the Toolkit.

- [More information](samples/EmptyTitleFix/README.md)

## Libraries

The .NET libraries that the app is built on. They are based largely on the [Song Creator Toolkit for Rocksmith](https://github.com/rscustom/rocksmith-custom-song-toolkit).

### Audio

Contains functionality for converting between wav, ogg and wem files, creating preview audio files and calculating volume values.

### ChartProject

Contains functionality for reading the project files of chart editors: .rscp from [Charter](https://github.com/Lordszynencja/Charter) and .dcproj.

### Common

Contains various types and functions used by the other libraries. Also has functionality for reading and writing profile files.

### Conversion

Contains functionality for converting XML to SNG and vice versa.

### DD

Contains functionality for generating dynamic difficulty levels.

### DD.Model

A machine learning model for predicting level counts. Created with ML.NET model builder.

### DLCProject

Contains the Arrangement and DLCProject types and also miscellaneous functionality needed for creating CDLC (DDS conversion, showlight generation, etc.).

### EOF

Contains functionality for creating an EOF project file from Rocksmith arrangements.

### PSARC

For opening and creating PSARC archives.

### SNG

For reading and writing SNG files.

### XML

[![Nuget](https://img.shields.io/nuget/v/Rocksmith2014.XML?style=plastic)](https://www.nuget.org/packages/Rocksmith2014.XML)

For reading, editing and writing XML files. Originally created for [DDC Improver](https://github.com/iminashi/DDCImprover).

### XML.Processing

Contains functionality for improving arrangements and checking them for errors. Ported from [DDC Improver](https://github.com/iminashi/DDCImprover).
