module DLCBuilder.AppVersion

open System.Reflection

let programName = "DLC Builder Extended"

let repositoryOwner = "SomeeName"
let repositoryName = "dlc-builder-extended"
let repositoryUrl = $"https://github.com/%s{repositoryOwner}/%s{repositoryName}"

/// The current version of the program.
let current =
    Assembly.GetExecutingAssembly().GetName().Version

/// A three part version string prefixed with "v".
let versionString = $"v%s{current.ToString(3)}"

/// "DLC Builder Extended vX.X.X"
let programNameWithVersion = $"%s{programName} %s{versionString}"
