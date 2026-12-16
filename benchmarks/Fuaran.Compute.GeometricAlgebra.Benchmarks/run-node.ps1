#Requires -Version 7.0
<#
.SYNOPSIS
  The node leg of the geometric algebra's timing program (Phase 730; DECISIONS.md D89): compile the
  program beside this script with Fable, run it under node, and print its median table.

.DESCRIPTION
  The program (Program.fs over GeometricAlgebraBench.fs) times the package's products through its
  own sources as Fable compiles them. The Fable compiler is the one this repository's tool manifest
  pins; -FableFrom names another directory whose dotnet tool manifest provides `fable`, and defaults
  to this repository's root. Nothing here is run by the verify gate.

  The JavaScript goes to a scratch root outside the repository. Its layout mirrors the
  repository's, because Fable writes each source at its path relative to the project: the src/
  projects land beside the output directory, not under it, and a mirrored root keeps them inside the
  scratch area.

    pwsh ./run-node.ps1
    pwsh ./run-node.ps1 -Runs 11 -KeepOutput

  Exit 0 = the program compiled, ran, and printed its table.
#>
[CmdletBinding()]
param(
    # A directory whose .config/dotnet-tools.json provides the `fable` command: this repository's root
    # by default.
    [string] $FableFrom = (Join-Path $PSScriptRoot '..' '..'),
    # Measured samples per case, after the warm-up.
    [int] $Runs = 10,
    # Keep the emitted JavaScript for inspection.
    [switch] $KeepOutput
)

$ErrorActionPreference = 'Stop'
Set-Location $PSScriptRoot
$global:LASTEXITCODE = 0

$project = Join-Path $PSScriptRoot 'Fuaran.Compute.GeometricAlgebra.Benchmarks.fsproj'
$repoRoot = (Resolve-Path (Join-Path $PSScriptRoot '..' '..')).Path
$relative = [IO.Path]::GetRelativePath($repoRoot, $PSScriptRoot)

$node = Get-Command node -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
if (-not $node) { throw 'node is not on PATH: the node leg cannot run without it' }
if (-not (Test-Path -LiteralPath $FableFrom -PathType Container)) { throw "-FableFrom '$FableFrom' is not a directory" }

# Keyed on this script's location, so two checkouts never wipe each other's output.
$key = [Convert]::ToHexString([Security.Cryptography.SHA256]::HashData([Text.Encoding]::UTF8.GetBytes($PSScriptRoot))).Substring(0, 12).ToLowerInvariant()
$scratch = Join-Path ([IO.Path]::GetTempPath()) "fuaran-compute-ga-bench-node-$key"
Remove-Item -Recurse -Force $scratch -ErrorAction SilentlyContinue
$outDir = Join-Path $scratch $relative
New-Item -ItemType Directory -Force -Path $outDir | Out-Null

try {
    Push-Location $FableFrom
    try {
        # Assignment, never a pipe: a pipe reports the LAST command's status.
        $fableOutput = & dotnet fable $project -o $outDir --noCache 2>&1
        $fableExit = $LASTEXITCODE
    }
    finally {
        Pop-Location
    }
    if ($fableExit -ne 0) {
        foreach ($line in @($fableOutput | ForEach-Object { [string] $_ })) { Write-Host "  $line" }
        throw "the Fable compile of the timing program failed (exit $fableExit)"
    }

    $entry = Join-Path $outDir 'Program.js'
    if (-not (Test-Path -LiteralPath $entry)) { throw "no emitted entry point at $entry" }

    Write-Host "node $(& $node.Source --version), $Runs measured runs per case"
    & $node.Source $entry $Runs
    if ($LASTEXITCODE -ne 0) { throw "the node run of the timing program failed (exit $LASTEXITCODE)" }
}
finally {
    if ($KeepOutput) { Write-Host "  kept: $scratch" }
    else { Remove-Item -Recurse -Force $scratch -ErrorAction SilentlyContinue }
}
exit 0
