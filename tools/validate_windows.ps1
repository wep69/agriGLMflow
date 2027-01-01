# Run in PowerShell with the candidate extracted. Does not edit package files.
param(
    [Parameter(Mandatory=$true)][string]$EvidenceDirectory,
    [ValidateSet('smoke','full')][string]$Mode='smoke',
    [ValidateSet('core','science','all')][string]$Scope='core',
    [string]$Rscript='Rscript'
)
$ErrorActionPreference = 'Stop'
$source = (Resolve-Path (Join-Path $PSScriptRoot '..')).Path
$runner = Join-Path $PSScriptRoot 'local_validate.R'
if (Test-Path -LiteralPath $EvidenceDirectory) { throw 'Use a new evidence directory.' }
$null = Get-Command $Rscript -ErrorAction Stop
$verifier = Join-Path $PSScriptRoot 'verify_source.ps1'
& $verifier -Source $source
$manifest = Join-Path $PSScriptRoot 'source_sha256.csv'
$before = (Get-FileHash -LiteralPath $manifest -Algorithm SHA256).Hash
& $Rscript --vanilla $runner $source $EvidenceDirectory $Mode $Scope
$code = $LASTEXITCODE
& $verifier -Source $source
$after = (Get-FileHash -LiteralPath $manifest -Algorithm SHA256).Hash
if ($before -ne $after) { throw 'Source manifest changed during validation.' }
if (Test-Path -LiteralPath $EvidenceDirectory) {
    Copy-Item -LiteralPath $manifest -Destination (Join-Path $EvidenceDirectory 'source_sha256.csv')
    Set-Content -LiteralPath (Join-Path $EvidenceDirectory 'source_sha256_manifest.txt') -Value $before -Encoding ASCII
}
if ($code -ne 0) { Write-Warning 'Execution failed or was blocked. Preserve logs before correcting.' }
else { Write-Host 'Execution completed. Scientific and release review still required.' }
exit $code
