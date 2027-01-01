# Verify the exact source tree against the shipped SHA-256 manifest.
# This checks integrity, not authenticity or scientific validity.
param([string]$Source = (Join-Path $PSScriptRoot '..'))
$ErrorActionPreference = 'Stop'
$root = (Resolve-Path -LiteralPath $Source).Path.TrimEnd([char[]]@('\','/'))
$manifest = Join-Path $root 'tools/source_sha256.csv'
$rows = @(Import-Csv -LiteralPath $manifest -Encoding UTF8)
if ($rows.Count -eq 0) { throw 'Empty source manifest.' }
$expected = @{}
foreach ($row in $rows) {
    if (-not $row.file -or $row.sha256 -notmatch '^[0-9a-f]{64}$' -or $row.bytes -notmatch '^\d+$' -or $expected.ContainsKey($row.file)) { throw 'Invalid or duplicate manifest entry.' }
    $expected[$row.file] = $row
}
$seen = @{}
# Walk directories explicitly; never descend into .git or reparse points.
$dirs = New-Object 'System.Collections.Generic.Stack[string]'
$dirs.Push($root)
while ($dirs.Count -gt 0) {
    foreach ($item in Get-ChildItem -LiteralPath ($dirs.Pop()) -Force) {
        $relative = $item.FullName.Substring($root.Length + 1).Replace('\','/')
        if ($item.Name -eq '.git' -or $relative -eq 'tools/source_sha256.csv') { continue }
        if ($item.Attributes -band [IO.FileAttributes]::ReparsePoint) { throw "Reparse point: $relative" }
        if ($item.PSIsContainer) { $dirs.Push($item.FullName); continue }
        if ($seen.ContainsKey($relative) -or -not $expected.ContainsKey($relative)) { throw "Unexpected or duplicate file: $relative" }
        $row = $expected[$relative]
        if ($relative -cne $row.file -or $item.Length -ne [long]$row.bytes -or (Get-FileHash -LiteralPath $item.FullName -Algorithm SHA256).Hash -ne $row.sha256) { throw "Changed source file: $relative" }
        $seen[$relative] = $true
    }
}
if ($seen.Count -ne $expected.Count) { throw 'Missing source files.' }
Write-Output "SHA-256 verified: $($seen.Count) source files."
