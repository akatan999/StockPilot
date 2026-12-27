param(
  [Parameter(Mandatory=$true)][string]$LinearPath,
  [Parameter(Mandatory=$true)][string]$BaselineInventory,
  [Parameter(Mandatory=$true)][string]$OutputDirectory,
  [string]$SupplementalSlidesPath = '',
  [string]$ResultsPath = ''
)
$ErrorActionPreference = 'Stop'
$builder = Join-Path $PSScriptRoot '..\presentation\build_hierarchical_presentation.ps1'
$before = (Get-FileHash -LiteralPath $LinearPath -Algorithm SHA256).Hash
New-Item -ItemType Directory -Force -Path $OutputDirectory | Out-Null
$fullDir = Join-Path $OutputDirectory 'full'
$standardDir = Join-Path $OutputDirectory 'standard'
$customDir = Join-Path $OutputDirectory 'custom'
New-Item -ItemType Directory -Force -Path $fullDir,$standardDir,$customDir | Out-Null
$full = Join-Path $fullDir 'full.html'
$standard = Join-Path $standardDir 'standard.html'
$custom = Join-Path $customDir 'custom.html'
$suppArgs = @{}
if ($SupplementalSlidesPath) { $suppArgs.SupplementalSlidesPath = $SupplementalSlidesPath }
& $builder -LinearPath $LinearPath -OutputPath $full -ContentMode Full @suppArgs | Out-Null
$fullInventory = Import-Csv (Join-Path $fullDir 'hierarchical-slide-inventory.csv')
$baseline = Import-Csv -LiteralPath $BaselineInventory
$idCol = if ($baseline[0].PSObject.Properties.Name -contains 'slide_id') { 'slide_id' } else { 'id' }
$titleCol = if ($baseline[0].PSObject.Properties.Name -contains 'title') { 'title' } else { 'slide_title' }
if ((@($baseline | ForEach-Object { "$($_.$idCol)|$($_.$titleCol)" }) -join "`n") -ne
    (@($fullInventory | ForEach-Object { "$($_.slide_id)|$($_.title)" }) -join "`n")) {
  throw 'Full mode slide identity, title, or order differs from the frozen baseline.'
}
& $builder -LinearPath $LinearPath -OutputPath $standard -ContentMode Standard @suppArgs | Out-Null
$selection = Import-Csv (Join-Path $standardDir 'presentation-mode-selection.csv')
$actual = Import-Csv (Join-Path $standardDir 'hierarchical-slide-inventory.csv')
$selected = @($selection | Where-Object { $_.selected -eq 'True' } | ForEach-Object slide_id)
if ((Compare-Object @($selected | Sort-Object) @($actual.slide_id | Sort-Object)).Count) {
  throw 'Standard selection manifest does not exactly match the assembled slide inventory.'
}
$fullIds = @(Import-Csv (Join-Path $fullDir 'hierarchical-slide-inventory.csv') | ForEach-Object slide_id)
$mandatoryWhenAvailable = @('summary','identity','provenance','compositions','length-compositions',
  'osa-results','diagnostic-scorecard') | Where-Object { $_ -in $fullIds }
$missingMandatory = @($mandatoryWhenAvailable | Where-Object { $_ -notin $selected })
if ($missingMandatory.Count) {
  throw ('Standard mode omitted mandatory available content: ' + ($missingMandatory -join ', '))
}
$osaPlots = @($fullIds | Where-Object { $_ -match '^osa-' })
$missingOsa = @($osaPlots | Where-Object { $_ -notin $selected })
if ($missingOsa.Count) { throw ('Standard mode omitted available OSA results or plots: ' + ($missingOsa -join ', ')) }
@'
selector_type,selector_value
slide_id,reference-point-kobe
'@ | Set-Content -Encoding utf8 (Join-Path $OutputDirectory 'custom-selectors.csv')
& $builder -LinearPath $LinearPath -OutputPath $custom -ContentMode Custom `
  -CustomSelectionPath (Join-Path $OutputDirectory 'custom-selectors.csv') @suppArgs | Out-Null
$customIds = @(Import-Csv (Join-Path $customDir 'hierarchical-slide-inventory.csv') | ForEach-Object slide_id)
if ('title-slide' -notin $customIds -or 'reference-point-kobe' -notin $customIds -or
    'relative-biomass' -notin $customIds -or 'relative-fishing-mortality' -notin $customIds) {
  throw 'Custom mode did not retain its requested slide and catalogue dependencies.'
}
# Negative test: an unresolvable selector must not yield an apparently valid sparse deck.
@'
selector_type,selector_value
slide_id,phase16b-deliberately-missing-slide
'@ | Set-Content -Encoding utf8 (Join-Path $OutputDirectory 'negative-selectors.csv')
$negativeFailed = $false
try {
  & $builder -LinearPath $LinearPath -OutputPath (Join-Path $OutputDirectory 'negative.html') `
    -ContentMode Custom -CustomSelectionPath (Join-Path $OutputDirectory 'negative-selectors.csv') @suppArgs | Out-Null
} catch { $negativeFailed = $true }
if (!$negativeFailed) { throw 'Negative selector test did not fail.' }
if ((Get-FileHash -LiteralPath $LinearPath -Algorithm SHA256).Hash -ne $before)
  { throw 'Mode assembly changed its Full linear source.' }
$results = @(
  [pscustomobject]@{test='Full frozen identity and order';status='PASS';details="$($fullInventory.Count) slides"}
  [pscustomobject]@{test='Standard selection matches inventory';status='PASS';details="$($actual.Count) selected slides"}
  [pscustomobject]@{test='Standard mandatory diagnostics and provenance';status='PASS';details=($mandatoryWhenAvailable -join '; ')}
  [pscustomobject]@{test='Custom dependencies resolved';status='PASS';details=($customIds -join ';')}
  [pscustomobject]@{test='Invalid Custom selection rejected';status='PASS';details='Builder failed as expected'}
)
if ($ResultsPath) {
  New-Item -ItemType Directory -Force -Path (Split-Path -Parent $ResultsPath) | Out-Null
  $results | Export-Csv -NoTypeInformation -Encoding utf8 -LiteralPath $ResultsPath
}
$results | Format-Table -AutoSize
