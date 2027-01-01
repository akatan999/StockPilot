param(
  [Parameter(Mandatory=$true)][string]$LinearPath,
  [Parameter(Mandatory=$true)][string]$OutputPath,
  [string]$SupplementalSlidesPath = '',
  [string]$NavigationReference = '',
  [ValidateSet('Full','Standard','Custom')][string]$ContentMode = 'Full',
  [string]$CataloguePath = '',
  [string]$CustomSelectionPath = '',
  [string]$AssessmentLabel = ''
)
$ErrorActionPreference = 'Stop'
Import-Module Microsoft.PowerShell.Utility -ErrorAction Stop
$projectRoot = (Resolve-Path (Join-Path $PSScriptRoot '..\..')).Path
$resolveProjectPath = { param($Path) if ([IO.Path]::IsPathRooted($Path)) { [IO.Path]::GetFullPath($Path) } else { [IO.Path]::GetFullPath((Join-Path $projectRoot $Path)) } }
$linearPath = & $resolveProjectPath $LinearPath
if (!(Test-Path -LiteralPath $linearPath -PathType Leaf)) { throw "Linear presentation not found: $linearPath" }
$linearPath = (Resolve-Path -LiteralPath $linearPath).Path
$outPath = & $resolveProjectPath $OutputPath
$pathBudget = 240
if ($outPath.Length -gt $pathBudget) {
  throw "Final hierarchical presentation path exceeds StockPilot's Windows path budget ($pathBudget characters): $outPath. Choose a shorter final output directory or filename."
}
$outDir = Split-Path -Parent $outPath
New-Item -ItemType Directory -Force -Path $outDir | Out-Null
$sourceHash = (Get-FileHash -LiteralPath $linearPath -Algorithm SHA256).Hash
$html = [IO.File]::ReadAllText((Resolve-Path $linearPath).Path)
$slidesAt = $html.IndexOf('<div class="slides">')
if ($slidesAt -lt 0) { throw 'RevealJS slide container not found.' }
$scanStart = $html.IndexOf('>', $slidesAt) + 1
$matches = [regex]::Matches($html.Substring($scanStart), '(?is)</div\s*>|<section\b[^>]*>|</section\s*>')
$depth = 0; $currentStart = -1; $slideEnd = -1
$slides = New-Object System.Collections.Generic.List[object]
foreach ($token in $matches) {
  $absolute = $scanStart + $token.Index; $raw = $token.Value
  if ($raw -match '^</div') { if ($depth -eq 0) { $slideEnd = $absolute; break }; continue }
  if ($raw -match '^<section\b') { if ($depth -eq 0) { $currentStart = $absolute }; $depth++; continue }
  if ($raw -match '^</section') {
    $depth--; if ($depth -lt 0) { throw 'Unbalanced source slide sections.' }
    if ($depth -eq 0) {
      $chunk = $html.Substring($currentStart, ($absolute + $raw.Length) - $currentStart)
      $open = [regex]::Match($chunk, '(?is)^<section\b[^>]*>').Value
      $idMatch = [regex]::Match($open, '(?is)\bid="([^"]+)"')
      $id = if ($idMatch.Success) { $idMatch.Groups[1].Value } else { 'slide-' + ($slides.Count + 1) }
      $sectionMatch = [regex]::Match($chunk, '(?is)\bdata-section="([^"]+)"')
      $section = if ($sectionMatch.Success) { [Net.WebUtility]::HtmlDecode($sectionMatch.Groups[1].Value) } else { '' }
      $headingMatch = [regex]::Match($chunk, '(?is)<h[12][^>]*>(.*?)</h[12]>')
      $title = if ($headingMatch.Success) { [regex]::Replace($headingMatch.Groups[1].Value, '(?is)<[^>]+>', '') } else { '' }
      $title = [Net.WebUtility]::HtmlDecode(($title -replace '\s+', ' ')).Trim()
      $hash = (Get-FileHash -InputStream ([IO.MemoryStream]::new([Text.Encoding]::UTF8.GetBytes($chunk))) -Algorithm SHA256).Hash
      $slides.Add([pscustomobject]@{ id=$id; section=$section; title=$title; html=$chunk; sha256=$hash })
    }
  }
}
if ($slideEnd -lt 0 -or $depth -ne 0) { throw 'Could not find balanced end of RevealJS slides.' }
# Resolve the generic saved-directory label only in identity display fields.
if ($AssessmentLabel.Trim()) {
  $labelHtml = [Net.WebUtility]::HtmlEncode($AssessmentLabel.Trim()).Replace('$', '$$')
  foreach ($slide in $slides) {
    if ($slide.id -eq 'identity') {
      $slide.html = [regex]::Replace($slide.html, '(?s)(<p>Assessment ID</p>\s*</div>\s*<p>)assessment(</p>)', ('${1}' + $labelHtml + '${2}'))
    }
    if ($slide.id -eq 'parameter-estimation') {
      $slide.html = [regex]::Replace($slide.html, '(?is)<table\b.*?</table>', {
        param($table)
        if ($table.Value -notmatch '(?is)<th\b[^>]*>\s*assessment_id\s*</th>') { return $table.Value }
        return [regex]::Replace($table.Value, '(?is)(<td\b[^>]*>\s*)assessment(\s*</td>)', ('${1}' + $labelHtml + '${2}'))
      })
    }
  }
}
# The verbose reference-point renderer block repeats the table, configuration
# and methods slides. Remove that block while retaining all saved table values.
foreach ($slide in $slides) {
  if ($slide.id -eq 'reference-point-table') {
    $slide.html = [regex]::Replace($slide.html, '(?is)<div\b(?=[^>]*class="[^"]*cell-output-stdout[^"]*")[^>]*>.*?</div>', '')
  }
}
$hasResultSupplements = @($slides | Where-Object { $_.id -eq 'native-estimated-parameters' }).Count -gt 0
if ($SupplementalSlidesPath) {
  $supplementPath = & $resolveProjectPath $SupplementalSlidesPath
  if (!(Test-Path -LiteralPath $supplementPath -PathType Leaf)) { throw "Supplemental slides not found: $supplementPath" }
  $supplementPath = (Resolve-Path -LiteralPath $supplementPath).Path
  $supplementHash = (Get-FileHash -LiteralPath $supplementPath -Algorithm SHA256).Hash
  $supplementHtml = [IO.File]::ReadAllText($supplementPath)
  $supplementMatches = [regex]::Matches($supplementHtml, '(?is)<section\b[^>]*>.*?</section\s*>')
  if ($supplementMatches.Count -eq 0) { throw 'Supplemental file contains no slide sections.' }
  $supplementSlides = New-Object System.Collections.Generic.List[object]
  $supplementIds = New-Object System.Collections.Generic.List[string]
  $supplementDir = Split-Path -Parent $supplementPath
  foreach ($match in $supplementMatches) {
    $chunk = $match.Value
    if ([regex]::Matches($chunk, '(?is)<section\b').Count -ne 1) { throw 'Supplemental slides must be flat RevealJS sections.' }
    $open = [regex]::Match($chunk, '(?is)^<section\b[^>]*>').Value
    $idMatch = [regex]::Match($open, '(?is)\bid="([^"]+)"')
    $sectionMatch = [regex]::Match($open, '(?is)\bdata-section="([^"]+)"')
    $headingMatch = [regex]::Match($chunk, '(?is)<h[12][^>]*>(.*?)</h[12]>')
    $sectionName = if ($sectionMatch.Success) { [Net.WebUtility]::HtmlDecode($sectionMatch.Groups[1].Value) } else { '' }
    if (!$idMatch.Success -or !$sectionMatch.Success -or $sectionName.ToLowerInvariant() -notin @('results','reference points','forecasts','spatial results') -or !$headingMatch.Success) {
      throw 'Each supplemental slide requires a unique id, a supported data-section, and a heading.'
    }
    $title = [Net.WebUtility]::HtmlDecode(([regex]::Replace($headingMatch.Groups[1].Value, '(?is)<[^>]+>', '') -replace '\s+', ' ')).Trim()
    if ($supplementIds.Contains($idMatch.Groups[1].Value)) { throw "Duplicate supplemental slide ID '$($idMatch.Groups[1].Value)'." }
    $supplementIds.Add($idMatch.Groups[1].Value)
    $hash = (Get-FileHash -InputStream ([IO.MemoryStream]::new([Text.Encoding]::UTF8.GetBytes($chunk))) -Algorithm SHA256).Hash
    # Keep supplemental figures portable with the HTML, including on another machine.
    $chunk = [regex]::Replace($chunk, '(?is)<img\b[^>]*>', [System.Text.RegularExpressions.MatchEvaluator]{
      param($imageTag)
      $src = [regex]::Match($imageTag.Value, '(?is)(?<![\w-])src\s*=\s*(["''])(.*?)\1')
      if (!$src.Success -or $src.Groups[2].Value -match '^(?:data:|https?:|//|#)') { return $imageTag.Value }
      $imageSource = [Net.WebUtility]::HtmlDecode($src.Groups[2].Value)
      $imagePath = if ([IO.Path]::IsPathRooted($imageSource)) { $imageSource } else { Join-Path $supplementDir $imageSource }
      if (!(Test-Path -LiteralPath $imagePath -PathType Leaf)) { throw "Supplemental figure not found: $imagePath" }
      $mime = switch ([IO.Path]::GetExtension($imagePath).ToLowerInvariant()) {
        '.png' { 'image/png' }; '.jpg' { 'image/jpeg' }; '.jpeg' { 'image/jpeg' }; '.gif' { 'image/gif' }; '.svg' { 'image/svg+xml' }
        default { throw "Unsupported supplemental figure type: $imagePath" }
      }
      $uri = 'data:' + $mime + ';base64,' + [Convert]::ToBase64String([IO.File]::ReadAllBytes($imagePath))
      return $imageTag.Value.Replace($src.Groups[2].Value, $uri)
    })
    $supplementSlides.Add([pscustomobject]@{id=$idMatch.Groups[1].Value;section=$sectionName;title=$title;html=$chunk;sha256=$hash})
  }
  $regimeIds = @('recruitment-regime-screen-results','reference-window-selection')
  if (@($supplementSlides | Where-Object { $_.id -in $regimeIds }).Count -gt 0) { throw 'Replace legacy recruitment-screen and window-selection slides with one merged productivity regime assessment slide.' }
  if (@($supplementSlides | Where-Object { $_.id -eq 'productivity-regime-assessment' }).Count -gt 0) {
    if (@($supplementSlides | Where-Object { $_.id -eq 'productivity-regime-assessment' }).Count -ne 1 -or @($supplementSlides | Where-Object { $_.id -eq 'historical-unfished-b0-alternatives' }).Count -ne 1) { throw 'Phase 11C supplements require exactly one merged regime slide and one historical B0 comparison slide.' }
    $titles = @($supplementSlides | ForEach-Object title)
    if ($titles -notcontains 'Productivity regime assessment and selection of reference periods' -or $titles -notcontains 'Historical unfished spawning biomass: alternative B₀ definitions') { throw 'Phase 11C supplement slide titles do not match the approved labels.' }
    $suppIds = @($supplementSlides | ForEach-Object id)
    $b0MethodPos = [Array]::IndexOf($suppIds,'regulated-dynamic-b0-method')
    $f30Pos = [Array]::IndexOf($suppIds,'regulated-dynamic-f30-method')
    $b0PlotPos = [Array]::IndexOf($suppIds,'historical-unfished-b0-alternatives')
    if (($b0MethodPos -ge 0) -xor ($f30Pos -ge 0)) { throw 'Regulated B0 and matched F30 method slides must be supplied together.' }
    $methodAnchorPos = if ($f30Pos -ge 0) { $f30Pos } else { [Array]::IndexOf($suppIds,'productivity-regime-assessment') }
    if ($methodAnchorPos -lt 0 -or $b0PlotPos -ne ($methodAnchorPos + 1)) {
      throw 'Historical B0 comparison must immediately follow the last available reference-period or regulated-method slide.'
    }
  }
  # Replace equivalent diagnostic views when the reference-window versions are supplied.
  $replacementIds = @($supplementSlides | ForEach-Object id)
  if ('stockpilot-standard-configuration' -in $replacementIds) {
    for ($i = $slides.Count - 1; $i -ge 0; $i--) {
      if ($slides[$i].id -eq 'stockpilot-standard-configuration') { $slides.RemoveAt($i) }
    }
  }
  if ('productivity-regime-assessment' -in $replacementIds) {
    for ($i = $slides.Count - 1; $i -ge 0; $i--) {
      if ($slides[$i].id -in @('productivity-regime-assessment','recruitment-process-screen')) {
        $slides.RemoveAt($i)
      }
    }
  }
  if ('recruitment-recdev-regime-screen' -in $replacementIds) {
    for ($i = $slides.Count - 1; $i -ge 0; $i--) {
      if ($slides[$i].id -eq 'recruitment-process-screen') { $slides.RemoveAt($i) }
    }
  }
  if ('production-process-error' -in $replacementIds) {
    for ($i = $slides.Count - 1; $i -ge 0; $i--) {
      # The reference figure replaces a plot, not the numerical screening tables.
      if ($slides[$i].id -eq 'population-process-deviations' -or
          ($slides[$i].id -eq 'process-diagnostics' -and $slides[$i].html -notmatch '<table\b')) {
        $slides.RemoveAt($i)
      }
    }
  }
  $baseId = @($slides | ForEach-Object id)
  $b0Index = [Array]::IndexOf($baseId, 'b0-definitions')
  $rpTableIndex = [Array]::IndexOf($baseId, 'reference-point-table')
  if ($b0Index -lt 0 -or $rpTableIndex -le $b0Index) { throw 'Cannot locate the approved B0 definitions and reference-point table insertion anchors.' }
  if (@($supplementSlides | ForEach-Object id | Where-Object { $_ -in $baseId }).Count -gt 0) { throw 'A supplemental slide ID duplicates a source slide.' }
  $referenceSupplements = @($supplementSlides | Where-Object { $_.section -eq 'Reference points' })
  $forecastSupplements = @($supplementSlides | Where-Object { $_.section -eq 'Forecasts' })
  $resultSupplements = @($supplementSlides | Where-Object { $_.section -eq 'Results' })
  $spatialSupplements = @($supplementSlides | Where-Object { $_.section -eq 'Spatial results' })
  $hasResultSupplements = $hasResultSupplements -or $resultSupplements.Count -gt 0
  if ($resultSupplements.Count -gt 0) {
    $resultAnchor = [Array]::IndexOf($baseId, 'parameter-estimation')
    if ($resultAnchor -lt 0) { throw 'Cannot locate the likelihood and parameter estimation slide for Results supplements.' }
    $insertAt = $resultAnchor + 1
    foreach ($slide in $resultSupplements) { $slides.Insert($insertAt, $slide); $insertAt++ }
  }
  if ($spatialSupplements.Count -gt 0) {
    $currentIds = @($slides | ForEach-Object id)
    $resultsAnchor = [Array]::IndexOf($currentIds, 'reference-point-kobe')
    if ($resultsAnchor -lt 0) {
      $resultPositions = @(for ($i=0; $i -lt $slides.Count; $i++) { if ($slides[$i].section -match '(?i)^results$') { $i } })
      if ($resultPositions.Count) { $resultsAnchor = [int]$resultPositions[-1] }
    }
    if ($resultsAnchor -lt 0) { throw 'Cannot locate the end of the Results topic for Spatial results insertion.' }
    $insertAt = $resultsAnchor + 1
    foreach ($slide in $spatialSupplements) { $slides.Insert($insertAt, $slide); $insertAt++ }
  }
  $insertAt = $b0Index + 1
  foreach ($slide in $referenceSupplements) { $slides.Insert($insertAt, $slide); $insertAt++ }
  if ($forecastSupplements.Count -gt 0) {
    $currentIds = @($slides | ForEach-Object id)
    $forecastAnchor = [Array]::IndexOf($currentIds, 'forecast-scenario-table')
    if ($forecastAnchor -lt 0) { throw 'Cannot locate the forecast scenario table insertion anchor for Forecasts supplements.' }
    $insertAt = $forecastAnchor + 1
    foreach ($slide in $forecastSupplements) { $slides.Insert($insertAt, $slide); $insertAt++ }
  }
} else {
  $supplementPath = ''
  $supplementHash = ''
  $supplementSlides = @()
}
if ($slides.Count -lt 10 -or $slides[0].id -ne 'title-slide') { throw 'Expected a complete deck with one first title slide.' }
$completeSlideIds = @($slides | ForEach-Object id)
$canonicalManifestPath = Join-Path $projectRoot 'ss3-wise/presentation/canonical-slide-manifest.csv'
if (!(Test-Path -LiteralPath $canonicalManifestPath -PathType Leaf)) { throw "Canonical slide manifest not found: $canonicalManifestPath" }
$requiredArchitectureIds = @(Import-Csv -LiteralPath $canonicalManifestPath | Where-Object { $_.topic_key -eq 'architecture' -and $_.requirement -eq 'required' } | ForEach-Object { $_.slide_id })
$sourceIds = @($slides | ForEach-Object id)
$missingArchitecture = @($requiredArchitectureIds | Where-Object { $_ -notin $sourceIds })
if ($missingArchitecture.Count -gt 0) { throw ('Required SS3 architecture slides are missing from the source deck: ' + ($missingArchitecture -join ', ')) }
$catalogue = $null
$modeSelection = New-Object System.Collections.Generic.List[object]
if ($ContentMode -ne 'Full') {
  if (!$CataloguePath) { $CataloguePath = Join-Path $PSScriptRoot 'slide-catalogue.csv' }
  $cataloguePath = & $resolveProjectPath $CataloguePath
  if (!(Test-Path -LiteralPath $cataloguePath -PathType Leaf)) { throw "Presentation catalogue not found: $cataloguePath" }
  $catalogue = @(Import-Csv -LiteralPath $cataloguePath)
  if (!$catalogue.Count -or !(($catalogue[0].PSObject.Properties.Name) -contains 'slide_id_pattern') -or
      !(($catalogue[0].PSObject.Properties.Name) -contains 'family_id')) {
    throw 'Slide catalogue requires slide_id_pattern and family_id columns.'
  }
  $customRules = @()
  if ($ContentMode -eq 'Custom') {
    if (!$CustomSelectionPath) { throw 'Custom mode requires a custom selection CSV.' }
    $customPath = & $resolveProjectPath $CustomSelectionPath
    if (!(Test-Path -LiteralPath $customPath -PathType Leaf)) { throw "Custom selection not found: $customPath" }
    $customRules = @(Import-Csv -LiteralPath $customPath)
    if ($customRules.Count -and !(($customRules[0].PSObject.Properties.Name) -contains 'selector_type' -and
        ($customRules[0].PSObject.Properties.Name) -contains 'selector_value')) {
      throw 'Custom selection CSV requires selector_type and selector_value columns.'
    }
    if (!$customRules.Count) { throw 'Custom mode requires at least one selector.' }
  }
  $selectedIds = New-Object 'System.Collections.Generic.HashSet[string]' ([StringComparer]::OrdinalIgnoreCase)
  foreach ($slide in $slides) {
    $rule = @($catalogue | Where-Object { $slide.id -match $_.slide_id_pattern } | Select-Object -First 1)
    if (!$rule.Count) { throw "No catalogue rule matches slide '$($slide.id)'." }
    $family = [string]$rule[0].family_id
    $include = $ContentMode -eq 'Standard' -and $rule[0].standard_default -match '^(?i:yes|true|1)$'
    $reason = if ($include) { 'Standard catalogue selection' } else { 'Not selected in Standard mode' }
    if ($ContentMode -eq 'Custom') {
      $positive = @($customRules | Where-Object { $_.selector_type -match '^(?i:topic|family|slide_id|fleet|area)$' })
      $negative = @($customRules | Where-Object { $_.selector_type -match '^(?i:exclude_slide_id|exclude_family|exclude_topic|exclude_fleet|exclude_area)$' })
      $include = $false
      foreach ($selector in $positive) {
        $match = switch ($selector.selector_type.ToLowerInvariant()) {
          'topic' { $slide.section -eq $selector.selector_value -or $slide.section.ToLowerInvariant() -replace '\s+','-' -eq $selector.selector_value.ToLowerInvariant() }
          'family' { $family -eq $selector.selector_value }
          'slide_id' { $slide.id -eq $selector.selector_value }
          'fleet' { ($slide.title + ' ' + $slide.id) -match [regex]::Escape($selector.selector_value) }
          'area' { ($slide.title + ' ' + $slide.id) -match [regex]::Escape($selector.selector_value) }
          default { $false }
        }
        if ($match) { $include = $true; $reason = "Custom inclusion: $($selector.selector_type)=$($selector.selector_value)"; break }
      }
      foreach ($selector in $negative) {
        $match = switch ($selector.selector_type.ToLowerInvariant()) {
          'exclude_topic' { $slide.section -eq $selector.selector_value -or $slide.section.ToLowerInvariant() -replace '\s+','-' -eq $selector.selector_value.ToLowerInvariant() }
          'exclude_family' { $family -eq $selector.selector_value }
          'exclude_slide_id' { $slide.id -eq $selector.selector_value }
          'exclude_fleet' { ($slide.title + ' ' + $slide.id) -match [regex]::Escape($selector.selector_value) }
          'exclude_area' { ($slide.title + ' ' + $slide.id) -match [regex]::Escape($selector.selector_value) }
          default { $false }
        }
        if ($match) { $include = $false; $reason = "Custom exclusion: $($selector.selector_type)=$($selector.selector_value)" }
      }
    }
    if ($slide.id -eq 'title-slide') { $include = $true; $reason = 'Title is mandatory in every mode' }
    if ($slide.id -eq 'identity') { $include = $true; $reason = 'Assessment identity and provenance are mandatory in every mode' }
    if ($slide.id -eq 'stock-distribution') { $include = $true; $reason = 'Verified assessment geography accompanies the identity in every mode' }
    if ($include) { [void]$selectedIds.Add($slide.id) }
    $modeSelection.Add([pscustomobject]@{content_mode=$ContentMode;slide_id=$slide.id;family_id=$family;topic=$slide.section;title=$slide.title;selected=$include;reason=$reason;source_sha256=$slide.sha256})
  }
  # Resolve catalogue dependencies by stable slide ID before applying the selection.
  $changed = $true
  while ($changed) {
    $changed = $false
    foreach ($slide in $slides) {
      if (!$selectedIds.Contains($slide.id)) { continue }
      $rule = @($catalogue | Where-Object { $slide.id -match $_.slide_id_pattern } | Select-Object -First 1)[0]
      foreach ($dependency in ([string]$rule.dependencies -split ';' | Where-Object { $_ })) {
        if ($dependency -notin $completeSlideIds) { throw "Selected slide '$($slide.id)' requires unavailable slide '$dependency'." }
        if ($selectedIds.Add($dependency)) {
          $changed = $true
          $dependencyRow = @($modeSelection | Where-Object slide_id -eq $dependency)[0]
          if ($dependencyRow) { $dependencyRow.selected = $true; $dependencyRow.reason = "Required dependency of $($slide.id)" }
        }
      }
    }
  }
  for ($i=$slides.Count-1; $i -ge 0; $i--) { if (!$selectedIds.Contains($slides[$i].id)) { $slides.RemoveAt($i) } }
  $minimumSelectedSlides = if ($ContentMode -eq 'Custom') { 2 } else { 10 }
  if ($slides.Count -lt $minimumSelectedSlides -or $slides[0].id -ne 'title-slide') { throw "$ContentMode mode selected too few slides or lost its title." }
  $modeSelection | Export-Csv -NoTypeInformation -Encoding UTF8 (Join-Path $outDir 'presentation-mode-selection.csv')
}
$topics = @(
  [pscustomobject]@{key='architecture';label='SS3 architecture'},
  [pscustomobject]@{key='data';label='Data'},
  [pscustomobject]@{key='model';label='Model'},
  [pscustomobject]@{key='results';label='Results'},
  [pscustomobject]@{key='spatial-results';label='Spatial results'},
  [pscustomobject]@{key='reference-points';label='Reference points'},
  [pscustomobject]@{key='diagnostics';label='Diagnostics'},
  [pscustomobject]@{key='forecasts';label='Forecasts'}
)
function Get-TopicKey($slide) {
  $s = $slide.section.ToLowerInvariant()
  if ($s -eq 'spatial results') { return 'spatial-results' }
  if ($hasResultSupplements -and $slide.id -eq 'parameter-estimation') { return 'results' }
  # Put rendered trajectories and reference-point plots in Results, even when
  # their source slide metadata labels them as Model or Reference points.
  if ($slide.id -match '^(trajectories|reference-point-comparison|relative-biomass|relative-fishing-mortality|reference-point-kobe)$') { return 'results' }
  # Hindcast/MASE outputs are diagnostics regardless of the source slide section label.
  if ($slide.id -match 'hindcast|mase') { return 'diagnostics' }
  if ($s -match 'architect|general feature|introduction' -or (!$s -and $slide.id -match 'architecture|sub-model|model-inputs|model-process|fitting-animation|conceptual-overview')) { return 'architecture' }
  if ($s -match '^(assessment|data)$') { return 'data' }
  if (!$s -and $slide.id -match '^(population|biology|length-at-age|growth|stockrecruit|recruitment-deviations-around|ageing-imprecision|lengthweight|spawning-output|natural-mortality-by-age|.*sex-transition.*|.*hermaphrodit.*|.*transition-probability-by-age.*|.*female-fraction-by-age.*)') { return 'model' }
  if (!$s -and $slide.id -match '(biology|biological|weight-at-age|length-at-age|growth|selectivity|mortality|stock-recruit|ageing|fecundity|maturity|spawning-output|sex-transition|hermaphrodit|transition-probability-by-age|female-fraction-by-age)') { return 'model' }
  if ($slide.id -match 'population-biology|length-at-age|stockrecruit|time-varying-biological|time-varying-natural-mortality|recruitment-deviations-around|ageing-imprecision|lengthweight|spawning-output|natural-mortality-by-age|sex-transition|hermaphrodit|transition-probability-by-age|female-fraction-by-age') { return 'model' }
  if ($s -match '^(population|population biology|biology|model fit|advanced estimation|model)$') { return 'model' }
  if ($s -match '^reference points?$') { return 'reference-points' }
  if ($s -match '^results$') { return 'results' }
  if ($s -match '^(diagnostics|residuals|retrospectives|reproducibility|scope)$') { return 'diagnostics' }
  if ($s -match '^forecasts?$' -or $slide.id -match '^forecast-') { return 'forecasts' }
  if (!$s -and $slide.id -match '^diagnostic-scorecard$') { return 'diagnostics' }
  throw "Unmapped scientific slide '$($slide.id)' (data-section='$($slide.section)')."
}
$groups = [ordered]@{}
foreach ($topic in $topics) { $groups[$topic.key] = New-Object System.Collections.Generic.List[object] }
foreach ($slide in $slides | Select-Object -Skip 1) {
  $key = Get-TopicKey $slide
  if ($slide.id -eq 'stock-distribution') { $groups['data'].Insert(0, $slide) }
  else { $groups[$key].Add($slide) }
}
$empty = @($topics | Where-Object { $groups[$_.key].Count -eq 0 })
$topics = @($topics | Where-Object { $groups[$_.key].Count -gt 0 })
# Reuse saved linear decks generated during the period when the architecture
# template emitted only text for Population sub-model. Restore the original
# bundled schematic at assembly without rerendering analytical content.
$populationSlide = $groups['architecture'] | Where-Object { $_.id -eq 'population-sub-model' } | Select-Object -First 1
if ($populationSlide -and $populationSlide.html -notmatch '(?i)<img\b') {
  $originalDiagram = Join-Path $PSScriptRoot 'assets/architecture/ss3StructurePopulationSubModel.png'
  $image64 = [Convert]::ToBase64String([IO.File]::ReadAllBytes($originalDiagram))
  $figure = '<p><img role="img" class="ss3-architecture-image ss3-population-submodel-image" alt="General Stock Synthesis population sub-model schematic." src="data:image/png;base64,' + $image64 + '"><em>SS3 population sub-model schematic</em></p>'
  $closeAt = $populationSlide.html.LastIndexOf('</section>')
  $populationSlide.html = $populationSlide.html.Insert($closeAt, $figure)
}
$assigned = @($groups.Values | ForEach-Object { $_.ToArray() })
if ($assigned.Count -ne ($slides.Count - 1)) { throw 'A source slide was omitted or duplicated.' }
$ids = @($slides | ForEach-Object id)
if (($ids | Select-Object -Unique).Count -ne $ids.Count) { throw 'Duplicate source slide IDs found.' }

$parts = New-Object System.Collections.Generic.List[string]
$parts.Add($slides[0].html)
$inventory = New-Object System.Collections.Generic.List[object]
$inventory.Add([pscustomobject]@{position=1;topic='Title';topic_key='';horizontal=0;vertical=0;slide_id=$slides[0].id;title=$slides[0].title;source_sha256=$slides[0].sha256;scientific=$false})
$h = 1
foreach ($topic in $topics) {
  $children = $groups[$topic.key]
  $parts.Add('<section id="topic-' + $topic.key + '" class="topic-stack">' + (($children | ForEach-Object html) -join [Environment]::NewLine) + '</section>')
  for ($v=0; $v -lt $children.Count; $v++) {
    $slide=$children[$v]
    $inventory.Add([pscustomobject]@{position=$inventory.Count+1;topic=$topic.label;topic_key=$topic.key;horizontal=$h;vertical=$v;slide_id=$slide.id;title=$slide.title;source_sha256=$slide.sha256;scientific=$true})
  }
  $h++
}
$newSlideHtml = $parts -join [Environment]::NewLine
$newSlideHtml = [regex]::Replace($newSlideHtml, '(?is)<img\b[^>]*>', [System.Text.RegularExpressions.MatchEvaluator]{
  param($m)
  $tag = [regex]::Replace($m.Value, '(?i)\bdata-src=', 'src=')
  if ($tag -match '(?i)class="[^"]*presentation-branding-logo') { return $tag }
  $styleMatch = [regex]::Match($tag, '(?is)\sstyle="([^"]*)"')
  if ($styleMatch.Success) {
    $style = [regex]::Replace($styleMatch.Groups[1].Value, '(?i)(^|;)\s*(width|height|max-width|max-height)\s*:[^;]*', '')
    $style = $style.Trim(' ', ';')
    if ($style) { $tag = $tag.Replace($styleMatch.Value, ' style="' + $style + '"') }
    else { $tag = $tag.Replace($styleMatch.Value, '') }
  }
  [regex]::Replace($tag, '(?i)\s(?:width|height)="[^"]*"', '')
})
$firstAt = $html.IndexOf($slides[0].html, $slidesAt)
if ($firstAt -lt 0) { throw 'Cannot locate raw title slide in source.' }
$rebuilt = $html.Substring(0,$firstAt) + $newSlideHtml + $html.Substring($slideEnd)
$approvedCss = [IO.File]::ReadAllText((Join-Path $PSScriptRoot 'assets/approved-navigation-and-fit.css'))
$genericFitCorrection = @'
/* Apply the approved title/fit behavior to the native Quarto markup retained in every linear deck. */
  .reveal .slides>section.topic-stack{top:0!important}
.reveal .slides section.topic-stack>section.slide.present{position:absolute!important;top:0!important;left:0!important;transform:none!important;display:flex!important;flex-direction:column!important;justify-content:flex-start!important;align-items:stretch!important;height:100%!important}
.reveal .slides section.topic-stack>section.slide.present>h2+*{margin-top:0!important}
.reveal .slides>section#title-slide{position:relative!important;top:0!important;left:0!important;width:100%!important;height:100%!important;min-height:100%!important;box-sizing:border-box!important;overflow:hidden!important}
.reveal .slides>section#title-slide>h1{position:absolute!important;top:47%!important;left:5%!important;width:90%!important;margin:0!important;transform:translateY(-50%)!important;text-align:center!important;font-size:2.35em!important;line-height:1.12!important;z-index:1!important}
#title-slide .presentation-branding{position:absolute!important;left:3.2%!important;bottom:3.6%!important;display:flex!important;align-items:center!important;gap:18px!important;z-index:4!important}
#title-slide .presentation-branding-logo{width:auto!important;height:96px!important;max-width:96px!important;max-height:96px!important;object-fit:contain!important}
#title-slide .presentation-branding-name{font-size:22px!important}
#title-slide .presentation-branding-affiliation{font-size:16px!important}
#title-slide .presentation-repository-links{position:absolute!important;right:3.5%!important;bottom:5%!important;display:flex!important;gap:1rem!important;z-index:4!important;font-size:15px!important}
#title-slide .presentation-repository-links a{font-size:20px!important;font-weight:600!important}
.reveal .slides section.full-figure .cell,.reveal .slides section.full-figure .cell-output-display,.reveal .slides section.full-figure .quarto-figure,.reveal .slides section.full-figure figure{width:92vw!important;max-width:92vw!important;max-height:calc(100vh - 245px)!important;margin:0 auto!important;overflow:visible!important}
.reveal .slides section.full-figure .quarto-figure img,.reveal .slides section.full-figure figure img,.reveal .slides section.full-figure img{display:block!important;width:92vw!important;height:auto!important;max-width:92vw!important;max-height:calc(100vh - 285px)!important;margin:.15rem auto 0!important;object-fit:contain!important}
.reveal .slides section#reference-point-comparison{box-sizing:border-box!important;height:100%!important;display:block!important;padding:.35rem 1rem 2.4rem!important;overflow:hidden!important}
.reveal .slides section#reference-point-comparison h2{font-size:1.28em!important;margin:.05em 0 .12em!important;line-height:1.08!important}
.reveal .slides section#reference-point-comparison .cell,.reveal .slides section#reference-point-comparison .cell-output-display,.reveal .slides section#reference-point-comparison .cell-output-display>div,.reveal .slides section#reference-point-comparison figure,.reveal .slides section#reference-point-comparison figure>p{display:block!important;width:100%!important;max-width:100%!important;height:auto!important;max-height:none!important;min-width:0!important;min-height:0!important;margin:0 auto!important;overflow:visible!important;box-sizing:border-box!important}
.reveal .slides section#reference-point-comparison img[role=img]{display:block!important;width:1400px!important;height:auto!important;max-width:none!important;max-height:760px!important;object-fit:contain!important;margin:.1em auto 0!important}
.reveal .slides section#reference-point-comparison .comparison-caption{font-size:.43em!important;line-height:1.15!important;margin:.08em auto 0!important;max-width:100%!important}
.reveal .slides section.full-figure:has(.native-plot-grid){display:flex!important;flex-direction:column!important;align-items:stretch!important;box-sizing:border-box!important;min-height:0!important}
.reveal .slides section.full-figure:has(.native-plot-grid) .cell,.reveal .slides section.full-figure:has(.native-plot-grid) .cell-output-display,.reveal .slides section.full-figure:has(.native-plot-grid) .quarto-figure{display:flex!important;flex:1 1 0!important;flex-direction:column!important;align-items:stretch!important;width:100%!important;max-width:100%!important;height:100%!important;max-height:100%!important;min-width:0!important;min-height:0!important;box-sizing:border-box!important;margin:0 auto!important}
.reveal .slides section.full-figure .native-plot-grid{display:grid!important;flex:1 1 0!important;grid-template-columns:repeat(2,minmax(0,1fr))!important;grid-template-rows:repeat(2,minmax(0,1fr))!important;gap:.4rem .7rem!important;align-content:stretch!important;width:100%!important;max-width:100%!important;height:100%!important;max-height:100%!important;min-width:0!important;min-height:0!important;box-sizing:border-box!important;margin:0 auto!important;overflow:hidden!important}
.reveal .slides section.full-figure .native-plot-grid figure{display:flex!important;flex:1 1 0!important;flex-direction:column!important;align-items:center!important;justify-content:center!important;width:100%!important;max-width:100%!important;height:100%!important;max-height:100%!important;min-width:0!important;min-height:0!important;box-sizing:border-box!important;margin:0!important;overflow:hidden!important}
.reveal .slides section.full-figure .native-plot-grid img{display:block!important;flex:1 1 auto!important;width:100%!important;height:100%!important;max-width:100%!important;max-height:100%!important;min-width:0!important;min-height:0!important;box-sizing:border-box!important;margin:0 auto!important;object-fit:contain!important}
.reveal .slides section.full-figure .native-plot-grid figcaption{font-size:.42em!important;line-height:1.15!important;margin-top:.15rem!important}
/* Tabby retains its native tabs. Long tab bodies stay inside the Reveal slide and scroll independently. */
.reveal .slides section.figure-tabs.present{box-sizing:border-box!important;overflow:hidden!important}
.reveal .slides section.figure-tabs.present div[id^="tabset-"]:not(.panel-tabset-tabby){box-sizing:border-box!important;width:100%!important;max-width:100%!important;max-height:16em!important;min-height:0!important;overflow:auto!important;overscroll-behavior:contain!important;scrollbar-gutter:stable!important}
.reveal .slides section.figure-tabs.present div[id^="tabset-"]:not(.panel-tabset-tabby) .quarto-figure,.reveal .slides section.figure-tabs.present div[id^="tabset-"]:not(.panel-tabset-tabby) figure{width:100%!important;max-width:100%!important;max-height:none!important;margin:.2em auto!important;box-sizing:border-box!important}
.reveal .slides section.figure-tabs.present div[id^="tabset-"]:not(.panel-tabset-tabby) img{display:block!important;width:auto!important;max-width:100%!important;height:auto!important;max-height:11em!important;margin:.2em auto!important;object-fit:contain!important;box-sizing:border-box!important}
.reveal .slides section#reference-point-table{box-sizing:border-box!important;height:100%!important;padding:0 1rem 3.2rem!important;overflow:hidden!important}
.reveal .slides section#reference-point-table h2{margin:.08em 0 .28em!important;line-height:1.08!important}
.reveal .slides section#reference-point-table .cell,.reveal .slides section#reference-point-table .cell-output-display{width:100%!important;max-width:100%!important;margin:.1em auto!important}
.reveal .slides section#reference-point-table table{font-size:clamp(12px,1.05vw,16px)!important;line-height:1.06!important;width:100%!important;margin:0 auto!important}
.reveal .slides section#reference-point-table th,.reveal .slides section#reference-point-table td{padding:.17em .34em!important;vertical-align:middle!important}
.reveal .slides section#reference-point-table caption{font-size:.88em!important;line-height:1.05!important;padding:.15em 0!important}
'@
$responsiveViewportCorrection = [IO.File]::ReadAllText((Join-Path $PSScriptRoot 'assets/responsive-slide-content.css'))
$css = '<style id="phase8c-approved-navigation-and-fit">' + $approvedCss + [Environment]::NewLine + $genericFitCorrection + [Environment]::NewLine + $responsiveViewportCorrection + '</style>'
$headEnd = $rebuilt.IndexOf('</head>'); if ($headEnd -lt 0) { throw 'Head close not found.' }
$rebuilt = $rebuilt.Substring(0,$headEnd) + $css + $rebuilt.Substring($headEnd)

# Repair only known UTF-8-as-Windows-1252 sequences found in legacy presentation text.
$rebuilt = $rebuilt.Replace(([string][char]0x00E2 + [char]0x20AC + [char]0x0093), '&ndash;')
$rebuilt = $rebuilt.Replace(([string][char]0x00E2 + [char]0x20AC + [char]0x0094), '&mdash;')
# PowerShell's UTF-8 decoding may expose the Windows-1252 punctuation mappings as
# U+201C/U+201D instead of the original C1 control code points.
$rebuilt = $rebuilt.Replace(([string][char]0x00E2 + [char]0x20AC + [char]0x201C), '&ndash;')
$rebuilt = $rebuilt.Replace(([string][char]0x00E2 + [char]0x20AC + [char]0x201D), '&mdash;')
$rebuilt = $rebuilt.Replace(([string][char]0x00C3 + [char]0x2014), '&times;')

$tabs = New-Object System.Collections.Generic.List[string]
$grids = New-Object System.Collections.Generic.List[string]
$topicByH = @{}; $h=1
foreach ($topic in $topics) {
  $topicByH[[string]$h] = $topic.key
  $label = [Net.WebUtility]::HtmlEncode($topic.label)
  $tabs.Add('<button class="topic-tab" type="button" data-topic="' + $topic.key + '" aria-pressed="false">' + $label + '</button>')
  $cards = New-Object System.Collections.Generic.List[string]
  for ($v=0; $v -lt $groups[$topic.key].Count; $v++) {
    $slide=$groups[$topic.key][$v]; $title=[Net.WebUtility]::HtmlEncode($slide.title)
    if (!$title) { $title=[Net.WebUtility]::HtmlEncode($slide.id) }
    $cards.Add('<a class="subtopic-card" href="#/' + $h + '/' + $v + '" data-h="' + $h + '" data-v="' + $v + '" aria-label="Open ' + $title + '"><span class="card-title">' + $title + '</span></a>')
  }
  $grids.Add('<div class="subtopic-grid" data-grid="' + $topic.key + '" hidden>' + ($cards -join '') + '</div>')
  $h++
}
$map = '{' + (($topicByH.GetEnumerator() | Sort-Object { [int]$_.Key } | ForEach-Object { $_.Key + ':"' + $_.Value + '"' }) -join ',') + '}'
$nav = '<nav id="topic-navigation" aria-label="Presentation topics"><div class="topic-bar"><button id="browse-topics" class="browse-button" type="button" aria-expanded="false">Topics</button><div class="topic-tabs">' + ($tabs -join '') + '</div><span id="current-subtopic" class="current-subtopic" aria-live="polite"></span></div><section id="subtopic-panel" class="subtopic-panel" aria-label="Topic subslides" hidden><div class="panel-heading"><strong id="subtopic-heading">Choose a subtopic</strong><button id="close-subtopics" type="button" aria-label="Close subtopic menu">Close</button></div>' + ($grids -join '') + '</section></nav>'
$bodyOpen=[regex]::Match($rebuilt,'(?is)<body\b[^>]*>'); if (!$bodyOpen.Success) { throw 'Body opening tag not found.' }
$i=$bodyOpen.Index+$bodyOpen.Length
$rebuilt=$rebuilt.Substring(0,$i)+$nav+$rebuilt.Substring($i)
$rebuilt=[regex]::Replace($rebuilt,'navigationMode\s*:\s*["'']linear["'']','navigationMode: "default"',1)
$script = @'
<script>
(() => {
  const labels = { architecture: "SS3 architecture", data: "Data", model: "Model", results: "Results", "spatial-results": "Spatial results", "reference-points": "Reference points", diagnostics: "Diagnostics", forecasts: "Forecasts" };
  const topicByH = TOPIC_BY_H;
  const nav = document.getElementById("topic-navigation"), panel = document.getElementById("subtopic-panel");
  const browse = document.getElementById("browse-topics"), close = document.getElementById("close-subtopics");
  const heading = document.getElementById("subtopic-heading");
  const tabs = Array.from(nav.querySelectorAll(".topic-tab"));
  const grids = Array.from(panel.querySelectorAll(".subtopic-grid"));
  let selectedTopic = "", panelOpener = null;
  browse.disabled = !grids.length;
  function showTopic(key, opener) {
    const grid = grids.find(g => g.dataset.grid === key && g.querySelector(".subtopic-card"));
    if (!grid) return;
    if (Reveal.isOverview()) Reveal.toggleOverview(false);
    selectedTopic = key;
    panelOpener = opener;
    heading.textContent = labels[key] + " - choose a slide";
    grids.forEach(g => { g.hidden = g !== grid; });
    panel.hidden = false;
    browse.setAttribute("aria-expanded", "true");
    tabs.forEach(b => {
      const active = b.dataset.topic === key;
      b.classList.toggle("is-selected", active);
      b.setAttribute("aria-pressed", String(active));
    });
  }
  function hidePanel(restoreFocus = false) {
    panel.hidden = true;
    browse.setAttribute("aria-expanded", "false");
    tabs.forEach(b => {
      b.classList.remove("is-selected");
      b.setAttribute("aria-pressed", "false");
    });
    if (restoreFocus && panelOpener) panelOpener.focus({preventScroll: true});
  }
  function updateCurrent(e) {
    const key=topicByH[e.indexh];
    nav.querySelectorAll(".topic-tab").forEach(b=>{const a=b.dataset.topic===key;b.classList.toggle("is-current",a);if(a)b.setAttribute("aria-current","page");else b.removeAttribute("aria-current");});
    nav.querySelectorAll(".subtopic-card").forEach(c=>{const a=Number(c.dataset.h)===e.indexh&&Number(c.dataset.v)===(e.indexv||0);c.classList.toggle("is-current",a);if(a)c.setAttribute("aria-current","page");else c.removeAttribute("aria-current");});
    if(key)selectedTopic=key; hidePanel();
  }
  tabs.forEach(b => b.addEventListener("click", () => showTopic(b.dataset.topic, b)));
  browse.addEventListener("click", () => {
    if (!panel.hidden) hidePanel(true);
    else showTopic(selectedTopic || grids[0]?.dataset.grid, browse);
  });
  close.addEventListener("click", () => hidePanel(true));
  nav.querySelectorAll(".subtopic-card").forEach(c => c.addEventListener("click", e => {
    e.preventDefault();
    hidePanel(true);
    if (Reveal.isOverview()) Reveal.toggleOverview(false);
    Reveal.slide(Number(c.dataset.h), Number(c.dataset.v));
  }));
  // Intercept Escape before Reveal's document listener handles it.
  window.addEventListener("keydown", e => {
    if (e.key !== "Escape" || panel.hidden) return;
    e.preventDefault();
    e.stopImmediatePropagation();
    hidePanel(true);
  }, {capture: true});
  Reveal.on("slidechanged",updateCurrent); Reveal.on("ready",updateCurrent);
})();
</script>
'@
$script=$script.Replace('TOPIC_BY_H',$map)
$bodyEnd=$rebuilt.LastIndexOf('</body>'); if ($bodyEnd -lt 0) { throw 'Body close not found.' }
$rebuilt=$rebuilt.Substring(0,$bodyEnd)+$script+$rebuilt.Substring($bodyEnd)
[IO.File]::WriteAllText($outPath,$rebuilt,[Text.UTF8Encoding]::new($false))
$inventory | Export-Csv -NoTypeInformation -Encoding UTF8 (Join-Path $outDir 'hierarchical-slide-inventory.csv')
$sourceSlideHtml=($slides | ForEach-Object html) -join ''
$sourceImages=([regex]::Matches($sourceSlideHtml,'(?is)<img\b')).Count; $outputSlideImages=([regex]::Matches($newSlideHtml,'(?is)<img\b')).Count
if ($sourceImages -ne $outputSlideImages) { throw "Image count mismatch: source $sourceImages; output $outputSlideImages." }
if (($inventory | Where-Object scientific).Count -ne ($slides.Count - 1)) { throw 'Scientific slide count mismatch.' }
if ((Get-FileHash -LiteralPath $linearPath -Algorithm SHA256).Hash -ne $sourceHash) { throw 'Linear source changed during hierarchy generation.' }
$outHash=(Get-FileHash -LiteralPath $outPath -Algorithm SHA256).Hash
@("source=$linearPath","source_sha256=$sourceHash","supplemental_slides_path=$supplementPath","supplemental_slides_sha256=$supplementHash","supplemental_slide_ids=$(($supplementSlides | ForEach-Object id) -join ';')","content_mode=$ContentMode","assessment_display_label=$AssessmentLabel","catalogue_path=$cataloguePath","custom_selection_path=$customPath","output_sha256=$outHash","source_root_slides=$($slides.Count)","scientific_slides=$($slides.Count-1)","topic_windows=$($topics.Count)","navigation=approved shared CSS and native RevealJS slide navigation","assembly=existing rendered slide blocks plus optional validated supplement; no analytical recalculation","source_assessment_modified=no","source_linear_deck_modified=no") | Set-Content -Encoding UTF8 (Join-Path $outDir 'hierarchical-presentation-manifest.txt')
Write-Output "Built: $outPath"
Write-Output "scientific slides=$($slides.Count-1); topic windows=$($topics.Count); slide images=$outputSlideImages"
