param(
  [Parameter(Mandatory=$true)][string]$InputHtml,
  [Parameter(Mandatory=$true)][string]$OutputHtml
)
$ErrorActionPreference = 'Stop'
$inputPath = (Resolve-Path -LiteralPath $InputHtml).Path
$outputPath = [IO.Path]::GetFullPath($OutputHtml)
$outputDir = Split-Path -Parent $outputPath
if (!(Test-Path -LiteralPath $outputDir -PathType Container)) {
  New-Item -ItemType Directory -Force -Path $outputDir | Out-Null
}
$html = [IO.File]::ReadAllText($inputPath)
$stylePath = Join-Path $PSScriptRoot 'assets/responsive-slide-content.css'
$responsiveCss = [IO.File]::ReadAllText($stylePath)
$marker = '<style id="stockpilot-responsive-slide-content">'
$endMarker = '</style>'
if ($html.Contains($marker)) {
  $start = $html.IndexOf($marker)
  $end = $html.IndexOf($endMarker, $start)
  if ($end -lt 0) { throw 'Existing responsive style block is not closed.' }
  $html = $html.Substring(0,$start) + $marker + $responsiveCss + $endMarker + $html.Substring($end + $endMarker.Length)
} else {
  $headEnd = $html.IndexOf('</head>', [StringComparison]::OrdinalIgnoreCase)
  if ($headEnd -lt 0) { throw 'Presentation has no closing head tag.' }
  $style = $marker + $responsiveCss + $endMarker
  $html = $html.Insert($headEnd, $style)
}
$html = [regex]::Replace($html, '(?is)<img\b[^>]*>', [System.Text.RegularExpressions.MatchEvaluator]{
  param($m)
  $tag = $m.Value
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
[IO.File]::WriteAllText($outputPath,$html,[Text.UTF8Encoding]::new($false))
Write-Output ([pscustomobject]@{
  input = $inputPath
  output = $outputPath
  input_sha256 = (Get-FileHash $inputPath -Algorithm SHA256).Hash
  output_sha256 = (Get-FileHash $outputPath -Algorithm SHA256).Hash
  responsive_css_sha256 = (Get-FileHash $stylePath -Algorithm SHA256).Hash
})
