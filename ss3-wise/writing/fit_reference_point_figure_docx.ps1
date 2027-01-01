param(
  [Parameter(Mandatory = $true)]
  [string]$DocumentPath,
  [switch]$SkipFigureFit
)

$ErrorActionPreference = 'Stop'
$DocumentPath = (Resolve-Path -LiteralPath $DocumentPath).Path
Add-Type -AssemblyName System.IO.Compression

$fileStream = [System.IO.File]::Open($DocumentPath, [System.IO.FileMode]::Open,
  [System.IO.FileAccess]::ReadWrite, [System.IO.FileShare]::None)
$archive = [System.IO.Compression.ZipArchive]::new($fileStream,
  [System.IO.Compression.ZipArchiveMode]::Update, $false)
try {
  $entry = $archive.GetEntry('word/document.xml')
  if ($null -eq $entry) { throw 'DOCX package is missing word/document.xml.' }
  $reader = [System.IO.StreamReader]::new($entry.Open())
  try { $xmlText = $reader.ReadToEnd() } finally { $reader.Dispose() }

  $document = [System.Xml.XmlDocument]::new()
  $document.PreserveWhitespace = $true
  $document.LoadXml($xmlText)
  $ns = [System.Xml.XmlNamespaceManager]::new($document.NameTable)
  $ns.AddNamespace('w', 'http://schemas.openxmlformats.org/wordprocessingml/2006/main')
  $ns.AddNamespace('wp', 'http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing')
  $ns.AddNamespace('a', 'http://schemas.openxmlformats.org/drawingml/2006/main')
  # A Word cell must end with a paragraph after a nested table. Quarto can
  # leave only a closing bookmark after the table in a captioned cell.
  $cells = $document.SelectNodes('//w:tc[*[self::w:tbl or self::w:p][last()][self::w:tbl]]', $ns)
  foreach ($cell in $cells) {
    $w = $ns.LookupNamespace('w')
    $paragraph = $document.CreateElement('w', 'p', $w)
    $properties = $document.CreateElement('w', 'pPr', $w)
    $spacing = $document.CreateElement('w', 'spacing', $w)
    # Use a one-point line to keep the empty paragraph from changing page fit.
    [void]$spacing.SetAttribute('line', $w, '20')
    [void]$spacing.SetAttribute('lineRule', $w, 'exact')
    [void]$properties.AppendChild($spacing)
    [void]$paragraph.AppendChild($properties)
    [void]$cell.AppendChild($paragraph)
  }
  if ($SkipFigureFit -and $cells.Count -eq 0) { return }

  if (-not $SkipFigureFit) {
    $body = $document.SelectSingleNode('/w:document/w:body', $ns)
    $target = $null
    $children = $body.ChildNodes
    for ($i = 0; $i -lt $children.Count; $i++) {
      $paragraph = $children.Item($i)
      if ($paragraph.LocalName -ne 'p') { continue }
      $text = ($paragraph.SelectNodes('.//w:t', $ns) | ForEach-Object { $_.InnerText }) -join ''
      if ($text -notmatch 'Historical stock status against reference points') { continue }
      for ($j = $i + 1; $j -lt $children.Count; $j++) {
        $candidate = $children.Item($j)
        if ($candidate.LocalName -eq 'tbl' -and $candidate.SelectSingleNode('.//w:drawing', $ns)) {
          $target = $candidate
          break
        }
        if ($candidate.LocalName -eq 'p' -and (($candidate.SelectNodes('.//w:t', $ns) | ForEach-Object { $_.InnerText }) -join '') -match '^\s*\d+(\.\d+)*\s+\S') { break }
      }
      break
    }
    if ($null -eq $target) { throw 'Could not locate the reference-point comparison figure after its section heading.' }

    $tableProperties = $target.SelectSingleNode('w:tblPr', $ns)
    $tableWidth = $tableProperties.SelectSingleNode('w:tblW', $ns)
    if ($null -eq $tableWidth) {
      $tableWidth = $document.CreateElement('w', 'tblW', $ns.LookupNamespace('w'))
      $tableProperties.PrependChild($tableWidth) | Out-Null
    }
    [void]$tableWidth.SetAttribute('type', $ns.LookupNamespace('w'), 'pct')
    [void]$tableWidth.SetAttribute('w', $ns.LookupNamespace('w'), '5000')

    $targetTwips = '14400' # 10 in, matching the landscape page's usable width.
    $gridColumn = $target.SelectSingleNode('w:tblGrid/w:gridCol', $ns)
    if ($null -eq $gridColumn) { throw 'Reference-point figure table has no grid column.' }
    [void]$gridColumn.SetAttribute('w', $ns.LookupNamespace('w'), $targetTwips)
    foreach ($cellWidth in $target.SelectNodes('.//w:tcPr/w:tcW', $ns)) {
      [void]$cellWidth.SetAttribute('w', $ns.LookupNamespace('w'), $targetTwips)
      [void]$cellWidth.SetAttribute('type', $ns.LookupNamespace('w'), 'dxa')
    }

    $imageExtent = $target.SelectSingleNode('.//wp:extent', $ns)
    if ($null -eq $imageExtent) { throw 'Reference-point comparison figure has no inline image extent.' }
    $oldWidth = [double]$imageExtent.GetAttribute('cx')
    $oldHeight = [double]$imageExtent.GetAttribute('cy')
    if ($oldWidth -le 0 -or $oldHeight -le 0) { throw 'Reference-point figure has an invalid image aspect ratio.' }
    $newWidth = [long](10 * 914400)
    $newHeight = [long][math]::Round($newWidth * $oldHeight / $oldWidth)
    foreach ($extent in $target.SelectNodes('.//wp:extent | .//a:ext', $ns)) {
      [void]$extent.SetAttribute('cx', $newWidth.ToString())
      [void]$extent.SetAttribute('cy', $newHeight.ToString())
    }

  }

  $entry.Delete()
  $replacement = $archive.CreateEntry('word/document.xml', [System.IO.Compression.CompressionLevel]::Optimal)
  $settings = [System.Xml.XmlWriterSettings]::new()
  $settings.Encoding = [System.Text.UTF8Encoding]::new($false)
  $settings.Indent = $false
  $output = $replacement.Open()
  $writer = [System.Xml.XmlWriter]::Create($output, $settings)
  try { $document.Save($writer) } finally { $writer.Dispose(); $output.Dispose() }
  if ($cells.Count -gt 0) {
    Write-Output ("Completed {0} Word table cells ending in nested tables." -f $cells.Count)
  }
  if (-not $SkipFigureFit) {
    Write-Output ("Set reference-point report figure to {0:N1} × {1:N1} in on its landscape page." -f ($newWidth / 914400), ($newHeight / 914400))
  }
}
finally {
  $archive.Dispose()
  $fileStream.Dispose()
}
