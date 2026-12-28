$root = Split-Path $PSScriptRoot
$word = New-Object -ComObject Word.Application
$word.Visible = $false
Get-ChildItem "$root\papers\*\supplementary\*.docx" | ForEach-Object {
  $doc = $word.Documents.Open($_.FullName, $false, $true)
  $doc.ExportAsFixedFormat(($_.FullName -replace 'docx$', 'pdf'), 17, $false, 0, 0, 1, 1, 0, $false)
  $doc.Close($false)
}
$word.Quit()
