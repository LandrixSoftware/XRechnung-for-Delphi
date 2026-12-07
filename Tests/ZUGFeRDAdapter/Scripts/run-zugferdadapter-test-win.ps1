<#
  Baut + laeuft den Test des optionalen ZUGFeRD-Lesepfads (TZUGFeRDInvoiceAdapter).

  Der Adapter wird nur mit ZUGFeRD_Support uebersetzt und braucht das
  Nachbar-Repository ZUGFeRD-for-Delphi. Gebaut wird fuer Win32 und Win64,
  jeweils mit -DZUGFeRD_Support. ExitCode 0 = beide Plattformen bestanden.

  Beispiele:
    .\run-zugferdadapter-test-win.ps1
    .\run-zugferdadapter-test-win.ps1 -ZUGFeRDPath D:\pfad\src-ZUGFeRD-for-Delphi
    .\run-zugferdadapter-test-win.ps1 -Platforms Win32

  Logs: Tests\ZUGFeRDAdapter\out\<Plattform>\XRechnungZUGFeRDAdapterTest.buildlog/.runlog
#>
[CmdletBinding()]
param(
  # Pfad zu ZUGFeRD-for-Delphi (sonst $env:ZUGFERD_DIR bzw. das Nachbarverzeichnis).
  [string]$ZUGFeRDPath = $env:ZUGFERD_DIR,
  [string[]]$Platforms = @('Win32','Win64'),
  # Voller Compiler- + Testlog statt kompakter Summary.
  [switch]$ShowAll
)

$ErrorActionPreference = 'Stop'

$testDir = Split-Path -Parent $PSScriptRoot
$repo = Split-Path -Parent (Split-Path -Parent $testDir)
if ([string]::IsNullOrWhiteSpace($ZUGFeRDPath)) {
  $ZUGFeRDPath = Join-Path (Split-Path -Parent $repo) 'src-ZUGFeRD-for-Delphi'
}
if (-not (Test-Path (Join-Path $ZUGFeRDPath 'intf.ZUGFeRDInvoiceDescriptor.pas'))) {
  throw "ZUGFeRD-for-Delphi nicht gefunden: $ZUGFeRDPath (-ZUGFeRDPath oder `$env:ZUGFERD_DIR setzen)"
}
$bin = 'C:\Program Files (x86)\Embarcadero\Studio\37.0\bin'

$overall = 0
foreach ($plat in $Platforms) {
  $dcc = if ($plat -eq 'Win64') { Join-Path $bin 'dcc64.exe' } else { Join-Path $bin 'DCC32.EXE' }
  if (-not (Test-Path $dcc)) { throw "Compiler nicht gefunden: $dcc" }
  $outDir = Join-Path $testDir "out\$plat"
  $unitDir = Join-Path $outDir 'dcu'
  New-Item -ItemType Directory -Force $unitDir | Out-Null
  $exe = Join-Path $outDir 'XRechnungZUGFeRDAdapterTest.exe'
  if (Test-Path $exe) { Remove-Item $exe -Force }
  $buildLog = Join-Path $outDir 'XRechnungZUGFeRDAdapterTest.buildlog'
  $runLog = Join-Path $outDir 'XRechnungZUGFeRDAdapterTest.runlog'

  Write-Host ">>> XRechnungZUGFeRDAdapterTest ($plat)"
  & $dcc -B -DZUGFeRD_Support -U"$repo;$ZUGFeRDPath" -E"$outDir" -N"$unitDir" `
      -NS"System;Vcl;Winapi;System.Win;Xml" `
      (Join-Path $testDir 'XRechnungZUGFeRDAdapterTest.dpr') *>&1 |
    Tee-Object -FilePath $buildLog | Out-Null

  if (-not (Test-Path $exe)) {
    Write-Host 'Build fehlgeschlagen - Log:' -ForegroundColor Red
    Get-Content $buildLog | Select-Object -Last 30
    $overall = 1
    continue
  }
  if ($ShowAll) { Get-Content $buildLog }

  & $exe $repo *>&1 | Tee-Object -FilePath $runLog | Out-Null
  $code = $LASTEXITCODE
  if ($ShowAll) {
    Get-Content $runLog
  } else {
    Get-Content $runLog | Select-String -Pattern '^(PASS|FAIL)' | ForEach-Object { $_.Line }
  }
  if ($code -ne 0) { $overall = 1 }
}
exit $overall
