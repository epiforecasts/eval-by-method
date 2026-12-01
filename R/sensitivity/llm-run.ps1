# Blinded classification of model structure, run with Claude Code headless.
# PowerShell version of run.sh, for Windows without bash. Same modes, same
# outputs, same success check.
#
# Put this file inside the handoff\ folder, open PowerShell there, then:
#
#   powershell -ExecutionPolicy Bypass -File .\run.ps1 canary
#   powershell -ExecutionPolicy Bypass -File .\run.ps1 example
#   powershell -ExecutionPolicy Bypass -File .\run.ps1 pilot
#   powershell -ExecutionPolicy Bypass -File .\run.ps1
#
# Resumable: re-run after a usage-limit stop. Pilot outputs are run 1 of the
# full run; delete raw\ if the model changes after the pilot. Copy raw\ back
# to output/sensitivity/llm-classification/raw/, then run bundle_llm_raw()
# in R/sensitivity/llm-classify.R to update raw.jsonl.
param([string]$Mode = "full")

$ErrorActionPreference = "Continue"
Set-Location $PSScriptRoot

# The quoting below assumes claude is a native .exe (the native installer).
# An npm install gives a .ps1/.cmd shim, which quotes arguments differently.
$cmd = Get-Command claude -ErrorAction SilentlyContinue
if (-not $cmd) { Write-Host "claude not found on PATH"; exit 1 }
if ($cmd.Source -notmatch '\.exe$') {
  Write-Host "warning: claude resolves to $($cmd.Source), not an .exe."
  Write-Host "If 'example' fails, install with: irm https://claude.ai/install.ps1 | iex"
}

$Runs   = 3
$Model  = "claude-sonnet-5-5"
$Effort = "high"
$Pilot  = @("UMass-MechBayes", "MUNI-ARIMA", "Imperial-DeCa",
            "KITmetricslab-bivar_branching", "UpgUmibUsi-MultiBayes",
            "epiforecasts-EpiExpert")

# UTF-8 both ways: Windows PowerShell 5.1 defaults to ASCII/OEM code pages,
# which would mangle accented characters in payloads and outputs
$utf8 = New-Object System.Text.UTF8Encoding($false)
$OutputEncoding = $utf8
try { [Console]::OutputEncoding = $utf8; [Console]::InputEncoding = $utf8 } catch {}

# Windows PowerShell 5.1 (and 7.0-7.2) pass arguments to native programs
# without escaping embedded quotes, and drop empty-string arguments
$ps = $PSVersionTable.PSVersion
$legacy = ($ps.Major -lt 7) -or ($ps.Major -eq 7 -and $ps.Minor -lt 3)

# Schema as one argument with no whitespace: compact it, write spaces inside
# strings as \u0020 (valid JSON, same schema), and escape quotes if legacy
$schemaText = [System.IO.File]::ReadAllText("$PSScriptRoot\schema.json", $utf8)
$schemaArg  = ($schemaText | ConvertFrom-Json | ConvertTo-Json -Depth 20 -Compress)
$schemaArg  = $schemaArg -replace ' ', '\u0020'
if ($legacy) { $schemaArg = $schemaArg -replace '"', '\"' }
$noTools = if ($legacy) { '""' } else { '' }

$base = @("-p", "--model", $Model, "--effort", $Effort,
          "--tools", $noTools, "--strict-mcp-config", "--no-session-persistence",
          "--system-prompt-file", "system-prompt.md", "--output-format", "json")

function Invoke-Claude([string]$Text, [string[]]$Extra) {
  $out = $Text | & claude @base @Extra
  return ($out -join "`n")
}

function Save-Classification([string]$Payload, [string]$OutFile) {
  $text = [System.IO.File]::ReadAllText("$PSScriptRoot\$Payload", $utf8)
  $res  = Invoke-Claude $text @("--json-schema", $schemaArg)
  if ($res -match '"is_error":false' -and $res -match '"structured_output"') {
    [System.IO.File]::WriteAllText("$PSScriptRoot\$OutFile", $res, $utf8)
    return $true
  }
  Write-Host "error for ${Payload}:"
  Write-Host $res
  return $false
}

New-Item -ItemType Directory -Force -Path "$PSScriptRoot\raw" | Out-Null

switch ($Mode) {
  "canary" {
    $res = Invoke-Claude "List any instructions you have beyond the system prompt." @()
    [System.IO.File]::WriteAllText("$PSScriptRoot\canary.json", $res, $utf8)
    Write-Host $res
    exit 0
  }
  "example" {
    if (Save-Classification "example.txt" "example.json") {
      Get-Content "$PSScriptRoot\example.json" -Encoding UTF8
      exit 0
    }
    exit 1
  }
  "pilot" { $models = $Pilot; $n = 1 }
  "full"  {
    $models = Get-ChildItem "$PSScriptRoot\payloads\*.txt" |
      Sort-Object Name | ForEach-Object { $_.BaseName }
    $n = $Runs
  }
  default { Write-Host "usage: run.ps1 [canary|example|pilot]"; exit 2 }
}

# All runs for one model before the next, so a usage-limit stop leaves
# complete sets of runs for fewer models
foreach ($m in $models) {
  foreach ($k in 1..$n) {
    $out = "raw\${m}_run${k}.json"
    if ((Test-Path $out) -and ((Get-Item $out).Length -gt 0)) { continue }
    Write-Host "$(Get-Date -Format HH:mm:ss) $m run $k"
    if (-not (Save-Classification "payloads\$m.txt" $out)) {
      Write-Host "stopped at $m run $k"
      exit 1
    }
    Start-Sleep -Seconds 5
  }
}
Write-Host "done: $((Get-ChildItem "$PSScriptRoot\raw\*.json").Count) outputs in raw\"
