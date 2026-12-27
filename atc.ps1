# atc.ps1: install, update and run ATC on Windows from the files published on GitHub releases.
#
#   irm https://raw.githubusercontent.com/lampepfl/atc/refs/heads/main/atc.ps1 -OutFile atc.ps1
#   powershell -ExecutionPolicy Bypass -File .\atc.ps1 setup   # installs atc, downloads the latest release
#   atc -C C:\my-project                                       # runs ATC (any argument that is not a command)
#
# `atc help` lists the wrapper commands. The wrapper keeps the release's jars in
# %USERPROFILE%\.atc\jars and starts Java with them itself. The Unix `atc` wrapper is the model
# for it, and start.ps1 runs a checkout's build through it. Keep this file ASCII: Windows
# PowerShell reads a script without a byte order mark in the system code page.
$ErrorActionPreference = 'Stop'
# Windows PowerShell 5.1 may not offer TLS 1.2 by default, and its progress bar slows downloads.
[Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor [Net.SecurityProtocolType]::Tls12
$ProgressPreference = 'SilentlyContinue'

$OwnerRepo = 'lampepfl/atc'
$ScriptSourceUrl = "https://raw.githubusercontent.com/$OwnerRepo/refs/heads/main/atc.ps1"
$ReleaseApiUrl = "https://api.github.com/repos/$OwnerRepo/releases/latest"
$OnWindows = [Environment]::OSVersion.Platform -eq 'Win32NT'
# ATC keeps its configuration in %USERPROFILE%\.atc (Java's user.home), which can differ from
# PowerShell's $HOME on a domain account.
$AtcHome = Join-Path $(if ($env:USERPROFILE) { $env:USERPROFILE } else { $HOME }) '.atc'
# Absolute, since .NET resolves a relative path against the process directory, not PowerShell's.
$CacheDir = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath(
  $(if ($env:ATC_CACHE_DIR) { $env:ATC_CACHE_DIR } else { Join-Path $AtcHome 'jars' }))
$InstallDir = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath(
  $(if ($env:ATC_INSTALL_DIR) { $env:ATC_INSTALL_DIR } else { Join-Path $AtcHome 'bin' }))
# The release files the wrapper installs together.
$ReleaseFiles = @('atc.jar', 'atc-lib.jar')
# "<release id>|<tag>" of the installed release, written after its files are in place.
$ReleaseMarker = Join-Path $CacheDir 'release.txt'

function Show-Help {
  Write-Host @"
atc: install, update and run ATC

Usage:
  atc [atc-args...]        Run ATC with the downloaded release (same as 'atc run'). The first
                           run downloads the latest release when none is installed.
  atc run [atc-args...]    Run ATC; every argument except -Xmx/-Xms is passed to it ('atc run --help').
  atc setup                Install this wrapper and atc.cmd into $InstallDir,
                           put that directory on the user PATH and download the latest release.
  atc update               Download the latest release when it is missing or out of date.
  atc self update          Replace this wrapper with the latest one from GitHub.
  atc self uninstall       Remove the wrapper, the downloaded release and the PATH entry
                           ($AtcHome\config.json and keys.properties are kept).
  atc help                 Show this help.

Locations:
  Wrapper:  $InstallDir  (override with ATC_INSTALL_DIR)
  Release:  $CacheDir  (override with ATC_CACHE_DIR)

JVM options (taken by the wrapper, passed to java, not to ATC):
  -Xmx<size>           maximum heap, e.g. -Xmx4g (default: -Xmx2g)
  -Xms<size>           initial heap, e.g. -Xms512m (default: -Xms256m)
                       Both go after defaults and ATC_JAVA_OPTS, so they win over values given there.

Environment:
  ATC_JAVA_OPTS        extra JVM flags for 'atc run' (placed after defaults, so -Xmx/-Xms here
                       override the defaults; command-line -Xmx/-Xms arguments win over both)
  ATC_CHECK_UPDATES=0  skip the release check on interactive startup
  ATC_NO_ANIMATION=1   print plain progress lines in setup and update instead of the tower
  GITHUB_TOKEN         raises the GitHub API rate limit for release checks
"@
}

# ---------------------------------------------------------------------------
# Release metadata
# ---------------------------------------------------------------------------

# The latest release's metadata. $TimeoutSec bounds the startup check; 0 waits.
function Get-LatestRelease([int]$TimeoutSec = 0) {
  $headers = @{}
  if ($env:GITHUB_TOKEN) { $headers.Authorization = "Bearer $env:GITHUB_TOKEN" }
  try {
    Invoke-RestMethod -Uri $ReleaseApiUrl -Headers $headers -UseBasicParsing -TimeoutSec $TimeoutSec
  } catch {
    $response = $_.Exception.Response
    $status = if ($response) { [int]$response.StatusCode } else { 0 }
    if ($status -eq 401) {
      throw "GitHub API returned 401 Unauthorized for $ReleaseApiUrl. Check or unset GITHUB_TOKEN."
    }
    if ($status -eq 403) {
      throw "GitHub API returned 403 Forbidden for $ReleaseApiUrl. You may be rate limited; set GITHUB_TOKEN to raise the rate limit."
    }
    if ($status -eq 404) { throw "GitHub API returned 404 for ${ReleaseApiUrl}: $OwnerRepo has no published release yet." }
    throw "Failed to query the GitHub API at ${ReleaseApiUrl}: $($_.Exception.Message)"
  }
}

function Get-ReleaseKey($release) {
  if (-not $release.id -or -not $release.tag_name) { throw 'Failed to parse the latest release metadata.' }
  "$($release.id)|$($release.tag_name)"
}

# The download URL and SHA-256 digest of each release file. A file without an https URL or a
# digest fails the release: nothing is installed that cannot be verified.
function Get-ReleaseAssets($release) {
  $assets = @{}
  foreach ($name in $ReleaseFiles) {
    $asset = @($release.assets | Where-Object { $_.name -ceq $name })[0]
    if (-not $asset) { throw "The latest release has no $name yet; it is attached when the release build finishes. Try again in a few minutes." }
    $url = [string]$asset.browser_download_url
    if (-not $url.StartsWith('https://')) { throw "Refusing a non-https download URL for ${name}: $url" }
    # The size, which the setup tower measures the download against; 0 when unknown.
    $size = 0L
    if (-not [long]::TryParse([string]$asset.size, [ref]$size) -or $size -lt 0) { $size = 0L }
    if ([string]$asset.digest -match '^sha256:([0-9a-fA-F]{64})$') {
      $assets[$name] = @{ Url = $url; Hash = $Matches[1].ToLowerInvariant(); Size = $size }
    } else {
      throw "No SHA-256 digest in the release metadata for $name; refusing to install an unverified file."
    }
  }
  $assets
}

# The bytes of all the release files, or 0 when a size is missing.
function Get-ReleaseSize($Assets) {
  $total = 0L
  foreach ($name in $ReleaseFiles) {
    if ($Assets[$name].Size -le 0) { return 0L }
    $total += $Assets[$name].Size
  }
  $total
}

# ---------------------------------------------------------------------------
# The setup tower
# ---------------------------------------------------------------------------

# While setup or update works, the tower of ATC's start-up banner (Banner.tower in
# tui/src/atc/ui/Banner.scala) lights up one part per stage, each with a label on its row:
#
#      . * .  ....  ready                  the beacon: the release is installed
#   +====+====+
#   \ :|:#:| / .    verify checksums       the cab: the checksums
#    '==+=+=='
#       | |
#       |:| .....   download atc v0.2.3    the shaft: the download, a column of light rising
#       | |         118.4 / 206.4 MB       with the bytes
#   ====+=+==== .   Java 21 - ... - PATH   the base: setup's checks (update: what is installed)
#
# It is the tower of the Unix `atc` wrapper, frame for frame: change both together. The steps
# record what happened in a shared table (Set-TowerState), and a renderer in a runspace of its
# own draws from it about 20 times a second, so no step ever waits for a frame. A part that is
# not lit yet is drawn with the thin twin of its glyphs, so lit and unlit differ without colour
# too. The last frame of a successful run is the banner's tower. Only a run with stdout and
# stderr on a terminal that understands VT sequences gets the tower, and a terminal under 54
# columns gets status lines instead; TERM=dumb, CI or ATC_NO_ANIMATION=1 get the plain lines a
# log gets. Box drawing needs a UTF-8 console (chcp 65001); other code pages get the ASCII tower.
$script:Tower = $null
# What the run is doing, for the messages after a failure or an interruption: base, release,
# download or verify.
$script:TowerStage = ''
# What Add-UserPathEntry did: added, present or skipped.
$script:PathState = ''

# Progress lines: printed in a plain run, drawn by the tower otherwise.
function Write-Info([string]$Text) {
  if (-not $script:Tower) { Write-Host $Text }
}

# Lines worth keeping either way: printed now in a plain run, below the tower otherwise.
function Write-After([string]$Text) {
  if ($script:Tower) { $script:Tower.After.Add($Text) } else { Write-Host $Text }
}

function Write-Warn([string]$Text) {
  if ($script:Tower) { $script:Tower.Warnings.Add($Text) } else { Write-Warning $Text }
}

function Get-TowerColumns {
  $cols = 0
  try { $cols = [Console]::WindowWidth } catch { }
  if ($cols -gt 0) { $cols } else { 80 }
}

function Test-TowerTerminal {
  if ([Console]::IsOutputRedirected -or [Console]::IsErrorRedirected) { return $false }
  try { [bool]$Host.UI.SupportsVirtualTerminal } catch { $false }
}

# full (the tower), narrow (status lines) or plain (the lines of a log). Windows' legacy
# console, which does not move the cursor for VT sequences, gets the plain lines.
function Get-TowerMode {
  if (-not (Test-TowerTerminal)) { return 'plain' }
  if ($env:TERM -eq 'dumb' -or $env:CI) { return 'plain' }
  if ($env:ATC_NO_ANIMATION -and $env:ATC_NO_ANIMATION -ne '0') { return 'plain' }
  $cols = Get-TowerColumns
  if ($cols -ge 54) { 'full' } elseif ($cols -ge 24) { 'narrow' } else { 'plain' }
}

# ~\... for a path under the profile directory.
function Get-TowerHomePath([string]$Path) {
  $base = $(if ($env:USERPROFILE) { $env:USERPROFILE } else { $HOME }).TrimEnd('\', '/')
  if ($base -and $Path.Length -gt $base.Length -and $Path.StartsWith($base, [StringComparison]::OrdinalIgnoreCase) -and
      ($Path[$base.Length] -eq [char]'\' -or $Path[$base.Length] -eq [char]'/')) {
    '~' + $Path.Substring($base.Length)
  } else {
    $Path
  }
}

# Starts the tower for setup or update when the terminal allows it.
function Start-Tower([string]$Kind) {
  $mode = Get-TowerMode
  if ($mode -eq 'plain') { return }
  $state = [hashtable]::Synchronized(@{})
  $state.kind = $Kind
  $state.cols = Get-TowerColumns
  $state.wrapper_label = Get-TowerHomePath $InstallDir
  if ($Kind -eq 'update') {
    $marker = Read-Marker
    $state.base_label = if ($marker -match '^[0-9]+\|(.+)$') { "installed $($Matches[1])" } elseif ($marker -and $marker -cne 'incomplete') { 'a local build is installed' } else { 'nothing installed yet' }
  }
  $rows = if ($mode -eq 'full') { 8 } elseif ($Kind -eq 'update') { 1 } else { 4 }
  # The renderer's functions (*-Tw*) are defined again in its runspace.
  $functions = foreach ($f in @(Get-ChildItem function: | Where-Object { $_.Name -like '*-Tw*' })) {
    "function $($f.Name) {`n$($f.Definition)`n}"
  }
  $unicode = [Console]::OutputEncoding.WebName -match 'utf'
  $runspace = [runspacefactory]::CreateRunspace()
  $runspace.Open()
  $shell = [PowerShell]::Create()
  $shell.Runspace = $runspace
  [void]$shell.AddScript(($functions -join "`n") + "`nInvoke-TwRender @args")
  [void]$shell.AddArgument($mode).AddArgument($state).AddArgument([bool]$unicode).AddArgument([bool]$env:NO_COLOR)
  # The rows the frames are drawn over, under a hidden cursor.
  [Console]::Error.Write("$([char]27)[?25l" + ("`n" * $rows))
  $script:Tower = @{
    Kind = $Kind; State = $state; Indent = $(if ($mode -eq 'full') { '  ' } else { '' }); Base = 0L
    Runspace = $runspace; Shell = $shell; Async = $shell.BeginInvoke()
    After = [Collections.Generic.List[string]]::new(); Warnings = [Collections.Generic.List[string]]::new()
  }
}

# Records values for the renderer, all at once so it never sees half of them.
function Set-TowerState([hashtable]$Values) {
  if (-not $script:Tower) { return }
  $state = $script:Tower.State
  [Threading.Monitor]::Enter($state.SyncRoot)
  try { foreach ($key in $Values.Keys) { $state[$key] = $Values[$key] } }
  finally { [Threading.Monitor]::Exit($state.SyncRoot) }
}

# Records $Signal (fail or stop, or nothing after ready), waits for the renderer's last frame,
# then puts the terminal back and prints what waited below the tower. Runs in the finally block
# of an interrupted run too, where no cmdlet runs any more and the terminal may be gone.
function Stop-Tower([string]$Signal = '') {
  $tower = $script:Tower
  if (-not $tower) { return }
  $script:Tower = $null
  if ($Signal) { $tower.State[$Signal] = 1 }
  $clock = [Diagnostics.Stopwatch]::StartNew()
  while (-not $tower.Async.IsCompleted -and $clock.ElapsedMilliseconds -lt 5000) { [Threading.Thread]::Sleep(20) }
  try { $tower.Shell.Stop(); $tower.Shell.Dispose(); $tower.Runspace.Dispose() } catch { }
  try {
    [Console]::Error.Write("$([char]27)[?25h")
    # Lines below the tower line up with it.
    foreach ($line in $tower.Warnings) { [Console]::Error.WriteLine("$($tower.Indent)WARNING: $line") }
    foreach ($line in $tower.After) { [Console]::Out.WriteLine("$($tower.Indent)$line") }
  } catch { }
}

# Runs $Body under a tower for $Kind (setup or update), unless one is up already. On a failure
# the part the run stopped at turns red, the lights go out and the error follows; an
# interruption (Ctrl+C) dims the tower where it stood.
function Invoke-WithTower([string]$Kind, [scriptblock]$Body) {
  if ($script:Tower) { & $Body; return }
  Start-Tower $Kind
  if (-not $script:Tower) { & $Body; return }
  $script:TowerStage = ''
  $settled = $false
  try {
    & $Body
    $settled = $true
  } catch {
    $settled = $true
    $message = $_.Exception.Message
    $stage = $script:TowerStage
    $indent = $script:Tower.Indent
    Stop-Tower 'fail'
    [Console]::Error.WriteLine("${indent}Error: $message")
    if ($stage -in 'download', 'verify') {
      [Console]::Error.WriteLine("${indent}The release was not installed. Run 'atc $Kind' again to retry.")
    }
    exit 1
  } finally {
    if (-not $settled -and $script:Tower) {
      $stage = $script:TowerStage
      $indent = $script:Tower.Indent
      Stop-Tower 'stop'
      $note = if ($stage -in 'release', 'download', 'verify') { ' The release was not installed.' } else { '' }
      try { [Console]::Error.WriteLine("${indent}Interrupted.$note") } catch { }
      exit 130
    }
  }
  Stop-Tower
}

# ---- the renderer: runs in its own runspace and draws from the shared state. Its functions are
# defined there again by name (*-Tw*), so they use their arguments and nothing else. ----

function Invoke-TwRender {
  param([string]$Mode, $State, [bool]$Unicode, [bool]$NoColor)
  $R = New-TwRenderer $Mode $State $Unicode $NoColor
  $clock = [Diagnostics.Stopwatch]::StartNew()
  $console = [Console]::Error
  while ($true) {
    $R.Ms = $clock.ElapsedMilliseconds
    $R.Sec = [long][Math]::Floor($R.Ms / 1000)
    Update-TwFrame $R
    $out = Get-TwChanges $R
    if ($out) { $console.Write($out) }
    if ($R.Frozen) { break }
    if (Test-TwFinished $R) {
      # If the wall-clock cap ended the finale early, draw the resting final frame before exiting.
      $finalFrame = if ($null -ne $R.ReadyF) {
        if ($R.Mode -eq 'full') { $R.ReadyF + 20 } else { $R.ReadyF }
      } elseif ($null -ne $R.TF.fail) {
        if ($R.Mode -eq 'full') { $R.TF.fail + 18 } else { $R.TF.fail }
      } else { $R.Frame }
      if ($R.Frame -lt $finalFrame) {
        $R.Frame = $finalFrame
        Update-TwFrame $R
        $out = Get-TwChanges $R
        if ($out) { $console.Write($out) }
      }
      break
    }
    [Threading.Thread]::Sleep(50)
    $R.Frame++
  }
}

# The renderer's own state: the shared state's last copy (TS), the frame each event was first
# seen in (TF), the glyphs (G) and the SGR parameters (S).
function New-TwRenderer {
  param([string]$Mode, $State, [bool]$Unicode, [bool]$NoColor)
  if ($Unicode) {
    $G = @{
      HEAVY = [string][char]0x2501; LIGHT = [string][char]0x2500; VHEAVY = [string][char]0x2503; VLIGHT = [string][char]0x2502
      ROOF_L = [string][char]0x250F; ROOF_R = [string][char]0x2513; ROOF_M = [string][char]0x253B
      ROOF_UL = [string][char]0x250C; ROOF_UR = [string][char]0x2510; ROOF_UM = [string][char]0x2534
      FLOOR_L = [string][char]0x2517; FLOOR_R = [string][char]0x251B; FLOOR_M = [string][char]0x2533
      FLOOR_UL = [string][char]0x2514; FLOOR_UR = [string][char]0x2518; FLOOR_UM = [string][char]0x252C
      BACK = [string][char]0x2572; FWD = [string][char]0x2571; PANE = [string][char]0x2591; PANE2 = [string][char]0x2592
      SCAN = [string][char]0x2593; FULL = [string][char]0x2588
      DOT = [string][char]0x00B7; LAMP = [string][char]0x2022; LAMP_OFF = [string][char]0x25E6
      DONE = [string][char]0x2713; FAILED = [string][char]0x2717; ACTIVE = [string][char]0x203A; ELLIPSIS = [string][char]0x2026
      SEP = " $([char]0x00B7) "
      FILL = @(' ') + @(0x2581..0x2587 | ForEach-Object { [string][char]$_ })
    }
  } else {
    # The banner's ASCII tower: '=' where it is lit, '-' where it is not.
    $G = @{
      HEAVY = '='; LIGHT = '-'; VHEAVY = '|'; VLIGHT = '|'
      ROOF_L = '+'; ROOF_R = '+'; ROOF_M = '+'; ROOF_UL = '+'; ROOF_UR = '+'; ROOF_UM = '+'
      FLOOR_L = "'"; FLOOR_R = "'"; FLOOR_M = '+'; FLOOR_UL = "'"; FLOOR_UR = "'"; FLOOR_UM = '+'
      BACK = '\'; FWD = '/'; PANE = ':'; PANE2 = '#'; SCAN = '#'; FULL = '#'
      DOT = '.'; LAMP = '*'; LAMP_OFF = '.'; DONE = '+'; FAILED = 'x'; ACTIVE = '>'; ELLIPSIS = '...'
      SEP = ' - '
      FILL = @(' ', '.', '.', '.', ':', ':', ':', ':')
    }
  }
  # SGR parameters, as Banner.scala colours the tower. NO_COLOR keeps bold and dim.
  if (-not $NoColor) {
    $S = @{ CB = '1;36'; C = '36'; CD = '2;36'; Y = '33'; YB = '1;33'; YD = '2;33'; R = '31'; RB = '1;31'; RD = '2;31'; G = '32' }
  } else {
    $S = @{ CB = '1'; C = ''; CD = '2'; Y = ''; YB = '1'; YD = '2'; R = ''; RB = '1'; RD = '2'; G = '' }
  }
  $S.D = '2'
  $S.B = '1'
  $h = $G.HEAVY
  $l = $G.LIGHT
  $G.ROOF_LIT = $G.ROOF_L + $h * 4 + $G.ROOF_M + $h * 4 + $G.ROOF_R
  $G.ROOF_UN = $G.ROOF_UL + $l * 4 + $G.ROOF_UM + $l * 4 + $G.ROOF_UR
  $G.FLOOR_LIT = $G.FLOOR_L + $h * 2 + $G.FLOOR_M + $h + $G.FLOOR_M + $h * 2 + $G.FLOOR_R
  $G.FLOOR_UN = $G.FLOOR_UL + $l * 2 + $G.FLOOR_UM + $l + $G.FLOOR_UM + $l * 2 + $G.FLOOR_UR
  $G.BASE_SIDE_LIT = $h * 4
  $G.BASE_SIDE_UN = $l * 4
  $G.BASE_MID_LIT = $G.ROOF_M + $h + $G.ROOF_M
  $G.BASE_MID_UN = $G.ROOF_UM + $l + $G.ROOF_UM
  $G.CAB_G = @($G.BACK, ' ', $G.PANE, $G.VHEAVY, $G.PANE, $G.PANE2, $G.PANE, $G.VHEAVY, $G.PANE, ' ', $G.FWD)
  $G.CAB_S = @($S.CB, '', $S.Y, $S.CB, $S.Y, $S.YB, $S.Y, $S.CB, $S.Y, '', $S.CB)
  $G.CAB_U = @($G.BACK, ' ', ' ', $G.VLIGHT, ' ', ' ', ' ', $G.VLIGHT, ' ', ' ', $G.FWD)
  @{
    Mode = $Mode; State = $State; TS = @{}; TF = @{}; G = $G; S = $S; Esc = [string][char]27
    Frame = 0; Sec = 0L; Ms = 0L; EndMs = $null; Tick = 0L; TickBytes = 0L; Ticks = 0; Rate = $null
    Prev = @(); Rows = $null; Frozen = $false; FailStage = ''; FailE = 0
  }
}

# Draws frame $R.Frame into $R.Rows from the shared state.
function Update-TwFrame {
  param($R)
  $R.TS = $R.State.Clone()
  if ($R.TS.stop) { $R.Frozen = $true }
  Update-TwEvents $R
  Update-TwMeasure $R
  Update-TwStages $R
  $R.Rows = [Collections.Generic.List[string]]::new()
  if ($R.Mode -eq 'full') { Add-TwFull $R } else { Add-TwNarrow $R }
}

# The frame each event was first seen in, which the animations count from.
function Update-TwEvents {
  param($R)
  foreach ($key in 'java', 'wrapper', 'path', 'tag', 'dl_done', 'have', 'verify', 'verify_done', 'ready', 'fail') {
    if ($R.TS[$key]) {
      if ($null -eq $R.TF[$key]) { $R.TF[$key] = $R.Frame }
    } else {
      $R.TF[$key] = $null
    }
  }
  if ($R.TS.ready -or $R.TS.fail) {
    if ($null -eq $R.EndMs) { $R.EndMs = $R.Ms }
  } else {
    $R.EndMs = $null
  }
}

function Update-TwMeasure {
  param($R)
  $TS = $R.TS
  $TF = $R.TF
  $frame = $R.Frame
  $bytes = [long]$TS.bytes
  $total = [long]$TS.total
  $R.Bytes = $bytes
  # The rate is the bytes between whole seconds; the first, partial second is not shown.
  if ($R.Sec -ne $R.Tick) {
    if ($TS.tag -and -not $TS.dl_done) {
      $R.Ticks++
      if ($R.Ticks -ge 2) { $R.Rate = [long][Math]::Floor(($bytes - $R.TickBytes) / ($R.Sec - $R.Tick)) }
    }
    $R.Tick = $R.Sec
    $R.TickBytes = $bytes
  }
  # The light in the shaft, in eighths of a row over its three rows: 0 to 24. A release
  # already downloaded fills it in five frames.
  if ($null -ne $TF.have) { $fill = [long][Math]::Floor(($frame - $TF.have) * 24 / 5) }
  elseif ($TS.dl_done) { $fill = 24 }
  elseif ($total -gt 0) { $fill = [long][Math]::Floor($bytes * 24 / $total) }
  else { $fill = 0 }
  if ($fill -gt 24) { $fill = 24 }
  $R.E = $fill
  foreach ($k in 0, 1, 2) {
    if ($fill -ge 8 * ($k + 1)) {
      if ($null -eq $TF["row$k"]) { $TF["row$k"] = $frame }
    } else {
      $TF["row$k"] = $null
    }
  }
  $R.ShaftF = if ($null -ne $TF.have) { $TF.have + 5 } else { $TF.dl_done }
  # The parts light in order, bottom up, however fast the steps behind them were: the roof
  # once the cab floor is on, the beacon once the roof is.
  $R.VDoneF = $TF.verify_done
  if ($null -ne $R.VDoneF -and $null -ne $R.ShaftF -and $R.VDoneF -lt $R.ShaftF + 6) { $R.VDoneF = $R.ShaftF + 6 }
  $R.ReadyF = $TF.ready
  if ($null -ne $R.ReadyF -and $null -ne $R.VDoneF -and $R.ReadyF -lt $R.VDoneF + 2) { $R.ReadyF = $R.VDoneF + 2 }
}

function Update-TwStages {
  param($R)
  $TS = $R.TS
  $frame = $R.Frame
  $R.BaseDone = $TS.kind -eq 'update' -or [bool]$TS.path
  $R.ShaftDone = $null -ne $R.ShaftF -and $frame -ge $R.ShaftF
  $R.CabDone = $null -ne $R.VDoneF -and $frame -ge $R.VDoneF
  $R.Ready = $null -ne $R.ReadyF -and $frame -ge $R.ReadyF
  $R.Cur = if (-not $R.BaseDone) { 'base' } elseif (-not $R.ShaftDone) { 'shaft' } elseif (-not $R.CabDone) { 'cab' } elseif (-not $R.Ready) { 'beacon' } else { '' }
  if ($null -ne $R.TF.fail -and -not $R.FailStage) {
    $R.FailStage = if ($R.Cur) { $R.Cur } else { 'beacon' }
    $R.FailE = $R.E
  }
  # The base's first check still to pass.
  $R.BaseNext = ''
  if ($TS.kind -ne 'update') {
    if (-not $TS.java) { $R.BaseNext = 'java' }
    elseif (-not $TS.wrapper) { $R.BaseNext = 'wrapper' }
    elseif (-not $TS.path) { $R.BaseNext = 'path' }
  }
}

# Wall-clock cap keeps fast cached runs snappy (at most ~0.45s cached / ~0.65s otherwise)
# instead of stalling for 1.0-1.65s after work has already finished.
function Test-TwFinished {
  param($R)
  $finaleCapMs = if ($R.TS.have) { 450L } else { 650L }
  $timedOut = $null -ne $R.EndMs -and ($R.Ms - $R.EndMs) -ge $finaleCapMs
  if ($R.Mode -eq 'full') {
    ($null -ne $R.ReadyF -and ($R.Frame -ge $R.ReadyF + 20 -or $timedOut)) -or
      ($null -ne $R.TF.fail -and ($R.Frame -ge $R.TF.fail + 18 -or $timedOut))
  } else {
    $R.Ready -or $null -ne $R.TF.fail -or ($null -ne $R.ReadyF -and $timedOut)
  }
}

# ---- drawing: a row is built in $R.Line, one styled run at a time ----

function Start-TwRow {
  param($R)
  $R.Line = ''
  $R.Sgr = ''
}

function Complete-TwRow {
  param($R)
  if ($R.Sgr) { $R.Line += "$($R.Esc)[0m" }
  $R.Rows.Add($R.Line)
}

function Add-TwRun {
  param($R, [string]$Style, [string]$Text)
  if ($R.Frozen -and $Style) { $Style = $R.S.D }
  if ($Style -cne $R.Sgr) {
    $R.Line += $(if ($Style) { "$($R.Esc)[0;${Style}m" } else { "$($R.Esc)[0m" })
    $R.Sgr = $Style
  }
  $R.Line += $Text
}

function Add-TwSpace {
  param($R, [int]$Count)
  Add-TwRun $R '' (' ' * $Count)
}

# A lamp warming up, from the frame it was switched on ($From, plus $Delay): half, off,
# bright, half, on.
function Get-TwIgnite {
  param($R, $From, [int]$Delay)
  if ($null -eq $From) { return 'unlit' }
  $since = $R.Frame - $From - $Delay
  if ($since -lt 0) { 'unlit' } elseif ($since -eq 0 -or $since -eq 3) { 'half' } elseif ($since -eq 1) { 'unlit' } elseif ($since -eq 2) { 'bright' } else { 'lit' }
}

# A part switched on at frame $From (+ $Delay) on row $Row: after a failure, what was lit goes
# out from the top row down, and nothing lights any more.
function Get-TwPart {
  param($R, $From, [int]$Delay, [int]$Row)
  $st = Get-TwIgnite $R $From $Delay
  $failed = $R.TF.fail
  if ($null -eq $failed) { return $st }
  if ($null -eq $From -or $From + $Delay -ge $failed) { return 'unlit' }
  $out = $failed + 9 + $Row
  if ($R.Frame -gt $out) { 'unlit' } elseif ($R.Frame -eq $out) { 'half' } else { $st }
}

# $Style made bright ($Lead 1) or half ($Lead 2).
function Get-TwRestyle {
  param([string]$Style, [string]$Lead)
  if ($Style.StartsWith('2;')) { $Style = $Style.Substring(2) }
  if ($Style.StartsWith('1;')) { $Style = $Style.Substring(2) }
  if ($Style -eq '1' -or $Style -eq '2') { $Style = '' }
  if ($Style) { "$Lead;$Style" } else { $Lead }
}

function Add-TwCell {
  param($R, [string]$State, [string]$Style, [string]$Lit, [string]$Unlit)
  switch ($State) {
    'lit' { Add-TwRun $R $Style $Lit }
    'bright' { Add-TwRun $R (Get-TwRestyle $Style '1') $Lit }
    'half' { Add-TwRun $R (Get-TwRestyle $Style '2') $Lit }
    'red' { Add-TwRun $R $R.S.R $Lit }
    'redb' { Add-TwRun $R $R.S.RB $Lit }
    'blank' { Add-TwRun $R '' ' ' }
    default { Add-TwRun $R $R.S.D $Unlit }
  }
}

# Text runs (style, text, ...) clipped to the $R.Room columns left on the row.
function Add-TwText {
  param($R, [object[]]$Runs)
  $room = $R.Room
  for ($i = 0; $i + 1 -lt $Runs.Count; $i += 2) {
    $text = [string]$Runs[$i + 1]
    if ($text.Length -gt $room) { $text = $text.Substring(0, [Math]::Max($room, 0)) }
    if ($text) { Add-TwRun $R $Runs[$i] $text }
    $room -= $text.Length
  }
}

# The leader dots from a part to its label; on the active one a brighter dot runs toward the
# label, whatever the download does. Index $Ripple is drawn as ')' (a beacon ripple).
function Add-TwLeader {
  param($R, [int]$Count, [string]$Status, [int]$Ripple = -1, [string]$RippleStyle = '')
  $head = if ($Status -eq 'active') { $R.Frame % ($Count + 2) } else { -1 }
  for ($i = 0; $i -lt $Count; $i++) {
    if ($i -eq $Ripple) { Add-TwRun $R $RippleStyle ')' }
    elseif ($i -eq $head) { Add-TwRun $R $R.S.C $R.G.LAMP }
    elseif ($Status -eq 'fail') { Add-TwRun $R $R.S.RD $R.G.DOT }
    else { Add-TwRun $R $R.S.D $R.G.DOT }
  }
}

# The column before a label.
function Add-TwMark {
  param($R, [string]$Status)
  Add-TwRun $R '' ' '
  Add-TwNarrowMark $R $Status
}

function Add-TwNarrowMark {
  param($R, [string]$Status)
  switch ($Status) {
    'active' { Add-TwRun $R $R.S.CB $R.G.ACTIVE }
    'done' { Add-TwRun $R $R.S.G $R.G.DONE }
    'fail' { Add-TwRun $R $R.S.RB $R.G.FAILED }
    default { Add-TwRun $R '' ' ' }
  }
  Add-TwRun $R '' ' '
}

function Get-TwStatus {
  param($R, [string]$Stage, $Done)
  if ($R.FailStage -eq $Stage) { 'fail' }
  elseif ($Done) { 'done' }
  elseif ($R.Cur -eq $Stage -and $null -eq $R.TF.fail) { 'active' }
  else { 'pending' }
}

# The style of a label.
function Get-TwTone {
  param($R, [string]$Status)
  switch ($Status) {
    'active' { $R.S.B }
    'fail' { $R.S.R }
    'pending' { $R.S.D }
    default { '' }
  }
}

# Megabytes with one decimal.
function Format-TwMb {
  param([long]$Bytes)
  $tenths = [long][Math]::Floor(($Bytes + 50000) / 100000)
  '{0}.{1}' -f [long][Math]::Floor($tenths / 10), ($tenths % 10)
}

function Get-TwName {
  param($TS)
  if ($TS.tag) { "atc $($TS.tag)" } else { 'atc' }
}

function Get-TwReadyLabel {
  param($TS)
  if ($TS.have) { "$(Get-TwName $TS) is already up to date" } else { "$(Get-TwName $TS) is ready" }
}

# Java's label: its version, or that none fit was found.
function Get-TwJavaLabel {
  param($TS)
  if ([string]$TS.java -match '^[0-9]+$') { "Java $($TS.java)" } elseif ($TS.java -eq 'none') { 'no Java' } else { 'Java' }
}

function Add-TwFull {
  param($R)
  $TS = $R.TS
  $TF = $R.TF
  $S = $R.S
  $G = $R.G
  $frame = $R.Frame
  $R.Room = $(if ($TS.cols) { [int]$TS.cols } else { 80 }) - 19

  # Row 0, the beacon: on when the release is installed, then two radio ripples.
  $rl = -1
  $rr = -1
  $rs = ''
  if ($R.Ready -and $null -eq $TF.fail) {
    $since = $frame - $R.ReadyF
    foreach ($start in 6, 12) {
      $k = $since - $start
      if ($k -ge 0 -and $k -le 5) {
        $k = [int][Math]::Floor($k / 2)
        $rl = 2 - $k
        $rr = 8 + $k
        $rs = if ($k -lt 2) { $S.R } else { $S.RD }
      }
    }
  }
  Start-TwRow $R
  Add-TwSpace $R 2
  foreach ($i in 0, 1, 2) { if ($i -eq $rl) { Add-TwRun $R $rs '(' } else { Add-TwRun $R '' ' ' } }
  Add-TwCell $R (Get-TwPart $R $R.ReadyF 2 0) $S.RD $G.DOT $G.DOT
  Add-TwRun $R '' ' '
  Add-TwCell $R (Get-TwPart $R $R.ReadyF 0 0) $S.RB $G.LAMP $G.LAMP_OFF
  Add-TwRun $R '' ' '
  Add-TwCell $R (Get-TwPart $R $R.ReadyF 2 0) $S.RD $G.DOT $G.DOT
  if ($rr -eq 8) { Add-TwRun $R $rs ')' } else { Add-TwRun $R '' ' ' }
  $status = Get-TwStatus $R 'beacon' $R.Ready
  Add-TwLeader $R 4 $status ($rr - 9) $rs
  Add-TwMark $R $status
  if ($status -eq 'done') { Add-TwText $R @($S.CB, (Get-TwReadyLabel $TS)) }
  elseif ($status -eq 'fail') { Add-TwText $R @($S.R, $(if ($TS.fail_label) { $TS.fail_label } else { 'ready' })) }
  else { Add-TwText $R @($S.D, 'ready') }
  Complete-TwRow $R

  # Row 1, the roof: on when the checksums pass.
  Start-TwRow $R
  Add-TwSpace $R 2
  Add-TwCell $R (Get-TwPart $R $R.VDoneF 0 1) $S.CB $G.ROOF_LIT $G.ROOF_UN
  Complete-TwRow $R

  # Row 2, the cab: a scan sweeps its windows while the checksums are computed.
  $scan = -1
  if ($R.FailStage -eq 'cab') { $mode = 'fail' }
  elseif ($R.CabDone) { $mode = 'done' }
  elseif ($null -ne $TF.verify -and $R.ShaftDone) {
    $start = $TF.verify
    if ($R.ShaftF -gt $start) { $start = $R.ShaftF }
    $scan = ($frame - $start) % 13
    $mode = 'scan'
  } else { $mode = 'off' }
  Start-TwRow $R
  Add-TwSpace $R 2
  for ($i = 0; $i -le 10; $i++) {
    if ($mode -eq 'fail') {
      if ($i -eq 0 -or $i -eq 10) { $st = 'unlit' }
      elseif ($i -eq 1 -or $i -eq 9) { $st = 'blank' }
      else {
        $since = $frame - $TF.fail
        $st = if ($since -lt 16 -and [Math]::Floor($since / 2) % 2 -eq 0) { 'redb' } else { 'red' }
      }
    } elseif ($mode -eq 'done') {
      $st = Get-TwPart $R $R.VDoneF -4 2
    } elseif ($mode -eq 'scan') {
      if ($i -lt $scan) { $st = 'lit' }
      elseif ($i -eq $scan) {
        if ($i -in 0, 3, 7, 10) { Add-TwRun $R $S.YB $G.CAB_G[$i] } else { Add-TwRun $R $S.YB $G.SCAN }
        continue
      } else { $st = 'unlit' }
    } else {
      $st = 'unlit'
    }
    Add-TwCell $R $st $G.CAB_S[$i] $G.CAB_G[$i] $G.CAB_U[$i]
  }
  Add-TwRun $R '' ' '
  $status = Get-TwStatus $R 'cab' $R.CabDone
  Add-TwLeader $R 1 $status
  Add-TwMark $R $status
  if ($status -eq 'done') { Add-TwText $R @('', 'checksums verified') }
  elseif ($status -eq 'fail') { Add-TwText $R @($S.R, $(if ($TS.fail_label) { $TS.fail_label } else { 'verify checksums' })) }
  else { Add-TwText $R @((Get-TwTone $R $status), 'verify checksums') }
  Complete-TwRow $R

  # Row 3, the cab floor: on once the light has risen out of the shaft.
  Start-TwRow $R
  Add-TwSpace $R 3
  Add-TwCell $R (Get-TwPart $R $R.ShaftF 6 3) $S.C $G.FLOOR_LIT $G.FLOOR_UN
  Complete-TwRow $R

  # Rows 4 to 6, the shaft: the light rises with the bytes (bottom row k = 0), each pair of
  # walls lights as the light fills its row, and at the end the light rises into the cab.
  foreach ($row in 4, 5, 6) {
    $k = 6 - $row
    Start-TwRow $R
    Add-TwSpace $R 6
    if ($R.FailStage -eq 'shaft' -and $R.FailE -gt 8 * $k -and $R.FailE -lt 8 * ($k + 1)) { $wall = 'red' }
    else { $wall = Get-TwPart $R $TF["row$k"] 0 $row }
    $wallStyle = if ($row -eq 6) { $S.CD } else { $S.C }
    Add-TwCell $R $wall $wallStyle $G.VHEAVY $G.VLIGHT
    # inside
    if ($R.FailStage -eq 'shaft') {
      $since = [Math]::Max($frame - $TF.fail - 2, 0)
      $fill = [int][Math]::Min([Math]::Max($R.FailE - 2 * $since - 8 * $k, 0), 8)
      if ($fill -eq 8) { Add-TwRun $R $S.RD $G.FULL } elseif ($fill -gt 0) { Add-TwRun $R $S.RD $G.FILL[$fill] } else { Add-TwRun $R '' ' ' }
    } elseif ($null -ne $R.ShaftF -and $frame -ge $R.ShaftF) {
      $settle = $R.ShaftF + 2 * $k
      if ($frame -lt $settle) { Add-TwRun $R $S.YD $G.FULL }
      elseif ($row -eq 5) { Add-TwCell $R (Get-TwPart $R $settle 0 5) $S.YD $G.PANE ' ' }
      else { Add-TwRun $R '' ' ' }
    } else {
      $fill = [int][Math]::Min([Math]::Max($R.E - 8 * $k, 0), 8)
      if ($fill -eq 8) { Add-TwRun $R $S.YD $G.FULL } elseif ($fill -gt 0) { Add-TwRun $R $S.YD $G.FILL[$fill] } else { Add-TwRun $R '' ' ' }
    }
    Add-TwCell $R $wall $wallStyle $G.VHEAVY $G.VLIGHT
    if ($row -eq 5) {
      Add-TwRun $R '' ' '
      $status = Get-TwStatus $R 'shaft' $R.ShaftDone
      Add-TwLeader $R 5 $status
      Add-TwMark $R $status
      $verb = if ($TS.have) { 'have ' } else { 'download ' }
      $name = Get-TwName $TS
      if ($status -eq 'active') { Add-TwText $R @('', $verb, $S.B, $name) }
      elseif ($status -eq 'fail') { Add-TwText $R @($S.R, $(if ($TS.fail_label) { $TS.fail_label } else { "$verb$name" })) }
      else { Add-TwText $R @((Get-TwTone $R $status), "$verb$name") }
    } elseif ($row -eq 6) {
      $sub = ''
      $subStyle = $S.D
      $total = [long]$TS.total
      if ($R.FailStage -eq 'shaft') {
        if ($R.Bytes -gt 0) {
          $sub = "stopped at $(Format-TwMb $R.Bytes) MB"
          if ($total -gt 0) { $sub = "stopped at $(Format-TwMb $R.Bytes) / $(Format-TwMb $total) MB" }
        }
        $subStyle = $S.RD
      } elseif ($R.ShaftDone) {
        if ($TS.have) { $sub = 'already downloaded' }
        else { $sub = "$(Format-TwMb $(if ($total -gt 0) { $total } else { $R.Bytes })) MB" }
      } elseif ($R.Cur -eq 'shaft' -and $null -eq $TF.fail) {
        if ($TS.have) { $sub = 'already downloaded' }
        elseif (-not $TS.tag) { $sub = "finding the latest release$($G.ELLIPSIS)" }
        else {
          $sub = Format-TwMb $R.Bytes
          if ($total -gt 0) { $sub += " / $(Format-TwMb $total)" }
          $sub += ' MB'
          if ($null -ne $R.Rate) { $sub += "$($G.SEP)$(Format-TwMb $R.Rate) MB/s" }
        }
      }
      if ($sub) {
        Add-TwSpace $R 9
        Add-TwText $R @($subStyle, $sub)
      }
    }
    Complete-TwRow $R
  }

  # Row 7, the base: setup's three checks, one segment each, or the release update replaces.
  Start-TwRow $R
  Add-TwSpace $R 2
  if ($TS.kind -eq 'update') {
    $st = Get-TwPart $R 0 0 7
    Add-TwCell $R $st $S.D $G.BASE_SIDE_LIT $G.BASE_SIDE_UN
    Add-TwCell $R $st $S.CD $G.BASE_MID_LIT $G.BASE_MID_UN
    Add-TwCell $R $st $S.D $G.BASE_SIDE_LIT $G.BASE_SIDE_UN
  } else {
    foreach ($key in 'java', 'wrapper', 'path') {
      # Setup goes on without a fit Java, whose segment stays red.
      if (($R.FailStage -eq 'base' -and $R.BaseNext -eq $key) -or ($key -eq 'java' -and $TS.java_bad)) { $st = 'red' }
      else { $st = Get-TwPart $R $TF[$key] 0 7 }
      if ($key -eq 'wrapper') { Add-TwCell $R $st $S.CD $G.BASE_MID_LIT $G.BASE_MID_UN }
      else { Add-TwCell $R $st $S.D $G.BASE_SIDE_LIT $G.BASE_SIDE_UN }
    }
  }
  Add-TwRun $R '' ' '
  $status = Get-TwStatus $R 'base' $R.BaseDone
  Add-TwLeader $R 1 $status
  Add-TwMark $R $status
  if ($TS.kind -eq 'update') {
    Add-TwText $R @('', $TS.base_label)
  } else {
    $java = Get-TwBaseItem $R 'java' (Get-TwJavaLabel $TS)
    $wrapper = Get-TwBaseItem $R 'wrapper' $TS.wrapper_label
    $path = Get-TwBaseItem $R 'path' 'PATH'
    Add-TwText $R @($java[0], $java[1], $S.D, $G.SEP, $wrapper[0], $wrapper[1], $S.D, $G.SEP, $path[0], $path[1])
  }
  Complete-TwRow $R
}

# The style and label of one of setup's checks.
function Get-TwBaseItem {
  param($R, [string]$Key, [string]$Label)
  if ($Key -eq 'java' -and $R.TS.java_bad) { $tone = $R.S.R }
  elseif ($R.TS[$Key]) { $tone = '' }
  elseif ($R.BaseNext -eq $Key -and $R.FailStage -eq 'base') { $tone = $R.S.R }
  elseif ($R.BaseNext -eq $Key -and $null -eq $R.TF.fail) { $tone = $R.S.B }
  else { $tone = $R.S.D }
  , @($tone, $Label)
}

# Under 54 columns: setup's checks as lines, then one line for the release, whose download
# shows as the shaft one row tall.
function Add-TwNarrow {
  param($R)
  $TS = $R.TS
  $S = $R.S
  $G = $R.G
  $cols = if ($TS.cols) { [int]$TS.cols } else { 40 }
  $R.Room = $cols - 3
  if ($TS.kind -ne 'update') {
    foreach ($key in 'java', 'wrapper', 'path') {
      if ($key -eq 'java' -and $TS.java_bad) { $status = 'fail' }
      elseif ($TS[$key]) { $status = 'done' }
      elseif ($R.BaseNext -eq $key -and $R.FailStage -eq 'base') { $status = 'fail' }
      elseif ($R.BaseNext -eq $key -and $null -eq $R.TF.fail) { $status = 'active' }
      else { $status = 'pending' }
      $label = if ($key -eq 'java') { Get-TwJavaLabel $TS } elseif ($key -eq 'wrapper') { $TS.wrapper_label } else { 'PATH' }
      Start-TwRow $R
      Add-TwNarrowMark $R $status
      Add-TwText $R @((Get-TwTone $R $status), $label)
      Complete-TwRow $R
    }
  }
  Start-TwRow $R
  $name = Get-TwName $TS
  if ($R.FailStage -and $R.FailStage -ne 'base') {
    Add-TwNarrowMark $R 'fail'
    $fallback = if ($R.FailStage -eq 'shaft') { "download $name" } elseif ($R.FailStage -eq 'cab') { 'verify checksums' } else { "install $name" }
    Add-TwText $R @($S.R, $(if ($TS.fail_label) { $TS.fail_label } else { $fallback }))
  } elseif ($R.Cur -eq 'base') {
    Add-TwNarrowMark $R 'pending'
    Add-TwText $R @($S.D, 'download atc')
  } elseif ($R.Cur -eq 'shaft') {
    if (-not $TS.tag) {
      Add-TwNarrowMark $R 'active'
      Add-TwText $R @('', "finding the latest release$($G.ELLIPSIS)")
    } else {
      $fill = [int][Math]::Floor($R.E / 3)
      Add-TwRun $R $S.C $G.VHEAVY
      if ($fill -ge 8) { Add-TwRun $R $S.YD $G.FULL } else { Add-TwRun $R $S.YD $G.FILL[$fill] }
      Add-TwRun $R $S.C $G.VHEAVY
      Add-TwRun $R '' ' '
      $amount = Format-TwMb $R.Bytes
      if ([long]$TS.total -gt 0) { $amount += "/$(Format-TwMb $TS.total)" }
      $R.Room = $cols - 5
      Add-TwText $R @($S.B, $name, '', ' ', $S.D, "$amount MB")
    }
  } elseif ($R.Cur -eq 'cab') {
    Add-TwNarrowMark $R 'active'
    Add-TwText $R @('', "verifying checksums$($G.ELLIPSIS)")
  } else {
    Add-TwNarrowMark $R 'done'
    Add-TwText $R @($S.CB, (Get-TwReadyLabel $TS))
  }
  Complete-TwRow $R
}

# The rows that changed since the last frame, rewritten from the top of the block.
function Get-TwChanges {
  param($R)
  $n = $R.Rows.Count
  $out = ''
  $changed = $false
  for ($i = 0; $i -lt $n; $i++) {
    if ($i -ge $R.Prev.Count -or $R.Rows[$i] -cne $R.Prev[$i]) {
      $out += "`r$($R.Esc)[2K" + $R.Rows[$i]
      $changed = $true
    }
    $out += "`n"
  }
  if (-not $changed) { return '' }
  $R.Prev = $R.Rows.ToArray()
  "$($R.Esc)[${n}A" + $out
}

# ---------------------------------------------------------------------------
# The installed release
# ---------------------------------------------------------------------------

function Get-FileSha256([string]$Path) {
  (Get-FileHash -LiteralPath $Path -Algorithm SHA256).Hash.ToLowerInvariant()
}

function Read-Marker {
  if (Test-Path -LiteralPath $ReleaseMarker -PathType Leaf) { [IO.File]::ReadAllText($ReleaseMarker).Trim() } else { '' }
}

# Replaces release.txt via a sibling temp file so it is never deleted or truncated in place
# and a pre-existing symlink cannot redirect the write.
function Set-ReleaseMarker([string]$Value, [string]$StagingDir = $CacheDir) {
  $staged = Join-Path $StagingDir ('release.txt.' + [guid]::NewGuid().ToString('N') + '.tmp')
  try {
    [IO.File]::WriteAllText($staged, $Value)
    Move-Item -LiteralPath $staged -Destination $ReleaseMarker -Force
  } finally {
    Remove-Item -LiteralPath $staged -Force -ErrorAction SilentlyContinue
  }
}

# Whether a release is installed completely: its marker is written only after all its files.
function Test-Ready {
  $marker = Read-Marker
  if (-not $marker -or $marker -ceq 'incomplete') { return $false }
  foreach ($name in $ReleaseFiles) {
    if (-not (Test-Path -LiteralPath (Join-Path $CacheDir $name) -PathType Leaf)) { return $false }
  }
  $true
}

# Whether the installed files are the given release's and match its digests.
function Test-Installed([string]$Key, $Assets) {
  if ((Read-Marker) -cne $Key) { return $false }
  foreach ($name in $ReleaseFiles) {
    $path = Join-Path $CacheDir $name
    if (-not (Test-Path -LiteralPath $path -PathType Leaf) -or (Get-FileSha256 $path) -ne $Assets[$name].Hash) {
      return $false
    }
  }
  $true
}

# Whether the installed files can be replaced. A running ATC holds its jars open, and Windows
# does not replace an open file.
function Test-Replaceable {
  foreach ($name in $ReleaseFiles) {
    $path = Join-Path $CacheDir $name
    if (Test-Path -LiteralPath $path -PathType Leaf) {
      try { [IO.File]::Open($path, 'Open', 'ReadWrite', 'None').Dispose() } catch { return $false }
    }
  }
  $true
}

# The result of an asynchronous .NET call. Waiting in short slices keeps Ctrl+C working while
# the network is slow, which a blocking read would not.
function Wait-Task($Task) {
  try {
    while (-not $Task.Wait(100)) { }
  } catch {
    $inner = $_.Exception
    while ($inner.InnerException) { $inner = $inner.InnerException }
    throw $inner.Message
  }
  $Task.Result
}

function New-DownloadRequest([Uri]$Uri) {
  [Net.WebRequest]::Create($Uri)
}

# Waits for an HTTP response in short slices (keeping Ctrl+C responsive) and returns redirect
# responses (including 308, which .NET Framework surfaces via WebException when auto-redirect
# is disabled) instead of losing the response headers.
function Wait-HttpResponse($Request) {
  $task = $Request.GetResponseAsync()
  try {
    while (-not $task.Wait(100)) { }
    return $task.Result
  } catch {
    $ex = $_.Exception
    while ($ex) {
      if ($ex -is [Net.WebException] -and $ex.Response -is [Net.HttpWebResponse]) {
        $code = [int]$ex.Response.StatusCode
        if ($code -in 301, 302, 303, 307, 308) { return $ex.Response }
        $ex.Response.Dispose()
      }
      $ex = $ex.InnerException
    }
    $inner = $_.Exception
    while ($inner.InnerException) { $inner = $inner.InnerException }
    throw $inner.Message
  }
}

# Downloads $Url to $Path; while a tower is up, its bytes count toward the download it shows.
# Redirects are followed manually so every hop is verified to use https before connecting.
function Save-Url([string]$Url, [string]$Path) {
  $currentUri = [Uri]$Url
  if ($currentUri.Scheme -ne 'https') { throw "Refusing a non-https URL: $currentUri" }
  $maxRedirects = 10
  for ($hop = 0; $hop -le $maxRedirects; $hop++) {
    $request = New-DownloadRequest $currentUri
    $request.AllowAutoRedirect = $false
    $response = Wait-HttpResponse $request
    $nextUri = $null
    try {
      $status = [int]$response.StatusCode
      if ($status -in 301, 302, 303, 307, 308) {
        if ($hop -ge $maxRedirects) { throw "Too many redirects while downloading $Url" }
        $location = $response.Headers['Location']
        if (-not $location -or -not $location.Trim()) {
          throw "Redirect response ($status) from $currentUri had no Location header."
        }
        $nextUri = [Uri]::new($currentUri, $location.Trim())
        if ($nextUri.Scheme -ne 'https') { throw "Refusing a redirect to a non-https URL: $nextUri" }
      } else {
        if ($status -lt 200 -or $status -ge 300) {
          throw "Unexpected HTTP status $status while downloading $currentUri"
        }
        if ($response.ResponseUri -and $response.ResponseUri.Scheme -ne 'https') {
          throw "Refusing a redirect to a non-https URL: $($response.ResponseUri)"
        }
        $in = $response.GetResponseStream()
        $out = [IO.File]::Create($Path)
        try {
          $buffer = New-Object byte[] 65536
          $count = 0L
          while (($read = Wait-Task $in.ReadAsync($buffer, 0, $buffer.Length)) -gt 0) {
            $out.Write($buffer, 0, $read)
            $count += $read
            if ($script:Tower) { $script:Tower.State.bytes = $script:Tower.Base + $count }
          }
        } finally {
          $out.Dispose()
          $in.Dispose()
        }
        return
      }
    } finally {
      $response.Dispose()
    }
    $currentUri = $nextUri
  }
}

# Installs $release, or the latest release when it is not given, under a tower of its own
# unless setup's is up.
function Install-Release($release) {
  Invoke-WithTower 'update' { Install-ReleaseFiles $release }
}

# Downloads the release's files beside the cache, verifies them against their digests and only
# then moves them into place. The marker goes first and comes back last, so an install that
# stops halfway is downloaded again instead of run.
function Install-ReleaseFiles($release) {
  $script:TowerStage = 'release'
  if (-not $release) { $release = Get-LatestRelease }
  $key = Get-ReleaseKey $release
  $assets = Get-ReleaseAssets $release
  $tag = $release.tag_name
  Set-TowerState @{ tag = $tag; total = (Get-ReleaseSize $assets) }
  if ((Read-Marker) -ceq $key) {
    Set-TowerState @{ have = 1; verify = 1 }
    if (Test-Installed $key $assets) {
      Write-Info "ATC $tag is already up to date in $CacheDir."
      Set-TowerState @{ verify_done = 1; ready = 1 }
      return
    }
    Write-After 'The installed files failed checksum verification; downloading them again.'
    Set-TowerState @{ have = ''; verify = '' }
  }
  if (-not (Test-Replaceable)) { throw "ATC is running from $CacheDir. Close its sessions and run 'atc update'." }
  New-Item -ItemType Directory -Force -Path $CacheDir | Out-Null
  $tmp = Join-Path $CacheDir ('download.' + [guid]::NewGuid().ToString('N'))
  New-Item -ItemType Directory -Path $tmp | Out-Null
  try {
    Write-Info "Downloading ATC $tag to $CacheDir"
    $script:TowerStage = 'download'
    $downloaded = 0L
    foreach ($name in $ReleaseFiles) {
      $size = $assets[$name].Size
      Write-Info ("- $name" + $(if ($size -gt 0) { " ($(Format-TwMb $size) MB)" } else { '' }))
      if ($script:Tower) { $script:Tower.Base = $downloaded }
      $file = Join-Path $tmp $name
      try { Save-Url $assets[$name].Url $file } catch { throw "Failed to download $name from $($assets[$name].Url): $($_.Exception.Message)" }
      $downloaded += (Get-Item -LiteralPath $file).Length
      Set-TowerState @{ bytes = $downloaded }
    }
    Set-TowerState @{ dl_done = 1 }
    $script:TowerStage = 'verify'
    Set-TowerState @{ verify = 1 }
    foreach ($name in $ReleaseFiles) {
      $actual = Get-FileSha256 (Join-Path $tmp $name)
      if ($actual -ne $assets[$name].Hash) {
        Set-TowerState @{ fail_label = "$name checksum mismatch" }
        throw "Checksum mismatch for ${name}: expected $($assets[$name].Hash), got $actual"
      }
    }
    Set-TowerState @{ verify_done = 1; fail_label = "could not install atc $tag" }
    Write-Info 'Verified the SHA-256 digests.'
    Set-ReleaseMarker "incomplete`n" $tmp
    foreach ($name in $ReleaseFiles) {
      Move-Item -LiteralPath (Join-Path $tmp $name) -Destination (Join-Path $CacheDir $name) -Force
    }
    Set-ReleaseMarker "$key`n" $tmp
  } finally {
    Remove-Item -LiteralPath $tmp -Recurse -Force -ErrorAction SilentlyContinue
  }
  Write-Info "ATC $tag is ready."
  Set-TowerState @{ ready = 1 }
}

# ---------------------------------------------------------------------------
# Interactive startup update check
# ---------------------------------------------------------------------------

function ConvertTo-ReleaseVersion([string]$Tag) {
  if ($Tag -match '^v?([0-9]{1,9}\.[0-9]{1,9}\.[0-9]{1,9})$') { [version]$Matches[1] }
}

# Compares stable MAJOR.MINOR.PATCH tags numerically, never offering a downgrade.
function Test-NewerRelease([string]$Candidate, [string]$Installed) {
  $new = ConvertTo-ReleaseVersion $Candidate
  $old = ConvertTo-ReleaseVersion $Installed
  [bool]($new -and $old -and $new -gt $old)
}

function Test-Terminal {
  -not [Console]::IsInputRedirected -and -not [Console]::IsErrorRedirected
}

# Whether a start may ask about updates: a terminal and an interactive ATC. The options whose
# value is skipped mirror `FlagsWithValues` in shared/src/atc/CommandLine.scala.
function Test-StartupCheck([string[]]$Arguments) {
  if ($env:ATC_CHECK_UPDATES -eq '0' -or -not (Test-Terminal)) { return $false }
  for ($i = 0; $i -lt $Arguments.Count; $i++) {
    $arg = $Arguments[$i]
    if ($arg -cin '-p', '--prompt', '--ide', '--server', '-h', '--help', '-v', '--version', '--init', '--init-global' -or $arg.StartsWith('--prompt=')) { return $false }
    if ($arg -cin '-c', '--config', '-C', '--cwd', '-m', '--model', '-i', '--image', '--mode', '--output', '--client') {
      if ($i + 1 -ge $Arguments.Count) { return $false }
      $i++
    }
  }
  $true
}

# Offers a newer release. A failed lookup, a release still uploading its files, another ATC
# session holding the files, or a declined offer starts the installed one; a failed upgrade
# stops the start.
function Invoke-StartupUpdate {
  if ((Read-Marker) -match '^[0-9]+\|(.+)$') { $current = $Matches[1] } else { return }
  if (-not (Test-Replaceable)) { return }
  try {
    $release = Get-LatestRelease 5
    Get-ReleaseAssets $release | Out-Null
  } catch {
    return
  }
  if (-not (Test-NewerRelease $release.tag_name $current)) { return }
  $answer = Read-Host "ATC $($release.tag_name) is available (installed: $current). Upgrade now? [y/N]"
  if ($answer -match '^\s*(y|yes)\s*$') { Install-Release $release } else { Write-Host "Continuing with ATC $current." }
}

# ---------------------------------------------------------------------------
# The wrapper and the user PATH
# ---------------------------------------------------------------------------

function Install-Self {
  New-Item -ItemType Directory -Force -Path $InstallDir | Out-Null
  $target = Join-Path $InstallDir 'atc.ps1'
  # Written anew rather than copied, so a browser's mark of the web does not follow it and make
  # a RemoteSigned policy refuse it.
  if ($PSCommandPath -ne $target) { [IO.File]::WriteAllBytes($target, [IO.File]::ReadAllBytes($PSCommandPath)) }
  # Command Prompt runs atc.cmd, which starts this wrapper whatever the execution policy.
  $shim = "@echo off`r`nsetlocal DisableDelayedExpansion`r`n" +
    "`"%SystemRoot%\System32\WindowsPowerShell\v1.0\powershell.exe`" -NoProfile -ExecutionPolicy Bypass -File `"%~dp0atc.ps1`" %*`r`n" +
    "exit /b %errorlevel%`r`n"
  [IO.File]::WriteAllText((Join-Path $InstallDir 'atc.cmd'), $shim)
  Write-Info "Installed atc.ps1 and atc.cmd to $InstallDir"
}

function Test-SamePath([string]$Entry, [string]$Dir) {
  [Environment]::ExpandEnvironmentVariables($Entry).TrimEnd('\') -eq $Dir.TrimEnd('\')
}

# $Path with $Dir appended, or $Path itself when an entry already names $Dir.
function Add-PathEntry([string]$Path, [string]$Dir) {
  $entries = @($Path -split ';' | Where-Object { $_ })
  if (@($entries | Where-Object { Test-SamePath $_ $Dir }).Count -gt 0) { return $Path }
  ($entries + $Dir) -join ';'
}

function Remove-PathEntry([string]$Path, [string]$Dir) {
  @($Path -split ';' | Where-Object { $_ -and -not (Test-SamePath $_ $Dir) }) -join ';'
}

# The user PATH is read and written in the registry with its %VARIABLE% references intact,
# which [Environment]::SetEnvironmentVariable would expand and store as a plain string.
function Get-UserPath {
  $key = [Microsoft.Win32.Registry]::CurrentUser.OpenSubKey('Environment')
  if ($null -eq $key) { return '' }
  try { [string]$key.GetValue('Path', '', [Microsoft.Win32.RegistryValueOptions]::DoNotExpandEnvironmentNames) }
  finally { $key.Dispose() }
}

function Set-UserPath([string]$Value) {
  $key = [Microsoft.Win32.Registry]::CurrentUser.CreateSubKey('Environment')
  try { $key.SetValue('Path', $Value, [Microsoft.Win32.RegistryValueKind]::ExpandString) }
  finally { $key.Dispose() }
  # Windows rereads the environment when told it changed, so terminals opened later see the entry.
  if (-not ('AtcSetup.Native' -as [type])) {
    Add-Type -Namespace AtcSetup -Name Native -MemberDefinition @'
[DllImport("user32.dll", CharSet = CharSet.Unicode)]
public static extern IntPtr SendMessageTimeout(IntPtr hWnd, uint msg, UIntPtr wParam, string lParam, uint flags, uint timeout, out UIntPtr result);
'@
  }
  $result = [UIntPtr]::Zero
  # HWND_BROADCAST, WM_SETTINGCHANGE, SMTO_ABORTIFHUNG
  [void][AtcSetup.Native]::SendMessageTimeout([IntPtr]0xffff, 0x1a, [UIntPtr]::Zero, 'Environment', 2, 5000, [ref]$result)
}

function Add-UserPathEntry {
  if (-not $OnWindows) {
    $script:PathState = 'skipped'
    return
  }
  $path = Get-UserPath
  $updated = Add-PathEntry $path $InstallDir
  if ($updated -ceq $path) {
    $script:PathState = 'present'
    Write-Info "$InstallDir is already on your PATH."
  } else {
    Set-UserPath $updated
    $script:PathState = 'added'
    Write-Info "Added $InstallDir to your PATH. Open a new terminal to use 'atc'."
  }
}

function Remove-UserPathEntry {
  if (-not $OnWindows) { return }
  $path = Get-UserPath
  $updated = Remove-PathEntry $path $InstallDir
  if ($updated -cne $path) {
    Set-UserPath $updated
    Write-Host "Removed $InstallDir from your PATH."
  }
}

# The execution policy a new PowerShell session gets, which the -ExecutionPolicy Bypass that
# setup may run under hides. Restricted is the default of Windows PowerShell on a desktop.
function Get-SessionPolicy {
  foreach ($scope in 'MachinePolicy', 'UserPolicy', 'CurrentUser', 'LocalMachine') {
    $policy = [string](Get-ExecutionPolicy -Scope $scope)
    if ($policy -ne 'Undefined') { return $policy }
  }
  'Restricted'
}

# Setup goes on without a fit Java, with a warning; the tower keeps Java's segment red.
function Test-Java {
  try {
    $java = Find-Java
  } catch {
    Write-Warn 'ATC needs Java 21 or newer, and java.exe was not found in JAVA_HOME or on PATH. Install a JDK before running atc.'
    Set-TowerState @{ java = 'none'; java_bad = 1 }
    return
  }
  $major = 0
  try { $major = Get-JavaMajor $java } catch { }
  if ($major -gt 0 -and $major -lt 21) {
    Write-Warn "ATC needs Java 21 or newer, and '$java' reports major version $major. Install a newer JDK before running atc."
    Set-TowerState @{ java = "$major"; java_bad = 1 }
    return
  }
  if ($major -gt 0) { Write-Info "Java $major found." }
  Set-TowerState @{ java = $(if ($major -gt 0) { "$major" } else { 'found' }) }
}

# ---------------------------------------------------------------------------
# Starting ATC
# ---------------------------------------------------------------------------

# The arguments for ATC and, apart from them, the JVM's -Xmx<size> and -Xms<size>. The value of
# an ATC option that takes one (-p 'text', -C dir, ...) is forwarded untouched even when it
# starts with -Xm: those options mirror `FlagsWithValues` in shared/src/atc/CommandLine.scala.
function Split-HeapOptions([string[]]$Arguments) {
  $heap = [Collections.Generic.List[string]]::new()
  $atc = [Collections.Generic.List[string]]::new()
  $expectValue = $false
  foreach ($arg in $Arguments) {
    if ($expectValue) {
      $expectValue = $false
      $atc.Add($arg)
    } elseif ($arg -cin '-c', '--config', '-C', '--cwd', '-m', '--model', '-p', '--prompt', '-i', '--image', '--mode', '--output', '--client') {
      $expectValue = $true
      $atc.Add($arg)
    } elseif ($arg -cmatch '^-Xm[sx]') {
      if ($arg -cnotmatch '^-Xm[sx][0-9]+[kKmMgG]?$') {
        throw "Invalid JVM heap size '$arg': use a number with an optional k, m or g suffix, e.g. -Xmx4g or -Xms512m"
      }
      $heap.Add($arg)
    } else {
      $atc.Add($arg)
    }
  }
  @{ Atc = [string[]]$atc.ToArray(); Heap = [string[]]$heap.ToArray() }
}

# java.exe from JAVA_HOME, else from PATH.
function Find-Java {
  if ($env:JAVA_HOME) {
    $java = Join-Path $env:JAVA_HOME 'bin\java.exe'
    if (Test-Path -LiteralPath $java -PathType Leaf) { return $java }
  }
  $found = @(Get-Command java.exe -CommandType Application -ErrorAction SilentlyContinue)
  if ($found.Count -eq 0) { throw 'Java 21 or newer is required, but java.exe was not found in JAVA_HOME or PATH.' }
  $found[0].Source
}

# The major version that `java -version` reports. It runs as its own process, since Windows
# PowerShell turns a native command's standard error into errors.
function Get-JavaMajor([string]$Java) {
  $probe = New-Object System.Diagnostics.Process
  $probe.StartInfo.FileName = $Java
  $probe.StartInfo.Arguments = '-version'
  $probe.StartInfo.UseShellExecute = $false
  $probe.StartInfo.CreateNoWindow = $true
  $probe.StartInfo.RedirectStandardOutput = $true
  $probe.StartInfo.RedirectStandardError = $true
  try {
    if (-not $probe.Start()) { throw "Could not start '$Java' to check its version." }
    # Read both streams asynchronously so a large stderr burst cannot fill the OS pipe buffer
    # and deadlock while waiting for stdout to close.
    $stdoutTask = $probe.StandardOutput.ReadToEndAsync()
    $stderrTask = $probe.StandardError.ReadToEndAsync()
    $probe.WaitForExit()
    $text = $stdoutTask.GetAwaiter().GetResult() + "`n" + $stderrTask.GetAwaiter().GetResult()
  } finally {
    $probe.Dispose()
  }
  if (-not ($text -match '(?im)^\S+\s+version\s+"(?<major>\d+)(?:\.(?<minor>\d+))?')) {
    throw "Unable to determine the Java version from '$Java'. Java 21 or newer is required."
  }
  $major = [int]$Matches.major
  if ($major -eq 1 -and $Matches.minor) { $major = [int]$Matches.minor }
  $major
}

# The JVM options for Java $Major. Later flags win: the defaults, then ATC_JAVA_OPTS, then $Heap.
# The same defaults are kept in `atc` (DEFAULT_JVM_OPTS / VERSIONED_JVM_OPTS), `atc.ps1`
# (Get-JvmOptions), and `vscode/src/launcher.ts`: update all three together.
function Get-JvmOptions([int]$Major, [string[]]$Heap) {
  $options = @('-Xms256m', '-Xmx2g', '-Xss4m', '-XX:-UsePerfData')
  # Scala's LazyVals still use sun.misc.Unsafe; Java 23+ warns about it on every run (JEP 471).
  if ($Major -ge 23) { $options += '--sun-misc-unsafe-memory-access=allow' }
  # JLine loads a native library; Java 24+ warns about that on every run (JEP 472).
  if ($Major -ge 24) { $options += '--enable-native-access=ALL-UNNAMED' }
  if ($env:ATC_JAVA_OPTS) { $options += @($env:ATC_JAVA_OPTS -split '\s+' | Where-Object { $_ }) }
  [string[]]($options + @($Heap | Where-Object { $_ }))
}

# Runs ATC from the jars in $Dir and leaves its exit code in $LASTEXITCODE; -Xmx and -Xms among
# $Arguments go to Java. Java runs in $Dir and opens the jars by name, and the arguments and
# the launch directory go through private ATC_INTERNAL_* variables (LauncherEnvironment), which
# keep the Unicode and quotes that a Windows command line can lose.
function Start-Atc([string]$Dir, [string[]]$Arguments) {
  $split = Split-HeapOptions $Arguments
  $java = Find-Java
  $major = Get-JavaMajor $java
  if ($major -lt 21) { throw "Java 21 or newer is required; '$java' reports major version $major." }
  $javaArgs = @(Get-JvmOptions $major $split.Heap) + @('-Dfile.encoding=UTF-8', '-jar', 'atc.jar')
  $atcArgs = $split.Atc
  $names = @('ATC_INTERNAL_LAUNCH_CWD', 'ATC_INTERNAL_LIB_CLASSPATH', 'ATC_INTERNAL_ARG_COUNT')
  if ($atcArgs.Count -gt 0) { $names += @(0..($atcArgs.Count - 1) | ForEach-Object { "ATC_INTERNAL_ARG_$_" }) }
  $saved = @{}
  foreach ($name in $names) { $saved[$name] = [Environment]::GetEnvironmentVariable($name, 'Process') }
  $env:ATC_INTERNAL_LAUNCH_CWD = (Get-Location).Path
  $env:ATC_INTERNAL_LIB_CLASSPATH = Join-Path $Dir 'atc-lib.jar'
  $env:ATC_INTERNAL_ARG_COUNT = $atcArgs.Count
  for ($index = 0; $index -lt $atcArgs.Count; $index++) {
    [Environment]::SetEnvironmentVariable("ATC_INTERNAL_ARG_$index", "x$($atcArgs[$index])", 'Process')
  }
  Push-Location -LiteralPath $Dir
  $prevEap = $ErrorActionPreference
  $ErrorActionPreference = 'Continue'
  try {
    & $java @javaArgs
  } finally {
    $ErrorActionPreference = $prevEap
    Pop-Location
    foreach ($name in $names) { [Environment]::SetEnvironmentVariable($name, $saved[$name], 'Process') }
  }
}

# ---------------------------------------------------------------------------
# Commands
# ---------------------------------------------------------------------------

function Invoke-Setup {
  $onPath = @($env:PATH -split [IO.Path]::PathSeparator | Where-Object { $_ -and (Test-SamePath $_ $InstallDir) }).Count -gt 0
  Invoke-WithTower 'setup' {
    $script:TowerStage = 'base'
    Test-Java
    Install-Self
    Set-TowerState @{ wrapper = 1 }
    Add-UserPathEntry
    Set-TowerState @{ path = 1 }
    $script:TowerStage = 'release'
    Install-Release
    # The tower stands for the lines the steps print in a plain run; what is left for the user
    # to do goes below it.
    if ($script:Tower) {
      if ($onPath) { Write-After 'Run atc.' }
      elseif ($script:PathState -eq 'skipped') { Write-After "Put $InstallDir on PATH, then run atc." }
      else { Write-After 'Open a new terminal, then run atc.' }
    }
    if ($OnWindows -and (Get-SessionPolicy) -in 'Restricted', 'AllSigned') {
      Write-After "PowerShell's execution policy does not run local scripts, so in PowerShell run 'atc.cmd', or"
      Write-After "allow local scripts with: Set-ExecutionPolicy -Scope CurrentUser RemoteSigned"
    }
  }
}

# Replaces this script with the latest wrapper on GitHub, after checking that it parses.
function Invoke-SelfUpdate {
  $target = $PSCommandPath
  $staged = "$target.update"
  Write-Host "Checking $ScriptSourceUrl"
  try {
    try { Save-Url $ScriptSourceUrl $staged } catch { throw "Failed to download the latest wrapper from ${ScriptSourceUrl}: $($_.Exception.Message)" }
    $errors = $null
    [void][Management.Automation.Language.Parser]::ParseFile($staged, [ref]$null, [ref]$errors)
    if ($errors) { throw 'The downloaded atc.ps1 is not a valid PowerShell script.' }
    if ((Get-FileSha256 $staged) -eq (Get-FileSha256 $target)) {
      Write-Host "atc is already up to date at $target."
    } else {
      Move-Item -LiteralPath $staged -Destination $target -Force
      Write-Host "Updated $target."
    }
  } finally {
    Remove-Item -LiteralPath $staged -Force -ErrorAction SilentlyContinue
  }
}

function Remove-Files([string]$Dir, [string[]]$Names) {
  foreach ($name in $Names) {
    $path = Join-Path $Dir $name
    if (Test-Path -LiteralPath $path -PathType Leaf) { Remove-Item -LiteralPath $path -Force }
  }
  if ((Test-Path -LiteralPath $Dir -PathType Container) -and -not (Get-ChildItem -LiteralPath $Dir -Force)) {
    Remove-Item -LiteralPath $Dir -Force
  }
}

# Removes only the files the wrapper installs, so a directory shared with other files is kept.
function Invoke-Uninstall {
  Remove-Files $CacheDir ($ReleaseFiles + 'release.txt')
  Remove-UserPathEntry
  Remove-Files $InstallDir @('atc.cmd', 'atc.ps1')
  Write-Host "Removed atc and the downloaded release. $AtcHome\config.json and keys.properties are kept."
}

# Runs the installed release, downloading the latest one first when none is installed.
function Invoke-Run([string[]]$Arguments) {
  if (-not (Test-Ready)) {
    Install-Release
  } elseif (Test-StartupCheck $Arguments) {
    Invoke-StartupUpdate
  }
  Start-Atc $CacheDir $Arguments
  exit $LASTEXITCODE
}

function Invoke-Main([string[]]$Arguments) {
  $command = if ($Arguments.Count -gt 0) { $Arguments[0] } else { '' }
  $rest = [string[]]@($Arguments | Select-Object -Skip 1)
  switch -CaseSensitive ($command) {
    'setup' {
      if ($rest.Count -gt 0) { throw 'setup does not accept additional arguments.' }
      Invoke-Setup
    }
    'update' {
      if ($rest.Count -gt 0) { throw 'update does not accept additional arguments.' }
      Install-Release
    }
    'self' {
      $subcommand = if ($rest.Count -gt 0) { $rest[0] } else { 'help' }
      $subRest = [string[]]@($rest | Select-Object -Skip 1)
      switch -CaseSensitive ($subcommand) {
        'help' { Show-Help }
        '-h' { Show-Help }
        '--help' { Show-Help }
        'update' {
          if ($subRest.Count -gt 0) { throw 'self update does not accept additional arguments.' }
          Invoke-SelfUpdate
        }
        'uninstall' {
          if ($subRest.Count -gt 0) { throw 'self uninstall does not accept additional arguments.' }
          Invoke-Uninstall
        }
        default { throw "Unknown self command: $subcommand (try 'atc help')" }
      }
    }
    'help' { Show-Help }
    '-h' { Show-Help }
    '--help' { Show-Help }
    'run' { Invoke-Run $rest }
    default {
      if ($command -eq '' -or $command.StartsWith('-')) { Invoke-Run $Arguments }
      else { throw "Unknown command: $command (try 'atc help')" }
    }
  }
}

# Dot-sourcing (the tests) defines the functions without running a command.
if ($MyInvocation.InvocationName -ne '.') { Invoke-Main ([string[]]$args) }
