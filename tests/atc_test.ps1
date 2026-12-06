# Tests for the Windows `atc.ps1` wrapper: release metadata, checksum verification, the
# installed release, startup updates, the user PATH entries, starting Java and dispatch. No
# network or Java required, and the registry is not touched.
#
#   powershell -NoProfile -ExecutionPolicy Bypass -File tests\atc_test.ps1
$ErrorActionPreference = 'Stop'
$repoRoot = Split-Path -Parent $PSScriptRoot
$wrapper = Join-Path $repoRoot 'atc.ps1'
$startScript = Join-Path $repoRoot 'start.ps1'
$testTmp = Join-Path ([IO.Path]::GetTempPath()) ('atc-test-' + [guid]::NewGuid().ToString('N'))
New-Item -ItemType Directory -Path $testTmp | Out-Null

# Snapshot the caller's environment so mutated variables never leak out of this test run.
$envComparer = if ([Environment]::OSVersion.Platform -eq 'Win32NT') { [StringComparer]::OrdinalIgnoreCase } else { [StringComparer]::Ordinal }
$savedEnv = [Collections.Generic.Dictionary[string, string]]::new($envComparer)
foreach ($entry in [Environment]::GetEnvironmentVariables('Process').GetEnumerator()) {
  $savedEnv[[string]$entry.Key] = [string]$entry.Value
}

$script:passed = 0
$script:failed = 0

function Check([string]$Label, [bool]$Condition, [string]$Detail = '') {
  if ($Condition) {
    Write-Host "  PASS: $Label"
    $script:passed++
  } else {
    Write-Host "  FAIL: $Label $Detail"
    $script:failed++
  }
}

# The message of the error $Block throws, or '' when it succeeds.
function Get-Failure([scriptblock]$Block) {
  try { & $Block | Out-Null; '' } catch { $_.Exception.Message }
}

function Reset-Cache {
  Remove-Item -LiteralPath $CacheDir -Recurse -Force -ErrorAction SilentlyContinue
}

function Get-Sha256Hex([byte[]]$Bytes) {
  $sha = [Security.Cryptography.SHA256]::Create()
  try { -join ($sha.ComputeHash($Bytes) | ForEach-Object { $_.ToString('x2') }) } finally { $sha.Dispose() }
}

function Get-CachedText([string]$Name) { [IO.File]::ReadAllText((Join-Path $CacheDir $Name)) }

try {
  # Point every location the wrapper touches at the temp dir before sourcing it.
  $env:USERPROFILE = Join-Path $testTmp 'home'
  $env:ATC_CACHE_DIR = Join-Path $testTmp 'cache'
  $env:ATC_INSTALL_DIR = Join-Path $testTmp 'bin'
  $env:ATC_CHECK_UPDATES = $null
  $env:GITHUB_TOKEN = $null
  # The tower has tests of its own; the rest read the plain lines, even run from a terminal.
  $env:ATC_NO_ANIMATION = '1'
  . $wrapper # the guarded main does not run

  # Keep the real implementations before installing in-memory stubs for release tests.
  $origSaveUrl = (Get-Item Function:\Save-Url).ScriptBlock
  $origNewDownloadRequest = (Get-Item Function:\New-DownloadRequest).ScriptBlock
  $origTestTowerTerminal = (Get-Item Function:\Test-TowerTerminal).ScriptBlock
  $origGetTowerColumns = (Get-Item Function:\Get-TowerColumns).ScriptBlock

  # A release whose files are served from memory: Save-Url copies the bytes a URL names and
  # records the download.
  $script:served = @{}
  $script:downloads = [Collections.Generic.List[string]]::new()
  function Save-Url([string]$Url, [string]$Path) {
    $script:downloads.Add($Url)
    if (-not $script:served.ContainsKey($Url)) { throw "404 for $Url" }
    [IO.File]::WriteAllBytes($Path, $script:served[$Url])
  }

  # Release metadata as GitHub returns it. $Digests overrides a file's digest, $Urls its URL.
  function New-Release([int]$Id, [string]$Tag, [hashtable]$Digests = @{}, [hashtable]$Urls = @{}) {
    $assets = foreach ($name in $ReleaseFiles) {
      $bytes = [Text.Encoding]::UTF8.GetBytes("$name of $Tag")
      $url = if ($Urls.ContainsKey($name)) { $Urls[$name] } else { "https://github.com/$OwnerRepo/releases/download/$Tag/$name" }
      $script:served[$url] = $bytes
      $digest = if ($Digests.ContainsKey($name)) { $Digests[$name] } else { 'sha256:' + (Get-Sha256Hex $bytes).ToUpperInvariant() }
      [pscustomobject]@{ name = $name; browser_download_url = $url; digest = $digest }
    }
    [pscustomobject]@{ id = $Id; tag_name = $Tag; assets = @($assets) }
  }
  Write-Host 'Release metadata'
  $release = New-Release 7 '0.2.0'
  $assets = Get-ReleaseAssets $release
  Check 'the jars are found' ($assets.Count -eq 2 -and $assets['atc-lib.jar'].Url -like 'https://*/atc-lib.jar')
  Check 'digests are lowercase hex' ($assets['atc.jar'].Hash -cmatch '^[0-9a-f]{64}$')
  Check 'the key is the id and the tag' ((Get-ReleaseKey $release) -ceq '7|0.2.0')
  $noLibrary = New-Release 7 '0.2.0'
  $noLibrary.assets = @($noLibrary.assets | Where-Object { $_.name -ne 'atc-lib.jar' })
  Check 'a missing file fails' ((Get-Failure { Get-ReleaseAssets $noLibrary }) -like '*has no atc-lib.jar yet*')
  $noDigest = New-Release 7 '0.2.0' @{ 'atc-lib.jar' = '' }
  Check 'a file without a digest fails' ((Get-Failure { Get-ReleaseAssets $noDigest }) -like '*digest*atc-lib.jar*')
  $md5 = New-Release 7 '0.2.0' @{ 'atc.jar' = 'md5:0123456789abcdef0123456789abcdef' }
  Check 'a digest that is not SHA-256 fails' ((Get-Failure { Get-ReleaseAssets $md5 }) -like '*digest*atc.jar*')
  $http = New-Release 7 '0.2.0' @{} @{ 'atc.jar' = 'http://example.com/atc.jar' }
  Check 'a non-https URL fails' ((Get-Failure { Get-ReleaseAssets $http }) -like '*non-https*')

  Write-Host 'Install'
  Reset-Cache
  $script:downloads.Clear()
  Install-Release $release
  Check 'the files and the marker are installed' ((Test-Ready) -and (Read-Marker) -ceq '7|0.2.0')
  Check 'the jar is the release''s' ((Get-CachedText 'atc.jar') -ceq 'atc.jar of 0.2.0')
  Check 'both files are downloaded' ($script:downloads.Count -eq 2)
  Check 'no download directory is left' (@(Get-ChildItem -LiteralPath $CacheDir -Directory).Count -eq 0)
  $script:downloads.Clear()
  Install-Release $release
  Check 'an up-to-date release is not downloaded again' ($script:downloads.Count -eq 0)
  [IO.File]::WriteAllText((Join-Path $CacheDir 'atc-lib.jar'), 'corrupt')
  Install-Release $release
  Check 'a corrupted file is downloaded again' ($script:downloads.Count -eq 2 -and (Get-CachedText 'atc-lib.jar') -ceq 'atc-lib.jar of 0.2.0')

  $bad = New-Release 8 '0.2.1' @{ 'atc-lib.jar' = 'sha256:' + ('0' * 64) }
  Check 'a checksum mismatch fails' ((Get-Failure { Install-Release $bad }) -like '*Checksum mismatch for atc-lib.jar*')
  Check 'and keeps the installed release' ((Read-Marker) -ceq '7|0.2.0' -and (Get-CachedText 'atc.jar') -ceq 'atc.jar of 0.2.0')
  Check 'and leaves no download directory' (@(Get-ChildItem -LiteralPath $CacheDir -Directory).Count -eq 0)
  $missing = New-Release 8 '0.2.1'
  $script:served.Remove($missing.assets[1].browser_download_url)
  Check 'a failed download fails' ((Get-Failure { Install-Release $missing }) -like '*Failed to download atc-lib.jar*')
  Check 'and keeps the installed release' ((Read-Marker) -ceq '7|0.2.0')

  $open = [IO.File]::Open((Join-Path $CacheDir 'atc.jar'), 'Open', 'Read', 'Read')
  try {
    Check 'an open jar is not replaceable' (-not (Test-Replaceable))
    Check 'so an install fails before downloading' ((Get-Failure { Install-Release (New-Release 9 '0.3.0') }) -like '*ATC is running*')
  } finally {
    $open.Dispose()
  }
  Check 'closed jars are replaceable' (Test-Replaceable)
  Set-ReleaseMarker "incomplete`n"
  Check 'an incomplete marker is not ready' (-not (Test-Ready))
  Set-ReleaseMarker "7|0.2.0`n"
  Check 'Set-ReleaseMarker updates release.txt atomically' ((Test-Ready) -and (Read-Marker) -ceq '7|0.2.0')
  Check 'Set-ReleaseMarker leaves no sibling temp files' (@(Get-ChildItem -LiteralPath $CacheDir -Filter 'release.txt.*.tmp').Count -eq 0)
  function Move-Item { throw 'simulated move failure' }
  try {
    Check 'failed marker move throws' ((Get-Failure { Set-ReleaseMarker "9|0.9.0`n" }) -like '*simulated move failure*')
  } finally {
    Remove-Item Function:\Move-Item
  }
  Check 'failed marker staging preserves previous release.txt' ((Read-Marker) -ceq '7|0.2.0')
  Check 'failed marker staging cleans up its temp file' (@(Get-ChildItem -LiteralPath $CacheDir -Filter 'release.txt.*.tmp').Count -eq 0)
  Remove-Item -LiteralPath $ReleaseMarker
  Check 'files without a marker are not ready' (-not (Test-Ready))

  Write-Host 'Save-Url redirects'
  $mockSaveUrl = (Get-Item Function:\Save-Url).ScriptBlock
  function New-MockResponse([int]$StatusCode, [string]$Uri, [hashtable]$Headers = @{}, [byte[]]$Body = $null) {
    $bytes = if ($null -ne $Body) { $Body } else { [byte[]]@() }
    $resp = [pscustomobject]@{
      StatusCode = $StatusCode
      ResponseUri = [Uri]$Uri
      Headers = $Headers
      Disposed = $false
      Body = $bytes
    }
    $resp | Add-Member -MemberType ScriptMethod -Name GetResponseStream -Value {
      [IO.MemoryStream]::new([byte[]]$this.Body)
    }
    $resp | Add-Member -MemberType ScriptMethod -Name Dispose -Value {
      $this.Disposed = $true
    }
    $resp
  }
  function New-MockRequest([Uri]$Uri, $Response) {
    $req = [pscustomobject]@{
      RequestUri = $Uri
      AllowAutoRedirect = $true
      Response = $Response
    }
    $req | Add-Member -MemberType ScriptMethod -Name GetResponseAsync -Value {
      $tcs = [Threading.Tasks.TaskCompletionSource[object]]::new()
      $tcs.SetResult($this.Response)
      $tcs.Task
    }
    $req
  }
  Set-Item Function:\Save-Url -Value $origSaveUrl
  try {
    $script:mockRequests = [Collections.Generic.List[object]]::new()
    $script:mockResponses = [Collections.Generic.List[object]]::new()
    $script:mockHandler = { param($u) throw "unexpected request to $u" }
    function New-DownloadRequest([Uri]$Uri) {
      $resp = & $script:mockHandler $Uri
      $req = New-MockRequest $Uri $resp
      $script:mockRequests.Add($req)
      $script:mockResponses.Add($resp)
      $req
    }

    $dlOut = Join-Path $testTmp 'save-url-out.bin'
    $script:mockRequests.Clear()
    $script:mockResponses.Clear()
    Check 'Save-Url rejects a non-https URL before connecting' (
      ((Get-Failure { Save-Url 'http://example.com/atc.jar' $dlOut }) -like '*non-https*') -and $script:mockRequests.Count -eq 0)

    $script:mockRequests.Clear()
    $script:mockResponses.Clear()
    $script:mockHandler = {
      param([Uri]$u)
      switch ($u.AbsoluteUri) {
        'https://github.com/a/atc.jar' {
          New-MockResponse 302 $u.AbsoluteUri @{ Location = '/download/atc.jar' }
        }
        'https://github.com/download/atc.jar' {
          New-MockResponse 308 $u.AbsoluteUri @{ Location = 'https://cdn.example/atc.jar' }
        }
        'https://cdn.example/atc.jar' {
          New-MockResponse 200 $u.AbsoluteUri @{} ([Text.Encoding]::UTF8.GetBytes('downloaded-ok'))
        }
        default { throw "unexpected URI $u" }
      }
    }
    Save-Url 'https://github.com/a/atc.jar' $dlOut
    $visitedUris = ($script:mockRequests | ForEach-Object { $_.RequestUri.AbsoluteUri }) -join '|'
    $allNoAuto = @($script:mockRequests | Where-Object { $_.AllowAutoRedirect -ne $false }).Count -eq 0
    $allDisposed = @($script:mockResponses | Where-Object { -not $_.Disposed }).Count -eq 0
    Check 'Save-Url follows valid relative and absolute https redirects' (
      ([IO.File]::ReadAllText($dlOut) -ceq 'downloaded-ok') -and
      ($visitedUris -ceq 'https://github.com/a/atc.jar|https://github.com/download/atc.jar|https://cdn.example/atc.jar')) $visitedUris
    Check 'Save-Url disables AllowAutoRedirect on every hop' $allNoAuto
    Check 'Save-Url disposes every intermediate and final response' $allDisposed

    $script:mockRequests.Clear()
    $script:mockResponses.Clear()
    $script:mockHandler = {
      param([Uri]$u)
      if ($u.AbsoluteUri -eq 'https://github.com/a/atc.jar') {
        New-MockResponse 302 $u.AbsoluteUri @{ Location = 'http://downgrade.example/atc.jar' }
      } else {
        throw "must not connect to downgraded hop $u"
      }
    }
    $downgradeErr = Get-Failure { Save-Url 'https://github.com/a/atc.jar' $dlOut }
    Check 'Save-Url refuses an https-to-http redirect before connecting to http' (
      ($downgradeErr -like '*Refusing a redirect to a non-https URL*') -and $script:mockRequests.Count -eq 1 -and $script:mockResponses[0].Disposed) $downgradeErr

    $script:mockRequests.Clear()
    $script:mockResponses.Clear()
    $script:mockHandler = {
      param([Uri]$u)
      New-MockResponse 302 $u.AbsoluteUri @{}
    }
    $noLocErr = Get-Failure { Save-Url 'https://github.com/a/atc.jar' $dlOut }
    Check 'Save-Url rejects a redirect without Location header' (($noLocErr -like '*no Location header*') -and $script:mockResponses[0].Disposed) $noLocErr

    $script:mockRequests.Clear()
    $script:mockResponses.Clear()
    $script:mockHandler = {
      param([Uri]$u)
      New-MockResponse 302 $u.AbsoluteUri @{ Location = 'https://github.com/loop' }
    }
    $loopErr = Get-Failure { Save-Url 'https://github.com/loop' $dlOut }
    $loopDisposed = @($script:mockResponses | Where-Object { -not $_.Disposed }).Count -eq 0
    Check 'Save-Url stops after the redirect hop limit' (
      ($loopErr -like '*Too many redirects*') -and $script:mockRequests.Count -eq 11 -and $loopDisposed) $loopErr
  } finally {
    Set-Item Function:\Save-Url -Value $mockSaveUrl
    Set-Item Function:\New-DownloadRequest -Value $origNewDownloadRequest
  }

  Write-Host 'Setup tower'
  $sized = New-Release 7 '0.2.0'
  $sized.assets[0] | Add-Member size 140000000
  $sized.assets[1] | Add-Member size 10000000
  $sizedAssets = Get-ReleaseAssets $sized
  Check 'the asset sizes are read' ($sizedAssets['atc.jar'].Size -eq 140000000 -and (Get-ReleaseSize $sizedAssets) -eq 150000000)
  Check 'the total is 0 when a size is missing' ((Get-ReleaseSize (Get-ReleaseAssets $release)) -eq 0)
  Check 'megabytes, one decimal' ("$(Format-TwMb 196141622) $(Format-TwMb 10259407) $(Format-TwMb 0)" -ceq '196.1 10.3 0.0')
  try {
    $env:TERM = $null
    $env:CI = $null
    function Test-TowerTerminal { $true }
    function Get-TowerColumns { 80 }
    $env:ATC_NO_ANIMATION = '1'
    Check 'ATC_NO_ANIMATION=1 gets the plain lines' ((Get-TowerMode) -ceq 'plain')
    $env:ATC_NO_ANIMATION = $null
    Check 'capable wide terminal gets full tower' ((Get-TowerMode) -ceq 'full')
    $env:TERM = 'dumb'
    Check 'TERM=dumb gets plain lines' ((Get-TowerMode) -ceq 'plain')
    $env:TERM = $null
    $env:CI = '1'
    Check 'CI gets plain lines' ((Get-TowerMode) -ceq 'plain')
    $env:CI = $null
    function Get-TowerColumns { 40 }
    Check 'narrow terminal gets narrow mode' ((Get-TowerMode) -ceq 'narrow')
    function Get-TowerColumns { 20 }
    Check 'very narrow terminal gets plain lines' ((Get-TowerMode) -ceq 'plain')
    function Get-TowerColumns { 80 }
    function Test-TowerTerminal { $false }
    Check 'no terminal, no tower' ((Get-TowerMode) -ceq 'plain')
  } finally {
    $env:ATC_NO_ANIMATION = '1'
    $env:TERM = $null
    $env:CI = $null
    Set-Item Function:\Test-TowerTerminal -Value $origTestTowerTerminal
    Set-Item Function:\Get-TowerColumns -Value $origGetTowerColumns
  }
  Check 'a path in the profile is shortened' ((Get-TowerHomePath (Join-Path $env:USERPROFILE '.atc')) -ceq ('~' + [IO.Path]::DirectorySeparatorChar + '.atc'))

  # The renderer, frame by frame: the rows of frame $Frames of $State, without their colours.
  function Get-TowerFrames([string]$Mode, [int]$Frames, [hashtable]$State, [bool]$Unicode = $false) {
    $renderer = New-TwRenderer $Mode $State $Unicode $false
    for ($frame = 0; $frame -le $Frames; $frame++) {
      $renderer.Frame = $frame
      Update-TwFrame $renderer
    }
    ($renderer.Rows | ForEach-Object { $_ -replace "$([char]27)\[[0-9;]*m", '' }) -join "`n"
  }
  function Join-State([hashtable]$Base, [hashtable]$More = @{}) {
    $state = $Base.Clone()
    foreach ($key in $More.Keys) { $state[$key] = $More[$key] }
    $state
  }
  $setupState = @{ kind = 'setup'; cols = 80; wrapper_label = '~\.atc\bin'; java = '21'; wrapper = 1; path = 1; tag = 'v0.2.0'; total = 150000000 }
  $finished = @(
    '     . * . .... + atc v0.2.0 is ready'
    '  +====+====+'
    '  \ :|:#:|: / . + checksums verified'
    "   '==+=+=='"
    '      | |'
    '      |:| ..... + download atc v0.2.0'
    '      | |         150.0 MB'
    '  ====+=+==== . + Java 21 - ~\.atc\bin - PATH'
  ) -join "`n"
  $actual = Get-TowerFrames full 60 (Join-State $setupState @{ bytes = 150000000; dl_done = 1; verify = 1; verify_done = 1; ready = 1 })
  Check 'a finished setup rests on the banner''s tower' ($actual -ceq $finished) "`n$actual"
  $unlit = @(
    '     . . . ....   ready'
    '  +----+----+'
    '  \  |   |  / .   verify checksums'
    "   '--+-+--'"
    '      | |'
    '      | | .....   download atc'
    '      | |'
    '  ----+-+---- * > Java - ~\.atc\bin - PATH'
  ) -join "`n"
  $actual = Get-TowerFrames full 0 @{ kind = 'setup'; cols = 80; wrapper_label = '~\.atc\bin' }
  Check 'before anything, the whole plan is drawn unlit' ($actual -ceq $unlit) "`n$actual"
  $half = (Get-TowerFrames full 30 (Join-State $setupState @{ bytes = 75000000 })) -split "`n"
  Check 'half way: the bottom row of the shaft is full' ($half[6] -clike '      |#|*')
  Check 'half way: the middle row is half full' ($half[5] -clike '      |:|*')
  Check 'half way: the bytes' ($half[6] -clike '*75.0 / 150.0 MB*')
  Check 'half way: the base is lit' ($half[7] -clike '  ====+=+====*')
  Check 'half way: the download is the active step' ($half[5] -clike '*> download atc v0.2.0')
  $stopped = Get-TowerFrames full 40 (Join-State $setupState @{ bytes = 60000000; fail = 1 })
  Check 'a failed download is marked on the shaft' ($stopped -clike '*x download atc v0.2.0*')
  Check 'and says where it stopped' ($stopped -clike '*stopped at 60.0 / 150.0 MB*')
  Check 'the lights go out after a failure' ($stopped -clike '*  ----+-+---- . + Java 21*')
  $mismatch = Get-TowerFrames full 40 (Join-State $setupState @{ bytes = 150000000; dl_done = 1; verify = 1; fail_label = 'atc.jar checksum mismatch'; fail = 1 })
  Check 'a bad checksum is marked on the cab' ($mismatch -clike '*x atc.jar checksum mismatch*')
  Check 'the roof stays dark after a bad checksum' ($mismatch -clike "*`n  +----+----+`n*")
  $cached = Get-TowerFrames full 60 @{ kind = 'update'; cols = 80; base_label = 'installed v0.2.0'; tag = 'v0.2.0'; total = 150000000; have = 1; verify = 1; verify_done = 1; ready = 1 }
  Check 'update: the base is the installed release' ($cached -clike '*+ installed v0.2.0*')
  Check 'update: a current release is up to date' ($cached -clike '*+ atc v0.2.0 is already up to date*')
  Check 'update: nothing was downloaded' ($cached -clike '*already downloaded*')
  # The beacon lights last: a ready recorded before the checksums are shown waits for them.
  $early = Get-TowerFrames full 3 (Join-State $setupState @{ have = 1; verify = 1; verify_done = 1; ready = 1 })
  Check 'the beacon waits for the parts below it' ($early -clike '     . . . ....   ready*')
  $noJava = Get-TowerFrames full 60 (Join-State $setupState @{ java = 'none'; java_bad = 1 })
  Check 'setup without Java says so on the base' ($noJava -clike '*no Java - ~\.atc\bin - PATH*')
  $narrow = Get-TowerFrames narrow 60 (Join-State $setupState @{ bytes = 150000000; dl_done = 1; verify = 1; verify_done = 1; ready = 1 })
  Check 'narrow terminals get status lines' ($narrow -ceq (@('+ Java 21', '+ ~\.atc\bin', '+ PATH', '+ atc v0.2.0 is ready') -join "`n")) "`n$narrow"
  Check 'narrow: the download as a one-row shaft' ((Get-TowerFrames narrow 5 (Join-State $setupState @{ bytes = 75000000 })) -clike '*|:| atc v0.2.0 75.0/150.0 MB*')
  $unicode = Get-TowerFrames full 60 (Join-State $setupState @{ bytes = 150000000; dl_done = 1; verify = 1; verify_done = 1; ready = 1 }) $true
  Check 'UTF-8 consoles get the banner''s heavy box drawing' ($unicode.Contains([string][char]0x250F + [char]0x2501))
  $capped = New-TwRenderer 'full' (Join-State $setupState @{ bytes = 150000000; dl_done = 1; verify = 1; verify_done = 1; ready = 1 }) $false $false
  $capped.Frame = 0
  $capped.Ms = 100L
  Update-TwFrame $capped
  Check 'finale does not end before frames or wall-clock cap' (-not (Test-TwFinished $capped))
  $capped.Frame = 3
  $capped.Ms = 800L
  Update-TwFrame $capped
  Check 'finale ends once wall-clock cap elapses' (Test-TwFinished $capped)
  $cappedCached = New-TwRenderer 'full' (Join-State $setupState @{ have = 1; verify = 1; verify_done = 1; ready = 1 }) $false $false
  $cappedCached.Frame = 0
  $cappedCached.Ms = 100L
  Update-TwFrame $cappedCached
  Check 'cached finale does not end immediately at 0ms elapsed' (-not (Test-TwFinished $cappedCached))
  $cappedCached.Frame = 2
  $cappedCached.Ms = 600L
  Update-TwFrame $cappedCached
  Check 'cached finale ends once its shorter wall-clock cap elapses' (Test-TwFinished $cappedCached)
  $cappedFail = New-TwRenderer 'full' (Join-State $setupState @{ bytes = 60000000; fail = 1 }) $false $false
  $cappedFail.Frame = 0
  $cappedFail.Ms = 100L
  Update-TwFrame $cappedFail
  $cappedFail.Frame = 2
  $cappedFail.Ms = 800L
  Update-TwFrame $cappedFail
  Check 'failure finale ends once wall-clock cap elapses' (Test-TwFinished $cappedFail)
  # Every renderer function is defined again in the renderer's runspace, so none may use the
  # script's variables.
  $leaks = foreach ($f in @(Get-ChildItem function: | Where-Object { $_.Name -like '*-Tw*' })) {
    $vars = $f.ScriptBlock.Ast.FindAll({ param($node) $node -is [Management.Automation.Language.VariableExpressionAst] }, $true)
    foreach ($v in $vars) { if ($v.VariablePath.IsScript -or $v.VariablePath.UserPath -cin 'CacheDir', 'InstallDir', 'ReleaseFiles') { "$($f.Name): $($v.Extent.Text)" } }
  }
  Check 'the renderer uses no script variables' (@($leaks).Count -eq 0) ($leaks -join ', ')

  Write-Host 'Release versions'
  Check '0.2.1 is newer than 0.2.0' (Test-NewerRelease '0.2.1' '0.2.0')
  Check 'v0.10.0 is newer than 0.9.9' (Test-NewerRelease 'v0.10.0' '0.9.9')
  Check '0.2.0 is not newer than v0.2.0' (-not (Test-NewerRelease '0.2.0' 'v0.2.0'))
  Check 'a downgrade is not newer' (-not (Test-NewerRelease '0.1.9' '0.2.0'))
  Check 'a pre-release tag is not compared' (-not (Test-NewerRelease '0.3.0-rc1' '0.2.0'))

  Write-Host 'Startup check'
  function Test-Terminal { $true }
  Check 'an interactive start checks' (Test-StartupCheck @('-C', 'project'))
  Check 'a prompt run does not' (-not (Test-StartupCheck @('-p', 'hello')))
  Check 'help does not' (-not (Test-StartupCheck @('--help')))
  Check 'a value that looks like a flag is skipped' (Test-StartupCheck @('-C', '-p'))
  $env:ATC_CHECK_UPDATES = '0'
  Check 'ATC_CHECK_UPDATES=0 does not' (-not (Test-StartupCheck @()))
  $env:ATC_CHECK_UPDATES = $null
  function Test-Terminal { $false }
  Check 'a redirected start does not' (-not (Test-StartupCheck @()))

  Reset-Cache
  Install-Release $release
  $script:latest = New-Release 8 '0.2.1'
  function Get-LatestRelease([int]$TimeoutSec = 0) { $script:latest }
  $script:asked = 0
  $script:answer = 'y'
  function Read-Host([string]$Prompt) { $script:asked++; $script:answer }
  Invoke-StartupUpdate
  Check 'accepting a newer release installs it' ($script:asked -eq 1 -and (Read-Marker) -ceq '8|0.2.1')
  Invoke-StartupUpdate
  Check 'the same release is not offered again' ($script:asked -eq 1)
  $script:latest = New-Release 9 '0.3.0'
  $script:answer = ''
  Invoke-StartupUpdate
  Check 'declining keeps the installed release' ($script:asked -eq 2 -and (Read-Marker) -ceq '8|0.2.1')
  $script:latest = New-Release 10 '0.4.0'
  $script:latest.assets = @($script:latest.assets | Where-Object { $_.name -ne 'atc.jar' })
  Invoke-StartupUpdate
  Check 'a release still uploading its files is not offered' ($script:asked -eq 2)
  function Get-LatestRelease([int]$TimeoutSec = 0) { throw 'offline' }
  Invoke-StartupUpdate
  Check 'a failed lookup is ignored' ($script:asked -eq 2 -and (Read-Marker) -ceq '8|0.2.1')

  Write-Host 'PATH entries'
  $dir = 'C:\Users\me\.atc\bin'
  Check 'the directory is appended' ((Add-PathEntry 'C:\Tools;%USERPROFILE%\bin' $dir) -ceq "C:\Tools;%USERPROFILE%\bin;$dir")
  Check 'an empty PATH gets the directory' ((Add-PathEntry '' $dir) -ceq $dir)
  Check 'an entry naming it in another case keeps PATH' ((Add-PathEntry 'c:\users\ME\.atc\bin\;C:\Tools' $dir) -ceq 'c:\users\ME\.atc\bin\;C:\Tools')
  $env:ATC_TEST_PROFILE = 'C:\Users\me'
  Check 'an entry naming it through a variable keeps PATH' ((Add-PathEntry '%ATC_TEST_PROFILE%\.atc\bin' $dir) -ceq '%ATC_TEST_PROFILE%\.atc\bin')
  Check 'removal keeps the other entries unexpanded' ((Remove-PathEntry "C:\Tools;$dir\;%ATC_TEST_PROFILE%\bin" $dir) -ceq 'C:\Tools;%ATC_TEST_PROFILE%\bin')

  Write-Host 'Setup and uninstall'
  Install-Self
  $shim = [IO.File]::ReadAllText((Join-Path $InstallDir 'atc.cmd'))
  Check 'the wrapper is installed' ((Get-FileSha256 (Join-Path $InstallDir 'atc.ps1')) -eq (Get-FileSha256 $wrapper))
  Check 'atc.cmd starts it with CRLF lines' ($shim.Contains('-ExecutionPolicy Bypass -File "%~dp0atc.ps1" %*' + "`r`n") -and $shim -notmatch '[^\r]\n')
  [IO.File]::WriteAllText((Join-Path $CacheDir 'notes.txt'), 'mine')
  New-Item -ItemType Directory -Force -Path $AtcHome | Out-Null
  [IO.File]::WriteAllText((Join-Path $AtcHome 'config.json'), '{}')
  function Remove-UserPathEntry { $script:pathRemoved = $true }
  Invoke-Uninstall
  Check 'uninstall removes the release but not other files' (-not (Test-Path -LiteralPath $ReleaseMarker) -and
    -not (Test-Path -LiteralPath (Join-Path $CacheDir 'atc.jar')) -and (Test-Path -LiteralPath (Join-Path $CacheDir 'notes.txt')))
  Check 'uninstall removes the wrapper and its directory' (-not (Test-Path -LiteralPath $InstallDir))
  Check 'uninstall removes the PATH entry and keeps the config' ($script:pathRemoved -and (Test-Path -LiteralPath (Join-Path $AtcHome 'config.json')))

  Write-Host 'Java options'
  $split = Split-HeapOptions @('-C', 'dir', '-Xmx4g', '-p', '-Xmx1g', '--output', '-Xms256m', '-Xms512m', 'x')
  Check 'heap flags go to Java, and an option''s value stays with ATC' (
    ($split.Atc -join '|') -ceq '-C|dir|-p|-Xmx1g|--output|-Xms256m|x' -and ($split.Heap -join '|') -ceq '-Xmx4g|-Xms512m')
  Check 'a malformed heap size fails' ((Get-Failure { Split-HeapOptions @('-Xmx4x') }) -like '*Invalid JVM heap size*')
  $env:ATC_JAVA_OPTS = ' -XX:+UseSerialGC  -Xmx3g '
  $options = (Get-JvmOptions 21 @('-Xmx4g')) -join ' '
  Check 'ATC_JAVA_OPTS comes after the defaults and before the heap flags' (
    $options -ceq '-Xms256m -Xmx2g -Xss4m -XX:-UsePerfData -XX:+UseSerialGC -Xmx3g -Xmx4g') $options
  $env:ATC_JAVA_OPTS = $null
  Check 'Java 17 gets the defaults alone' (@(Get-JvmOptions 17 @()).Count -eq 4)
  Check 'Java 24 gets both version-gated options' (
    ((Get-JvmOptions 24 @()) -join ' ') -clike '*-XX:-UsePerfData --sun-misc-unsafe-memory-access=allow --enable-native-access=ALL-UNNAMED')

  if ($OnWindows) {
    Write-Host 'Starting Java'
    # A batch file standing in for Java: it reports version 21, then records its arguments,
    # whether atc.jar is in its directory and the private variables, and exits with 7.
    $fakeJava = Join-Path $testTmp 'java.cmd'
    $record = Join-Path $testTmp 'java.txt'
    $batch = @'
@echo off
if "%~1"=="-version" (
  echo openjdk version "21.0.2" 2024-01-16 1>&2
  exit /b 0
)
(
  echo args=%*
  if exist atc.jar (echo jar=found) else (echo jar=missing)
  set ATC_INTERNAL_
) > "RECORD"
exit /b 7
'@
    [IO.File]::WriteAllText($fakeJava, ((($batch -split "\r?\n") -join "`r`n").Replace('RECORD', $record)))
    function Find-Java { $fakeJava }
    Reset-Cache
    New-Item -ItemType Directory -Force -Path $CacheDir | Out-Null
    [IO.File]::WriteAllText((Join-Path $CacheDir 'atc.jar'), 'atc.jar')
    $runDir = Join-Path $testTmp 'dir with space'
    New-Item -ItemType Directory -Path $runDir | Out-Null
    $env:ATC_INTERNAL_ARG_COUNT = 'outer'
    Push-Location -LiteralPath $runDir
    try {
      $here = (Get-Location).Path
      Start-Atc $CacheDir @('-C', 'dir with space', '-p', 'say "hi" & bye', '-Xmx4g', '', '--')
      $code = $LASTEXITCODE
      Check 'the caller''s directory is kept' ((Get-Location).Path -ceq $here)
    } finally {
      Pop-Location
    }
    $lines = [IO.File]::ReadAllLines($record)
    $recorded = @{}
    foreach ($line in $lines) { if ($line -match '^(ATC_INTERNAL_\w+)=(.*)$') { $recorded[$Matches[1]] = $Matches[2] } }
    $received = @(0..5 | ForEach-Object { $recorded["ATC_INTERNAL_ARG_$_"] }) -join '|'
    Check 'Java''s exit code is left in LASTEXITCODE' ($code -eq 7) "(exit code $code)"
    Check 'Java gets the JVM options, the heap flag last, and atc.jar' (
      $lines[0] -clike 'args=-Xms256m -Xmx2g -Xss4m -XX:-UsePerfData -Xmx4g -Dfile.encoding=UTF-8 -jar atc.jar*') $lines[0]
    Check 'Java runs in the jar directory' ($lines[1] -ceq 'jar=found')
    Check 'ATC''s arguments go through the private variables unchanged, without the heap flag' (
      $recorded['ATC_INTERNAL_ARG_COUNT'] -ceq '6' -and $received -ceq 'x-C|xdir with space|x-p|xsay "hi" & bye|x|x--') $received
    Check 'with the launch directory and the library jar' (
      $recorded['ATC_INTERNAL_LAUNCH_CWD'] -clike '*\dir with space' -and
      $recorded['ATC_INTERNAL_LIB_CLASSPATH'] -clike '*\atc-lib.jar') ($lines -join '|')
    Check 'the private variables are restored' ($env:ATC_INTERNAL_ARG_COUNT -ceq 'outer' -and -not $env:ATC_INTERNAL_ARG_0)
    $env:ATC_INTERNAL_ARG_COUNT = $null
  }

  Write-Host 'Get-JavaMajor'
  $javaProbeDir = Join-Path $testTmp 'java-probes'
  New-Item -ItemType Directory -Path $javaProbeDir | Out-Null
  if ($OnWindows) {
    $noisyJava = Join-Path $javaProbeDir 'noisy.cmd'
    $noisyBody = @'
@echo off
for /L %%i in (1,1,200) do (
  echo stderr-padding-01234567890123456789012345678901234567890123456789012345678901234567890123456789 1>&2
  echo stdout-padding-01234567890123456789012345678901234567890123456789012345678901234567890123456789
)
echo openjdk version "21.0.2" 2024-01-16 1>&2
exit /b 0
'@
    [IO.File]::WriteAllText($noisyJava, (($noisyBody -split "\r?\n") -join "`r`n"))
    $legacyJava = Join-Path $javaProbeDir 'legacy.cmd'
    [IO.File]::WriteAllText($legacyJava, "@echo off`r`necho java version `"1.8.0_292`" 1>&2`r`nexit /b 0`r`n")
    $badJava = Join-Path $javaProbeDir 'bad.cmd'
    [IO.File]::WriteAllText($badJava, "@echo off`r`necho not a version 1>&2`r`nexit /b 0`r`n")
  } else {
    $noisyJava = Join-Path $javaProbeDir 'noisy.sh'
    $noisyBody = @'
#!/bin/sh
i=0
while [ "$i" -lt 800 ]; do
  echo 'stderr-padding-01234567890123456789012345678901234567890123456789012345678901234567890123456789' >&2
  echo 'stdout-padding-01234567890123456789012345678901234567890123456789012345678901234567890123456789'
  i=$((i + 1))
done
echo 'openjdk version "21.0.2" 2024-01-16' >&2
'@
    [IO.File]::WriteAllText($noisyJava, (($noisyBody -split "\r?\n") -join "`n"))
    $legacyJava = Join-Path $javaProbeDir 'legacy.sh'
    [IO.File]::WriteAllText($legacyJava, "#!/bin/sh`necho 'java version `"1.8.0_292`"' >&2`n")
    $badJava = Join-Path $javaProbeDir 'bad.sh'
    [IO.File]::WriteAllText($badJava, "#!/bin/sh`necho 'not a version' >&2`n")
    & chmod +x $noisyJava $legacyJava $badJava
  }
  Check 'Get-JavaMajor drains large stdout and stderr without pipe deadlock' ((Get-JavaMajor $noisyJava) -eq 21)
  Check 'Get-JavaMajor parses legacy 1.8 version' ((Get-JavaMajor $legacyJava) -eq 8)
  Check 'Get-JavaMajor fails on unparseable output' ((Get-Failure { Get-JavaMajor $badJava }) -like '*Unable to determine the Java version*')

  Write-Host 'start.ps1 checkout launcher'
  function Invoke-StartPs1([string]$ScriptPath, [string[]]$ScriptArgs = @(), [hashtable]$EnvOverrides = @{}) {
    $psExe = (Get-Process -Id $PID).Path
    $argTokens = [Collections.Generic.List[string]]::new()
    $argTokens.Add('-NoProfile')
    if ($OnWindows) {
      $argTokens.Add('-ExecutionPolicy')
      $argTokens.Add('Bypass')
    }
    $argTokens.Add('-File')
    $argTokens.Add('"' + $ScriptPath + '"')
    foreach ($a in $ScriptArgs) {
      if ($a -match '\s') { $argTokens.Add('"' + $a + '"') } else { $argTokens.Add($a) }
    }
    $proc = New-Object System.Diagnostics.Process
    $proc.StartInfo.FileName = $psExe
    $proc.StartInfo.Arguments = $argTokens -join ' '
    $proc.StartInfo.UseShellExecute = $false
    $proc.StartInfo.CreateNoWindow = $true
    $proc.StartInfo.RedirectStandardOutput = $true
    $proc.StartInfo.RedirectStandardError = $true
    foreach ($k in 'ATC_ENV_FILE', 'ATC_SKIP_BUILD', 'ATC_CWD', 'ATC_CONFIG', 'ATC_MODEL',
                   'ATC_TEST_LOADED', 'ATC_TEST_KEPT', 'ATC_TEST_COMMENTED', 'ATC_TEST_INDENTED',
                   'ATC_TEST_EXPORTED', 'ATC_TEST_SPACES', 'ATC_TEST_QUOTED', 'ATC_TEST_SQUOTED',
                   'ATC_TEST_LITERAL', 'ATC_TEST_EMPTY', 'ATC_TEST_MALFORMED') {
      $proc.StartInfo.EnvironmentVariables.Remove($k)
    }
    foreach ($k in $EnvOverrides.Keys) {
      $proc.StartInfo.EnvironmentVariables[$k] = [string]$EnvOverrides[$k]
    }
    try {
      if (-not $proc.Start()) { throw "Could not start $psExe" }
      $outTask = $proc.StandardOutput.ReadToEndAsync()
      $errTask = $proc.StandardError.ReadToEndAsync()
      $proc.WaitForExit()
      @{ ExitCode = $proc.ExitCode; Stdout = $outTask.GetAwaiter().GetResult(); Stderr = $errTask.GetAwaiter().GetResult() }
    } finally {
      $proc.Dispose()
    }
  }
  $startCheckout = Join-Path $testTmp 'start-checkout'
  New-Item -ItemType Directory -Path $startCheckout | Out-Null
  $startCopy = Join-Path $startCheckout 'start.ps1'
  Copy-Item -LiteralPath $startScript -Destination $startCopy
  $stubAtcPs1 = @'
function Start-Atc([string]$Dir, [string[]]$Arguments) {
  Write-Output "DIR=$Dir"
  Write-Output "ARGS=$($Arguments -join '|')"
  foreach ($k in 'ATC_TEST_LOADED', 'ATC_TEST_KEPT', 'ATC_TEST_COMMENTED', 'ATC_TEST_INDENTED',
                 'ATC_TEST_EXPORTED', 'ATC_TEST_SPACES', 'ATC_TEST_QUOTED', 'ATC_TEST_SQUOTED',
                 'ATC_TEST_LITERAL', 'ATC_TEST_EMPTY', 'ATC_TEST_MALFORMED') {
    Write-Output "$k=<$([Environment]::GetEnvironmentVariable($k, 'Process'))>"
  }
  $global:LASTEXITCODE = 0
}
'@
  [IO.File]::WriteAllText((Join-Path $startCheckout 'atc.ps1'), $stubAtcPs1)
  $missingBoth = Invoke-StartPs1 $startCopy @() @{ ATC_SKIP_BUILD = '1' }
  Check 'start.ps1 exits non-zero when ATC_SKIP_BUILD=1 and jars are missing' ($missingBoth.ExitCode -eq 1) "(exit $($missingBoth.ExitCode))"
  Check 'start.ps1 reports missing distribution clearly' ($missingBoth.Stderr -like '*no distribution*ATC_SKIP_BUILD=1*') $missingBoth.Stderr
  $startDist = Join-Path (Join-Path $startCheckout 'out') 'dist.dest'
  New-Item -ItemType Directory -Force -Path $startDist | Out-Null
  [IO.File]::WriteAllText((Join-Path $startDist 'atc.jar'), 'app')
  $missingLib = Invoke-StartPs1 $startCopy @() @{ ATC_SKIP_BUILD = '1' }
  Check 'start.ps1 also fails when only atc-lib.jar is missing' ($missingLib.ExitCode -eq 1 -and $missingLib.Stderr -like '*no distribution*') $missingLib.Stderr
  [IO.File]::WriteAllText((Join-Path $startDist 'atc-lib.jar'), 'lib')
  $startEnvFile = Join-Path $startCheckout 'test.env'
  $envLines = @(
    '# top comment'
    '   # ATC_TEST_COMMENTED=nope'
    'ATC_TEST_LOADED="from file"'
    'ATC_TEST_KEPT=from-file'
    '   ATC_TEST_INDENTED=yes'
    '  export   ATC_TEST_EXPORTED=ok'
    'ATC_TEST_SPACES=foo  bar  '
    'ATC_TEST_QUOTED="  keep  "'
    "ATC_TEST_SQUOTED='  single  '"
    'ATC_TEST_LITERAL=$(must_stay_literal)'
    'ATC_TEST_EMPTY='
    'ATC_TEST_MALFORMED'
    'ATC_MODEL=test-model'
  ) -join "`r`n"
  [IO.File]::WriteAllText($startEnvFile, $envLines + "`r`n")
  $startRun = Invoke-StartPs1 $startCopy @('-p', 'hello') @{
    ATC_ENV_FILE = $startEnvFile
    ATC_SKIP_BUILD = '1'
    ATC_TEST_KEPT = 'exported'
  }
  Check 'start.ps1 runs cleanly with built jars and .env' ($startRun.ExitCode -eq 0) $startRun.Stderr
  Check 'start.ps1 loads .env and preserves exported values' (
    $startRun.Stdout.Contains('ATC_TEST_LOADED=<from file>') -and
    $startRun.Stdout.Contains('ATC_TEST_KEPT=<exported>') -and
    $startRun.Stdout.Contains('ATC_TEST_LITERAL=<$(must_stay_literal)>') -and
    $startRun.Stdout.Contains('ATC_TEST_EMPTY=<>') -and
    $startRun.Stdout.Contains('ATC_TEST_MALFORMED=<>')) $startRun.Stdout
  Check 'start.ps1 skips leading-whitespace comments and loads indented/export lines' (
    $startRun.Stdout.Contains('ATC_TEST_COMMENTED=<>') -and
    $startRun.Stdout.Contains('ATC_TEST_INDENTED=<yes>') -and
    $startRun.Stdout.Contains('ATC_TEST_EXPORTED=<ok>')) $startRun.Stdout
  Check 'start.ps1 preserves unquoted internal/trailing spaces and quoted spaces' (
    $startRun.Stdout.Contains('ATC_TEST_SPACES=<foo  bar  >') -and
    $startRun.Stdout.Contains('ATC_TEST_QUOTED=<  keep  >') -and
    $startRun.Stdout.Contains('ATC_TEST_SQUOTED=<  single  >')) $startRun.Stdout
  Check 'start.ps1 forwards ATC_MODEL and caller arguments' (
    $startRun.Stdout.Contains('ARGS=-m|test-model|-p|hello')) $startRun.Stdout

  Write-Host 'Dispatch'
  function Invoke-Run([string[]]$Arguments) { $script:ran = $Arguments -join '|' }
  Invoke-Main ([string[]]@('-C', 'dir with space', '-Xmx4g'))
  Check 'arguments that are no command run ATC with all of them' ($script:ran -ceq '-C|dir with space|-Xmx4g')
  Invoke-Main ([string[]]@('run', '--version'))
  Check 'atc run drops the command' ($script:ran -ceq '--version')
  Check 'unknown command fails instead of running ATC' ((Get-Failure { Invoke-Main ([string[]]@('bogus')) }) -like '*Unknown command: bogus*')
  Check 'unknown self subcommand fails' ((Get-Failure { Invoke-Main ([string[]]@('self', 'bogus')) }) -like '*Unknown self command: bogus*')
  $help = & $wrapper help 6>&1 | Out-String
  Check 'atc help lists the commands' ($help -like '*atc self uninstall*')
  Check 'atc help accurately describes -Xmx/-Xms handling' (
    $help -like '*except -Xmx/-Xms*' -and $help -like '*-Xmx<size>*' -and $help -like '*override the defaults*')
} finally {
  $currentKeys = @([Environment]::GetEnvironmentVariables('Process').Keys)
  foreach ($key in $currentKeys) {
    if (-not $savedEnv.ContainsKey([string]$key)) {
      [Environment]::SetEnvironmentVariable([string]$key, $null, 'Process')
    }
  }
  foreach ($pair in $savedEnv.GetEnumerator()) {
    if ([Environment]::GetEnvironmentVariable($pair.Key, 'Process') -cne $pair.Value) {
      [Environment]::SetEnvironmentVariable($pair.Key, $pair.Value, 'Process')
    }
  }
  Remove-Item -LiteralPath $testTmp -Recurse -Force -ErrorAction SilentlyContinue
}

Write-Host ''
Write-Host "Passed: $script:passed, failed: $script:failed"
# Always exit: the Java test leaves $LASTEXITCODE at the fake Java's 7, and a caller such as a
# CI step that runs this script in its own session reports $LASTEXITCODE.
if ($script:failed -gt 0) { exit 1 } else { exit 0 }
