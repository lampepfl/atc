# Start ATC from a Windows checkout. Rebuilds stale jars, loads .env, then runs them through the
# atc.ps1 wrapper, as it runs a release.
$ErrorActionPreference = 'Stop'
$root = $PSScriptRoot
$envFile = if ($env:ATC_ENV_FILE) { $env:ATC_ENV_FILE } else { Join-Path $root '.env' }

# Load simple KEY=value entries without replacing variables inherited from the shell; with a
# name, only that entry. Matches start.sh's load_env semantics.
function Import-EnvFile([string]$Only) {
  if (-not (Test-Path -LiteralPath $envFile -PathType Leaf)) { return }
  foreach ($rawLine in Get-Content -LiteralPath $envFile -Encoding UTF8) {
    if ($null -eq $rawLine) { continue }
    $line = $rawLine.TrimEnd("`r").TrimStart(' ', "`t")
    if (-not $line -or $line.StartsWith('#')) { continue }
    if ($line -cmatch '^(?:export[ \t]+)?([A-Za-z_][A-Za-z0-9_]*)=(.*)$') {
      $name = $Matches[1]
      if ($Only -and $name -ne $Only) { continue }
      $value = $Matches[2]
      if ($value.Length -ge 2 -and (($value.StartsWith('"') -and $value.EndsWith('"')) -or
          ($value.StartsWith("'") -and $value.EndsWith("'")))) {
        $value = $value.Substring(1, $value.Length - 2)
      }
      if ($value -and -not [Environment]::GetEnvironmentVariable($name, 'Process')) {
        [Environment]::SetEnvironmentVariable($name, $value, 'Process')
      }
    }
  }
}

$dist = Join-Path (Join-Path $root 'out') 'dist.dest'
$jar = Join-Path $dist 'atc.jar'
$libJar = Join-Path $dist 'atc-lib.jar'
# Written after each build. Mill leaves the jars alone when the content they are built from
# did not change, so a source only touched or checked out again would stay newer than them
# and make every start rebuild.
$stamp = Join-Path $dist 'build.stamp'
# The build runs before the rest of .env is loaded, so a Mill server it starts does not keep
# the API keys in its environment.
Import-EnvFile 'ATC_SKIP_BUILD'
$needsBuild = $env:ATC_SKIP_BUILD -ne '1' -and (-not (Test-Path -LiteralPath $jar -PathType Leaf) -or
  -not (Test-Path -LiteralPath $libJar -PathType Leaf) -or -not (Test-Path -LiteralPath $stamp -PathType Leaf))

if (-not $needsBuild -and $env:ATC_SKIP_BUILD -ne '1') {
  $builtAt = (Get-Item -LiteralPath $stamp).LastWriteTimeUtc
  # What the distribution is built from; the tests are not part of it.
  $sources = @('build.mill', (Join-Path 'app' 'src'), (Join-Path 'app' 'resources'), (Join-Path 'lib' 'src'),
    (Join-Path 'shared' 'src'), (Join-Path 'shared' 'src-jvm'), (Join-Path 'tui' 'src'), (Join-Path 'tui' 'src-jvm')) |
    ForEach-Object { Join-Path $root $_ }
  $needsBuild = Get-ChildItem -LiteralPath $sources -File -Recurse |
    Where-Object LastWriteTimeUtc -GT $builtAt | Select-Object -First 1
}

if ($needsBuild) {
  [Console]::Error.WriteLine('[start.ps1] building distribution (Mill Windows launcher)...')
  Push-Location -LiteralPath $root
  $prevEap = $ErrorActionPreference
  $ErrorActionPreference = 'Continue'
  try {
    & (Join-Path $root 'mill.bat') dist | Out-Null
    if ($LASTEXITCODE -ne 0) { throw "Mill exited with code $LASTEXITCODE" }
    [IO.File]::WriteAllText($stamp, '')
  } finally {
    $ErrorActionPreference = $prevEap
    Pop-Location
  }
}
Import-EnvFile
if (-not (Test-Path -LiteralPath $jar -PathType Leaf) -or -not (Test-Path -LiteralPath $libJar -PathType Leaf)) {
  [Console]::Error.WriteLine("[start.ps1] no distribution in ${dist}: run .\mill.bat dist, or start without ATC_SKIP_BUILD=1")
  exit 1
}

$argsList = [Collections.Generic.List[string]]::new()
if ($env:ATC_CWD) { $argsList.Add('-C'); $argsList.Add($env:ATC_CWD) }
if ($env:ATC_CONFIG) { $argsList.Add('-c'); $argsList.Add($env:ATC_CONFIG) }
if ($env:ATC_MODEL) { $argsList.Add('-m'); $argsList.Add($env:ATC_MODEL) }
if ($args) { $argsList.AddRange([string[]]$args) }

# The wrapper's functions, without running a wrapper command. Start-Atc takes the -Xmx/-Xms
# arguments for Java and starts it with the JVM options it gives a release.
. (Join-Path $root 'atc.ps1')
Start-Atc $dist ([string[]]$argsList.ToArray())
exit $LASTEXITCODE
