#!/usr/bin/env bash
# Tests for the `atc` wrapper script: release-metadata parsing, checksum
# verification, cache checks, startup updates, dispatch and start.sh environment loading.
# No network or Java required.
#
#   bash tests/atc_test.sh
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"
WRAPPER="$REPO_ROOT/atc"

TEST_TMP="$(mktemp -d)"
trap 'rm -rf "$TEST_TMP"' EXIT

# Point every location the wrapper touches at the temp dir before sourcing it.
export HOME="$TEST_TMP/home"
export ATC_CACHE_DIR="$TEST_TMP/cache"
export ATC_INSTALL_DIR="$TEST_TMP/bin"
# The tower has tests of its own; the rest read the plain lines, even run from a terminal.
export ATC_NO_ANIMATION=1
unset ATC_TUI
mkdir -p "$HOME"

# shellcheck source=../atc
source "$WRAPPER" # the guarded main does not run

FIXTURE_JSON="$(cat "$SCRIPT_DIR/fixtures/release.json")"

pass_count=0
fail_count=0

assert_eq() {
  local label="$1" expected="$2" actual="$3"
  if [[ "$expected" == "$actual" ]]; then
    echo "  PASS: $label"; pass_count=$((pass_count + 1))
  else
    echo "  FAIL: $label"; echo "    expected: $(printf '%q' "$expected")"; echo "    actual:   $(printf '%q' "$actual")"
    fail_count=$((fail_count + 1))
  fi
}

assert_contains() {
  local label="$1" needle="$2" haystack="$3"
  if [[ "$haystack" == *"$needle"* ]]; then
    echo "  PASS: $label"; pass_count=$((pass_count + 1))
  else
    echo "  FAIL: $label"; echo "    expected to contain: $needle"; echo "    in: $haystack"
    fail_count=$((fail_count + 1))
  fi
}

# Run in a subshell; pass when it exits non-zero (fail paths call exit).
assert_fails() {
  local label="$1"; shift
  local rc=0
  ("$@") >/dev/null 2>&1 || rc=$?
  if [[ "$rc" -ne 0 ]]; then
    echo "  PASS: $label (exit $rc)"; pass_count=$((pass_count + 1))
  else
    echo "  FAIL: $label (expected non-zero exit, got 0)"; fail_count=$((fail_count + 1))
  fi
}

assert_succeeds() {
  local label="$1"; shift
  local rc=0
  ("$@") >/dev/null 2>&1 || rc=$?
  if [[ "$rc" -eq 0 ]]; then
    echo "  PASS: $label"; pass_count=$((pass_count + 1))
  else
    echo "  FAIL: $label (exit $rc)"; fail_count=$((fail_count + 1))
  fi
}

# stderr of a command run in a subshell (for messages of fail paths).
stderr_of() {
  ("$@" 2>&1 >/dev/null) || true
}

# A curl stub that "downloads" a release asset by copying it from $ASSETS_DIR
# (set by each download test before use). Parses whatever flags the wrapper's
# real curl invocation passes, so it stays in step with one edit, not several.
fake_asset_curl() { # <flags> <url> -o <file>
  local url="" out=""
  while [[ $# -gt 0 ]]; do
    case "$1" in
      -o) out="$2"; shift 2 ;;
      http*) url="$1"; shift ;;
      *) shift ;;
    esac
  done
  cp "$ASSETS_DIR/$(basename "$url")" "$out"
}

APP_URL="https://github.com/lampepfl/atc/releases/download/v0.2.0/atc.jar"
LIB_URL="https://github.com/lampepfl/atc/releases/download/v0.2.0/atc-lib.jar"
APP_DIGEST="sha256:abcdef1234567890abcdef1234567890abcdef1234567890abcdef1234567890"
LIB_DIGEST="sha256:fedcba0987654321fedcba0987654321fedcba0987654321fedcba0987654321"

# Builds release metadata from the fixture (or a custom base JSON) with the given id, tag,
# and SHA-256 hex digests for atc.jar and atc-lib.jar.
make_release_json() { # $1 = id, $2 = tag, $3 = app digest hex, $4 = lib digest hex, [$5 = base json]
  local base="${5:-$FIXTURE_JSON}"
  printf '%s' "$base" \
    | sed -e "s/${APP_DIGEST#sha256:}/$3/" \
          -e "s/${LIB_DIGEST#sha256:}/$4/" \
          -e "s/\"id\": 12345678,/\"id\": $1,/" -e "s/v0\.2\.0/$2/g"
}

# Writes a parameterized mock `java` executable at $1.
# On `-version`, logs to $JAVA_VERSION_CALLS (if set) and prints $2 to stderr.
# Otherwise logs argv to $JAVA_CALLS (if set), runs optional extra body $3 (which may exit
# early for custom output), and prints argv one per line.
write_mock_java() { # $1 = path, $2 = version output, [$3 = extra body]
  local target="$1" version_output="$2" extra_body="${3:-}"
  mkdir -p "$(dirname "$target")"
  cat > "$target" <<EOF
#!/usr/bin/env bash
if [[ "\${1:-}" == "-version" ]]; then
  [[ -z "\${JAVA_VERSION_CALLS:-}" ]] || echo version >> "\$JAVA_VERSION_CALLS"
  printf '%s\n' $(printf '%q' "$version_output") >&2
  exit 0
fi
if [[ -n "\${JAVA_CALLS:-}" ]]; then
  printf '%s\n' "\$@" >> "\$JAVA_CALLS"
  echo '---' >> "\$JAVA_CALLS"
fi
${extra_body}
printf '%s\n' "\$@"
EOF
  chmod +x "$target"
}

# ---------------------------------------------------------------------------
echo "--- release metadata ---"

assert_eq "release id" "12345678" "$(extract_release_id "$FIXTURE_JSON")"
assert_eq "tag_name" "v0.2.0" "$(extract_release_field "$FIXTURE_JSON" tag_name)"
assert_eq "release key" "12345678|v0.2.0" "$(release_key_from_json "$FIXTURE_JSON")"
assert_eq "tag of key" "v0.2.0" "$(release_tag_of_key "12345678|v0.2.0")"
assert_fails "release key fails without tag" release_key_from_json '{"id": 1}'
# Minified JSON is one line, with the author's and the assets' ids on it too.
one_line_json="$(printf '%s' "$FIXTURE_JSON" | tr -d '\n')"
assert_eq "one-line JSON: grep takes the release id" "12345678" "$(extract_release_id "$one_line_json")"
assert_eq "one-line JSON: release key" "12345678|v0.2.0" "$(release_key_from_json "$one_line_json")"

# The grep fallback: order as printed (app first, then lib).
grep_assets="$(extract_assets_grep "$FIXTURE_JSON")"
assert_eq "grep: two lines" "2" "$(printf '%s\n' "$grep_assets" | wc -l | tr -d ' ')"
assert_eq "grep: app line" "$(printf 'atc.jar\t%s\t%s' "$APP_URL" "$APP_DIGEST")" "$(printf '%s\n' "$grep_assets" | sed -n 1p)"
assert_eq "grep: lib line" "$(printf 'atc-lib.jar\t%s\t%s' "$LIB_URL" "$LIB_DIGEST")" "$(printf '%s\n' "$grep_assets" | sed -n 2p)"
assert_fails "grep: fails when atc.jar is missing" extract_assets_grep "${FIXTURE_JSON//\"atc.jar\"/\"other.jar\"}"
assert_fails "grep: fails when atc-lib.jar is missing" extract_assets_grep "${FIXTURE_JSON//\"atc-lib.jar\"/\"other.jar\"}"

# The grep fallback must not need the digest (it may be absent).
no_digest_json="$(printf '%s' "$FIXTURE_JSON" | grep -v '"digest"')"
assert_eq "grep: empty digest when absent" "$(printf 'atc.jar\t%s\t' "$APP_URL")" "$(extract_assets_grep "$no_digest_json" | sed -n 1p)"

if command -v jq >/dev/null 2>&1; then
  jq_assets="$(extract_assets_jq "$FIXTURE_JSON")"
  assert_eq "jq: two lines" "2" "$(printf '%s\n' "$jq_assets" | wc -l | tr -d ' ')"
  assert_contains "jq: app line" "$(printf 'atc.jar\t%s\t%s' "$APP_URL" "$APP_DIGEST")" "$jq_assets"
  assert_contains "jq: lib line" "$(printf 'atc-lib.jar\t%s\t%s' "$LIB_URL" "$LIB_DIGEST")" "$jq_assets"
  assert_fails "jq: fails when atc.jar is missing" extract_assets_jq "${FIXTURE_JSON//\"atc.jar\"/\"other.jar\"}"
  assert_fails "jq: fails on invalid JSON" extract_assets_jq '{not json'
  # Both parsers agree, line order aside.
  assert_eq "jq and grep agree" "$(printf '%s\n' "$grep_assets" | sort)" "$(printf '%s\n' "$jq_assets" | sort)"
else
  echo "  SKIP: jq not installed"
fi

# ---------------------------------------------------------------------------
echo "--- startup update versions and eligibility ---"

assert_succeeds "new patch release" release_is_newer v1.2.4 v1.2.3
assert_succeeds "version comparison is numeric" release_is_newer v0.10.0 v0.9.9
assert_succeeds "new major release" release_is_newer 2.0.0 v1.99.99
assert_succeeds "version digits are decimal" release_is_newer v1.2.09 v1.2.08
assert_fails "same version with or without v is not newer" release_is_newer v1.2.3 1.2.3
assert_fails "older releases are not offered" release_is_newer v1.2.9 v1.3.0
assert_fails "unknown installed version is not upgraded automatically" release_is_newer v1.2.3 dev
assert_fails "prereleases are not offered" release_is_newer v2.0.0-RC1 v1.0.0
assert_fails "invalid release tags are ignored" release_is_newer $'v1.2.4\nother' v1.2.3

interactive_update_check() (
  update_terminal_available() { return 0; }
  should_check_update "$@"
)
assert_succeeds "interactive launch checks for updates" interactive_update_check
assert_succeeds "working directory and model flags still check" interactive_update_check -C /work -m model
assert_succeeds "option values are not mistaken for flags" interactive_update_check -m --version --output text
for flag in -p --prompt --prompt=hi -h --help -v --version --init --init-global; do
  assert_fails "startup skips $flag" interactive_update_check "$flag"
done
assert_fails "startup skips an incomplete option" interactive_update_check -C
assert_fails "startup skips an incomplete --output" interactive_update_check --output

echo "--- checkout launcher ---"

start_dir="$TEST_TMP/start"
checkout_tmp="$TEST_TMP/checkout-tmp"
mkdir -p "$start_dir" "$checkout_tmp"
write_mock_java "$start_dir/java" 'openjdk version "21.0.1" 2023-10-17' '
printf "arg=<%s>\n" "$@"
printf "loaded=<%s> kept=<%s> malformed=<%s> literal=<%s> commented=<%s> indented=<%s> exported=<%s> spaces=<%s> quoted=<%s> squoted=<%s>\n" \
  "${ATC_TEST_LOADED-}" "${ATC_TEST_KEPT-}" "${ATC_TEST_MALFORMED-}" "${ATC_TEST_LITERAL-}" \
  "${ATC_TEST_COMMENTED-}" "${ATC_TEST_INDENTED-}" "${ATC_TEST_EXPORTED-}" \
  "${ATC_TEST_SPACES-}" "${ATC_TEST_QUOTED-}" "${ATC_TEST_SQUOTED-}"
exit 0'
printf '%s\r\n' \
  '  # ATC_TEST_COMMENTED=nope' \
  'ATC_TEST_LOADED="from file"' \
  'ATC_TEST_KEPT=file' \
  'ATC_TEST_MALFORMED' \
  'ATC_TEST_LITERAL=$(must_stay_literal)' \
  '   ATC_TEST_INDENTED=yes' \
  '  export   ATC_TEST_EXPORTED=ok' \
  'ATC_TEST_SPACES=foo  bar  ' \
  'ATC_TEST_QUOTED="  keep  "' \
  "ATC_TEST_SQUOTED='  single  '" > "$start_dir/test.env"
# A checkout with a built distribution; start.sh runs it through the checkout's atc wrapper.
built_checkout="$TEST_TMP/built-checkout"
mkdir -p "$built_checkout/out/dist.dest"
cp "$REPO_ROOT/start.sh" "$REPO_ROOT/atc" "$built_checkout/"
echo app > "$built_checkout/out/dist.dest/atc.jar"
echo lib > "$built_checkout/out/dist.dest/atc-lib.jar"
start_output="$(env -i HOME="$TEST_TMP" PATH="$start_dir:$PATH" ATC_ENV_FILE="$start_dir/test.env" \
  ATC_SKIP_BUILD=1 ATC_STARTUP_CACHE=0 ATC_TEST_KEPT=exported /bin/sh "$built_checkout/start.sh" -p 'quoted "prompt"')"
assert_contains "start.sh reads CRLF and preserves exported values" \
  'loaded=<from file> kept=<exported> malformed=<> literal=<$(must_stay_literal)>' "$start_output"
assert_contains "start.sh handles leading-whitespace comments, indented exports, and preserves unquoted trailing spaces" \
  'commented=<> indented=<yes> exported=<ok> spaces=<foo  bar  > quoted=<  keep  > squoted=<  single  >' "$start_output"
assert_contains "start.sh preserves argument boundaries" 'arg=<quoted "prompt">' "$start_output"

# ATC_SKIP_BUILD=1 with missing jars fails with a clear message.
missing_jar_checkout="$TEST_TMP/missing-jar-checkout"
mkdir -p "$missing_jar_checkout"
cp "$REPO_ROOT/start.sh" "$REPO_ROOT/atc" "$missing_jar_checkout/"
rc=0
missing_err="$(env -i HOME="$TEST_TMP" PATH="$start_dir:$PATH" ATC_SKIP_BUILD=1 \
  /bin/sh "$missing_jar_checkout/start.sh" 2>&1 >/dev/null)" || rc=$?
assert_eq "start.sh exits non-zero when ATC_SKIP_BUILD=1 and jars are missing" "1" "$rc"
assert_contains "start.sh reports missing distribution clearly" "no distribution" "$missing_err"

# JAVA_TOOL_OPTIONS makes java print a "Picked up" line before its version.
write_mock_java "$start_dir/picked-up/java" \
  $'Picked up JAVA_TOOL_OPTIONS: -Dfoo=bar\nopenjdk version "24.0.1" 2025-04-15' \
  'printf "arg=<%s>\n" "$@"; exit 0'
start_output="$(env -i HOME="$TEST_TMP" PATH="$start_dir/picked-up:$PATH" ATC_SKIP_BUILD=1 \
  ATC_STARTUP_CACHE=0 /bin/sh "$built_checkout/start.sh")"
assert_contains "start.sh finds the version after a 'Picked up' line" 'arg=<--enable-native-access=ALL-UNNAMED>' "$start_output"

# A checkout whose mill stub builds the jars and records what it saw of the environment file.
fake_checkout="$TEST_TMP/fake-checkout"
mkdir -p "$fake_checkout/app/src" "$fake_checkout/app/test" "$fake_checkout/app/resources" \
  "$fake_checkout/lib/src"
cp "$REPO_ROOT/start.sh" "$REPO_ROOT/atc" "$fake_checkout/"
printf 'object build\n' > "$fake_checkout/build.mill"
printf 'object App\n' > "$fake_checkout/app/src/App.scala"
cat > "$fake_checkout/mill" <<'MILL'
#!/bin/sh
printf 'mill saw loaded=<%s>\n' "${ATC_TEST_LOADED-}" >> mill.log
mkdir -p out/dist.dest && echo app > out/dist.dest/atc.jar && echo lib > out/dist.dest/atc-lib.jar
MILL
chmod +x "$fake_checkout/mill"
fake_start() { # [env file]
  env -i HOME="$TEST_TMP" PATH="$start_dir:$PATH" ATC_ENV_FILE="${1:-$start_dir/test.env}" \
    ATC_STARTUP_CACHE=0 /bin/sh "$fake_checkout/start.sh" 2>/dev/null
}
builds() { wc -l < "$fake_checkout/mill.log" | tr -d ' '; }
start_output="$(fake_start)"
assert_eq "start.sh builds a missing distribution" "1" "$(builds)"
assert_eq "the build does not see the environment file" "mill saw loaded=<>" "$(cat "$fake_checkout/mill.log")"
assert_contains "ATC sees the environment file" "loaded=<from file>" "$start_output"
fake_start >/dev/null
assert_eq "an unchanged checkout is not rebuilt" "1" "$(builds)"
printf 'class Suite\n' > "$fake_checkout/app/test/Suite.scala"
touch -t 203001010000 "$fake_checkout/app/test/Suite.scala"
fake_start >/dev/null
assert_eq "a changed test does not rebuild the distribution" "1" "$(builds)"
touch -t 203001010000 "$fake_checkout/app/src/App.scala"
fake_start >/dev/null
assert_eq "a changed source rebuilds it" "2" "$(builds)"
printf 'ATC_SKIP_BUILD=1\n' > "$start_dir/skip.env"
fake_start "$start_dir/skip.env" >/dev/null
assert_eq "ATC_SKIP_BUILD from the environment file skips the build" "2" "$(builds)"

# The checkout's startup cache is keyed and trained with ATC_JAVA_OPTS and -Xmx, and left out
# when its directory cannot be written.
write_mock_java "$start_dir/java25/java" 'openjdk version "25.0.4" 2026-07-21 LTS' '
for a in "$@"; do
  case "$a" in -XX:AOTCacheOutput=*) printf "train=<%s>\n" "$*" >> "$TRAIN_LOG"; echo cache > "${a#*=}" ;; esac
done
printf "arg=<%s>\n" "$@"
exit 0'
fake_cache_start() {
  env -i HOME="$TEST_TMP" TMPDIR="$checkout_tmp" PATH="$start_dir/java25:$PATH" ATC_ENV_FILE="$start_dir/skip.env" \
    TRAIN_LOG="$TEST_TMP/train.log" ATC_JAVA_OPTS=-Dfoo=bar /bin/sh "$fake_checkout/start.sh" -Xmx4g 2>/dev/null
}
fake_startup="$fake_checkout/out/dist.dest/startup"
start_output="$(fake_cache_start)"
assert_contains "start.sh trains with ATC_JAVA_OPTS and -Xmx" "-Dfoo=bar -Xmx4g" "$(cat "$TEST_TMP/train.log")"
assert_contains "start.sh keys the cache by ATC_JAVA_OPTS" "-Dfoo=bar" "$(cat "$fake_startup/key.txt")"
assert_contains "start.sh keys the cache by -Xmx" "-Xmx4g" "$(cat "$fake_startup/key.txt")"
assert_contains "start.sh runs with the cache" "arg=<-XX:AOTCache=$fake_startup/atc.aot>" "$start_output"
rm -rf "$fake_startup"
chmod 555 "$fake_checkout/out/dist.dest"
if [[ ! -w "$fake_checkout/out/dist.dest" ]]; then
  rc=0
  start_output="$(fake_cache_start)" || rc=$?
  assert_eq "start.sh starts when the cache directory cannot be created" "0" "$rc"
  assert_eq "start.sh then runs without the cache" "" "$(printf '%s\n' "$start_output" | grep AOTCache || true)"
fi
chmod 755 "$fake_checkout/out/dist.dest"

# The flag that uses the cache stays one argument when the checkout's path has a space.
spaced_checkout="$TEST_TMP/spaced checkout"
mkdir -p "$spaced_checkout/out/dist.dest"
cp "$REPO_ROOT/start.sh" "$REPO_ROOT/atc" "$spaced_checkout/"
cp "$fake_checkout/out/dist.dest/atc.jar" "$fake_checkout/out/dist.dest/atc-lib.jar" "$spaced_checkout/out/dist.dest/"
start_output="$(env -i HOME="$TEST_TMP" TMPDIR="$checkout_tmp" PATH="$start_dir/java25:$PATH" ATC_ENV_FILE="$start_dir/skip.env" \
  TRAIN_LOG="$TEST_TMP/train.log" /bin/sh "$spaced_checkout/start.sh" 2>/dev/null)"
assert_contains "start.sh passes a cache path with a space as one argument" \
  "arg=<-XX:AOTCache=$spaced_checkout/out/dist.dest/startup/atc.aot>" "$start_output"

echo "--- java version ---"

assert_eq "JDK 21" "21" "$(java_major_from_line 'openjdk version "21.0.1" 2023-10-17')"
assert_eq "JDK 17 short" "17" "$(java_major_from_line 'openjdk version "17" 2021-09-14')"
assert_eq "JDK 17.0.2" "17" "$(java_major_from_line 'openjdk version "17.0.2" 2022-01-18')"
assert_eq "legacy 1.8" "8" "$(java_major_from_line 'java version "1.8.0_292"')"
assert_fails "unparseable" java_major_from_line 'something weird'
picked_up_major() (
  java() { printf '%s\n' 'Picked up JAVA_TOOL_OPTIONS: -Dfoo=bar' 'openjdk version "24.0.1" 2025-04-15' >&2; }
  ensure_java
  printf '%s %s' "$JAVA_MAJOR" "${VERSIONED_JVM_OPTS[*]}"
)
assert_eq "the version line follows a 'Picked up' line" \
  "24 --sun-misc-unsafe-memory-access=allow --enable-native-access=ALL-UNNAMED" "$(picked_up_major)"

# ---------------------------------------------------------------------------
echo "--- checksums ---"

if have_sha256_tool; then
  sample="$TEST_TMP/sample.jar"
  printf 'hello atc\n' > "$sample"
  sample_hex="$(sha256_of "$sample")"
  assert_succeeds "matching digest verifies" verify_jar "$sample" "sha256:${sample_hex}"
  assert_succeeds "uppercase hexadecimal digest verifies" verify_jar "$sample" \
    "sha256:$(printf '%s' "$sample_hex" | tr 'a-f' 'A-F')"
  assert_fails "mismatching digest fails" verify_jar "$sample" "sha256:$(printf '0%.0s' $(seq 1 64))"
  assert_fails "empty digest fails closed" verify_jar "$sample" ""
  assert_fails "unknown digest format fails" verify_jar "$sample" "md5:abc"
  assert_contains "mismatch message names the file" "Checksum mismatch for sample.jar" \
    "$(stderr_of verify_jar "$sample" "sha256:$(printf '0%.0s' $(seq 1 64))")"

  # cached_jars_match_digests reads jars from CACHE_DIR
  mkdir -p "$CACHE_DIR"
  printf 'app\n' > "$APP_JAR"
  printf 'lib\n' > "$LIB_JAR"
  good_info="$(printf 'atc.jar\t%s\tsha256:%s\natc-lib.jar\t%s\tsha256:%s\n' \
    "$APP_URL" "$(sha256_of "$APP_JAR")" "$LIB_URL" "$(sha256_of "$LIB_JAR")")"
  bad_info="$(printf 'atc.jar\t%s\tsha256:%s\natc-lib.jar\t%s\tsha256:%s\n' \
    "$APP_URL" "$(sha256_of "$LIB_JAR")" "$LIB_URL" "$(sha256_of "$LIB_JAR")")"
  partial_info="$(printf 'atc.jar\t%s\t\natc-lib.jar\t%s\tsha256:%s\n' "$APP_URL" "$LIB_URL" "$(sha256_of "$LIB_JAR")")"
  assert_succeeds "cache matches its digests" cached_jars_match_digests "$good_info"
  upper_info="$(printf '%s' "$good_info" | awk -F '\t' 'BEGIN { OFS="\t" } { sub(/^sha256:/, "", $3); $3="sha256:" toupper($3); print }')"
  assert_succeeds "cache accepts uppercase hexadecimal digests" cached_jars_match_digests "$upper_info"
  assert_fails "cache with a changed jar does not match" cached_jars_match_digests "$bad_info"
  assert_fails "an asset without a digest makes the cache untrusted (fail closed)" cached_jars_match_digests "$partial_info"
  rm -f "$APP_JAR"
  assert_fails "missing cached jar does not match" cached_jars_match_digests "$good_info"
  rm -rf "$CACHE_DIR"
else
  echo "  SKIP: no sha256 tool"
fi

# Without any sha256 tool the cache cannot be verified: 'cannot verify' (exit 2),
# not 'verified', so the caller keeps a matching install rather than deleting it.
no_sha256_cache() {
  have_sha256_tool() { return 1; }
  cached_jars_match_digests "atc.jar	x	sha256:whatever"
  [[ $? -eq 2 ]]
}
assert_succeeds "no sha256 tool: cache is 'cannot verify' (exit 2)" no_sha256_cache

# ---------------------------------------------------------------------------
echo "--- cache marker ---"

assert_fails "no cache: no match" cached_release_matches "12345678|v0.2.0"
mkdir -p "$CACHE_DIR"
printf 'app\n' > "$APP_JAR"
printf 'lib\n' > "$LIB_JAR"
assert_fails "jars but no marker: no match" cached_release_matches "12345678|v0.2.0"
printf '12345678|v0.2.0\n' > "$RELEASE_MARKER"
assert_succeeds "same release: match" cached_release_matches "12345678|v0.2.0"
assert_fails "other release: no match" cached_release_matches "12345679|v0.3.0"
rm -f "$LIB_JAR"
assert_fails "missing lib jar: no match" cached_release_matches "12345678|v0.2.0"
rm -rf "$CACHE_DIR"

# ---------------------------------------------------------------------------
echo "--- PATH snippet ---"

snippet="$(path_snippet)"
assert_contains "snippet has begin marker" "$PATH_MARKER_BEGIN" "$snippet"
assert_contains "snippet has end marker" "$PATH_MARKER_END" "$snippet"
assert_contains "snippet exports the install directory" "export PATH=$ATC_INSTALL_DIR:\"\$PATH\"" "$snippet"
# The snippet quotes the directory for sh and adds it once.
spaced_snippet="$(INSTALL_DIR="$TEST_TMP/my bin" path_snippet)"
assert_eq "snippet quotes a directory with a space" "$TEST_TMP/my bin:/usr/bin:/bin" \
  "$(env -i PATH=/usr/bin:/bin /bin/sh -c "$spaced_snippet"$'\n'"$spaced_snippet"$'\necho "$PATH"')"
assert_contains "zsh profile candidates" ".zshrc" "$(SHELL=/bin/zsh profile_candidates)"
assert_contains "bash profile candidates" ".bashrc" "$(SHELL=/bin/bash profile_candidates)"
assert_contains "other shells use .profile" ".profile" "$(SHELL=/bin/sh profile_candidates)"
# Runs setup's PATH step as `atc setup` does, with errexit.
setup_path() { env SHELL="$1" bash -c "source '$WRAPPER'; update_profile_path" 2>&1; }

profile="$HOME/.zshrc"
printf '# my zshrc\n' > "$profile"
(SHELL=/bin/zsh update_profile_path >/dev/null)
assert_contains "setup appends the snippet" "$PATH_MARKER_BEGIN" "$(cat "$profile")"
(SHELL=/bin/zsh update_profile_path >/dev/null)
assert_eq "second setup does not duplicate it" "1" "$(grep -c -F "$PATH_MARKER_BEGIN" "$profile")"
assert_contains "a configured profile is reported" "is already on PATH" "$(setup_path /bin/zsh)"
(SHELL=/bin/zsh remove_profile_path >/dev/null)
assert_eq "uninstall restores the profile" "# my zshrc" "$(cat "$profile")"
rm -f "$profile"

out="$(setup_path /bin/zsh)"
assert_contains "setup creates ~/.zshrc when zsh has no rc file" "$PATH_MARKER_BEGIN" "$(cat "$profile" 2>/dev/null)"
assert_contains "the created file is reported" "Updated $profile" "$out"
assert_eq "a created file is not 'already' configured" "" "$(printf '%s\n' "$out" | grep already || true)"
assert_fails "only the first rc file is created" test -e "$HOME/.zprofile"
rm -f "$profile"

if [[ "$(id -u)" != 0 ]]; then
  printf '# my zshrc\n\n%s\n' "$(path_snippet)" > "$profile"
  printf '# my zprofile\n\n%s\n' "$(path_snippet)" > "$HOME/.zprofile"
  chmod 444 "$profile"
  out="$(env SHELL=/bin/zsh bash -c "source '$WRAPPER'; remove_profile_path" 2>&1)"
  assert_contains "uninstall warns about an rc file it cannot write" "cannot write $profile" "$out"
  assert_eq "and still cleans the next one" "# my zprofile" "$(cat "$HOME/.zprofile")"
  chmod 644 "$profile"
  rm -f "$profile" "$HOME/.zprofile"
fi

printf '# my zprofile\n\n%s\n' "$(path_snippet)" > "$HOME/.zprofile"
(SHELL=/bin/bash remove_profile_path >/dev/null)
assert_eq "uninstall cleans zsh's files after a switch to bash" "# my zprofile" "$(cat "$HOME/.zprofile")"
rm -f "$HOME/.zprofile"

out="$(setup_path /usr/local/bin/fish)"
assert_contains "fish gets the command to run" "fish_add_path $ATC_INSTALL_DIR" "$out"
assert_fails "fish: no profile is written" test -e "$HOME/.profile"

printf '# read-only\n' > "$HOME/.zshrc"
printf '# writable\n' > "$HOME/.zprofile"
chmod 444 "$HOME/.zshrc"
if [[ ! -w "$HOME/.zshrc" ]]; then
  rc=0
  out="$(setup_path /bin/zsh)" || rc=$?
  assert_eq "an unwritable rc file does not stop setup" "0" "$rc"
  assert_contains "an unwritable rc file is a warning" "Warning: could not write $HOME/.zshrc" "$out"
  assert_eq "an unwritable rc file is not reported updated" "" "$(printf '%s\n' "$out" | grep "Updated $HOME/.zshrc" || true)"
  assert_contains "the other rc file is still updated" "$PATH_MARKER_BEGIN" "$(cat "$HOME/.zprofile")"
else
  echo "  SKIP: running as a user who can write read-only files"
fi
chmod 644 "$HOME/.zshrc"
rm -f "$HOME/.zshrc" "$HOME/.zprofile"

# Atomic rc updates preserve symlinks (updating through the target), keep permissions, and
# leave no temp files behind.
dotfiles_dir="$TEST_TMP/dotfiles"
mkdir -p "$dotfiles_dir" "$HOME/dots"
printf '# linked zshrc\n' > "$dotfiles_dir/zshrc"
chmod 640 "$dotfiles_dir/zshrc"
ln -s "$dotfiles_dir/zshrc" "$HOME/.zshrc"
(SHELL=/bin/zsh update_profile_path >/dev/null)
assert_succeeds "atomic update preserves rc symlink" test -L "$HOME/.zshrc"
assert_eq "atomic update keeps symlink target path" "$dotfiles_dir/zshrc" "$(readlink "$HOME/.zshrc")"
assert_contains "atomic update writes through to symlink target" "$PATH_MARKER_BEGIN" "$(cat "$dotfiles_dir/zshrc")"
rc_perms="$(stat -c %a "$dotfiles_dir/zshrc" 2>/dev/null || stat -f %Lp "$dotfiles_dir/zshrc")"
assert_eq "atomic update preserves rc file permissions" "640" "$rc_perms"
assert_eq "atomic update leaves no temp files in target dir" "" "$(ls -a "$dotfiles_dir" | grep '^\.atc\.' || true)"
(SHELL=/bin/zsh remove_profile_path >/dev/null)
assert_succeeds "atomic remove preserves rc symlink" test -L "$HOME/.zshrc"
assert_eq "atomic remove restores symlink target content" "# linked zshrc" "$(cat "$dotfiles_dir/zshrc")"
rc_perms="$(stat -c %a "$dotfiles_dir/zshrc" 2>/dev/null || stat -f %Lp "$dotfiles_dir/zshrc")"
assert_eq "atomic remove preserves rc file permissions" "640" "$rc_perms"
assert_eq "atomic remove leaves no temp files in target dir" "" "$(ls -a "$dotfiles_dir" | grep '^\.atc\.' || true)"
rm -f "$HOME/.zshrc"

# Relative symlinks are resolved against the symlink's directory.
printf '# relative bashrc\n' > "$HOME/dots/bashrc"
ln -s "dots/bashrc" "$HOME/.bashrc"
(SHELL=/bin/bash update_profile_path >/dev/null)
assert_succeeds "atomic update preserves relative rc symlink" test -L "$HOME/.bashrc"
assert_contains "atomic update writes through relative symlink" "$PATH_MARKER_BEGIN" "$(cat "$HOME/dots/bashrc")"
(SHELL=/bin/bash remove_profile_path >/dev/null)
assert_succeeds "atomic remove preserves relative rc symlink" test -L "$HOME/.bashrc"
assert_eq "atomic remove restores relative symlink target" "# relative bashrc" "$(cat "$HOME/dots/bashrc")"
if [[ "$(id -u)" != 0 ]]; then
  printf '# readonly target\n\n%s\n' "$(path_snippet)" > "$HOME/dots/bashrc"
  chmod 444 "$HOME/dots/bashrc"
  out="$(env SHELL=/bin/bash bash -c "source '$WRAPPER'; remove_profile_path" 2>&1)"
  assert_contains "atomic remove refuses read-only symlink target" "cannot write $HOME/.bashrc" "$out"
  assert_succeeds "refused symlink target leaves symlink intact" test -L "$HOME/.bashrc"
  chmod 644 "$HOME/dots/bashrc"
fi
rm -rf "$HOME/.bashrc" "$HOME/dots" "$dotfiles_dir"

# ---------------------------------------------------------------------------
echo "--- locations ---"

assert_eq "jars default to ~/.atc/jars" "/h/.atc/jars" \
  "$(env -u ATC_CACHE_DIR HOME=/h bash -c "source '$WRAPPER'; printf '%s' \"\$CACHE_DIR\"")"
assert_eq "wrapper defaults to ~/.local/bin/atc" "/h/.local/bin/atc" \
  "$(env -u ATC_INSTALL_DIR HOME=/h bash -c "source '$WRAPPER'; printf '%s' \"\$INSTALL_PATH\"")"

# Uninstall with the default layout removes ~/.atc/jars but keeps the config
# and keys that live beside it.
(
  export ATC_CACHE_DIR="$HOME/.atc/jars"
  source "$WRAPPER"
  mkdir -p "$CACHE_DIR" "$INSTALL_DIR"
  printf 'app\n' > "$APP_JAR"
  printf '{}\n' > "$HOME/.atc/config.json"
  printf 'KEY=x\n' > "$HOME/.atc/keys.properties"
  printf '#!/bin/sh\n' > "$INSTALL_PATH"
  mkdir -p "$STARTUP_CACHE_DIR"
  printf 'cache\n' > "$STARTUP_CACHE_DIR/atc.aot"
  printf 'key\n' > "$STARTUP_CACHE_KEY"
  touch "$CACHE_DIR/self-check"
  cmd_uninstall >/dev/null
  [[ ! -e "$CACHE_DIR" && ! -e "$INSTALL_PATH" && -f "$HOME/.atc/config.json" && -f "$HOME/.atc/keys.properties" ]]
) && echo "  PASS: uninstall removes ~/.atc/jars and keeps config.json/keys.properties" && pass_count=$((pass_count + 1)) \
  || { echo "  FAIL: uninstall removes ~/.atc/jars and keeps config.json/keys.properties"; fail_count=$((fail_count + 1)); }
rm -rf "$HOME/.atc"

# ---------------------------------------------------------------------------
echo "--- dispatch ---"

assert_contains "help prints usage" "atc setup" "$(main help)"
assert_contains "--help prints wrapper usage" "atc self update" "$(main --help)"
assert_contains "self help" "atc self uninstall" "$(main self)"
assert_fails "unknown command fails" main bogus
assert_contains "unknown command names it" "Unknown command: bogus" "$(stderr_of main bogus)"
assert_fails "unknown self command fails" main self bogus
assert_fails "setup rejects extra arguments" main setup extra
assert_fails "update rejects extra arguments" main update extra
assert_fails "self update rejects extra arguments" main self update extra

# Running without cached jars: every run form fails with the setup hint,
# before Java is even looked for.
assert_fails "run without jars fails" main run
assert_fails "bare invocation without jars fails" main
assert_fails "flags without jars fail" main -C "$TEST_TMP"
assert_contains "run hint mentions setup" "Run 'atc setup'" "$(stderr_of main -C "$TEST_TMP")"

# With jars cached, `atc <args>` execs java with the lib classpath and the args.
dispatch_bin="$TEST_TMP/dispatch-bin"
mkdir -p "$CACHE_DIR"
printf 'app\n' > "$APP_JAR"
printf 'lib\n' > "$LIB_JAR"
write_mock_java "$dispatch_bin/java" 'openjdk version "21.0.4" 2024-07-16 LTS'
run_out="$(PATH="$dispatch_bin:$PATH" main -C /work -p 'hi there')"
assert_contains "run passes the lib classpath" "-Datc.lib.classpath=$LIB_JAR" "$run_out"
assert_contains "run uses the app jar" "$APP_JAR" "$run_out"
assert_contains "run forwards flags" $'-C\n/work\n-p\nhi there' "$run_out"
run_out="$(PATH="$dispatch_bin:$PATH" main run --version)"
assert_contains "run subcommand forwards flags" "--version" "$run_out"
DEFAULT_FLAGS=$'-Xms256m\n-Xmx2g\n-Xss4m\n-XX:-UsePerfData'
run_out="$(PATH="$dispatch_bin:$PATH" ATC_JAVA_OPTS="-Xmx3g -Dfoo=bar" main)"
assert_contains "ATC_JAVA_OPTS is applied after the JVM defaults" "$DEFAULT_FLAGS"$'\n-Xmx3g\n-Dfoo=bar' "$run_out"
# The options are words, not patterns: a file of the directory atc starts in is not one of them.
glob_dir="$TEST_TMP/glob-dir"
mkdir -p "$glob_dir"
: > "$glob_dir/-Xlog:gc:file=planted.log"
run_out="$(cd "$glob_dir" && PATH="$dispatch_bin:$PATH" ATC_JAVA_OPTS="-Xlog:gc*" main)"
assert_contains "ATC_JAVA_OPTS is not matched against file names" $'\n-Xlog:gc*\n' "$run_out"
case "$run_out" in *planted.log*) fail_now=1 ;; *) fail_now=0 ;; esac
assert_eq "a file named like an option is not passed to java" "0" "$fail_now"

# -Xmx/-Xms among the arguments go to java, in order, and are not forwarded to ATC.
run_out="$(PATH="$dispatch_bin:$PATH" main -Xmx4g -C /work -Xms512m)"
assert_contains "-Xmx/-Xms go to java after the defaults, before the app flags" \
  "$DEFAULT_FLAGS"$'\n-Xmx4g\n-Xms512m\n-Dfile.encoding=UTF-8' "$run_out"
assert_contains "-Xmx/-Xms keep the other flags" $'-jar\n'"$APP_JAR"$'\n-C\n/work' "$run_out"
run_out="$(PATH="$dispatch_bin:$PATH" main run --version -Xmx512m)"
assert_contains "run subcommand takes -Xmx after other flags" $'-Xmx512m\n-Dfile.encoding=UTF-8' "$run_out"
assert_contains "run subcommand keeps the other flags" "--version" "$run_out"
run_out="$(PATH="$dispatch_bin:$PATH" ATC_JAVA_OPTS="-Xmx3g" main -Xmx4g)"
assert_contains "-Xmx comes after the defaults and ATC_JAVA_OPTS" "$DEFAULT_FLAGS"$'\n-Xmx3g\n-Xmx4g' "$run_out"
run_out="$(PATH="$dispatch_bin:$PATH" main)"
assert_eq "no heap flag leaves only the defaults" $'-Xms256m\n-Xmx2g\n-Xss4m' "$(printf '%s\n' "$run_out" | grep -- '-X[ms]' || true)"
# The value of an ATC option is never taken for a heap flag, however it starts.
run_out="$(PATH="$dispatch_bin:$PATH" main -p '-Xmx is not a flag here' -C -Xms512m --mode -Xmx)"
assert_contains "option values starting with -Xm are forwarded to ATC" \
  $'-p\n-Xmx is not a flag here\n-C\n-Xms512m\n--mode\n-Xmx' "$run_out"
assert_contains "option values starting with -Xm do not reach java" "$DEFAULT_FLAGS"$'\n-Dfile.encoding=UTF-8' "$run_out"
for bad in -Xmx -Xmxlots -Xms4gg -Xmx=4g; do
  assert_fails "$bad is refused" env PATH="$dispatch_bin:$PATH" bash -c "source '$WRAPPER'; main $bad -C /work"
  assert_contains "$bad message" "Invalid JVM heap size '$bad'" \
    "$(env PATH="$dispatch_bin:$PATH" bash -c "source '$WRAPPER'; main $bad -C /work" 2>&1 >/dev/null || true)"
done

# ---------------------------------------------------------------------------
echo "--- startup cache: AOT cache (Java 25+) / CDS archive (Java 21-24), keyed by jars + JDK ---"

# A java mock that reports the given version, logs every invocation to $JAVA_CALLS (and
# every `-version` probe to $JAVA_VERSION_CALLS), and creates the cache file named by the
# creating flag (unless told not to).
cache_bin="$TEST_TMP/startup-cache-bin"
STARTUP_TMP="$TEST_TMP/startup-tmp"
mkdir -p "$STARTUP_TMP"
mock_java() { # $1 = version line, $2 = creates|fails
  local create_body=""
  if [[ "$2" == creates ]]; then
    create_body='for a in "$@"; do
  case "$a" in -XX:AOTCacheOutput=*|-XX:ArchiveClassesAtExit=*) echo cache > "${a#*=}" ;; esac
done'
  fi
  write_mock_java "$cache_bin/java" "$1"$'\nOpenJDK Runtime Environment (build test)' "$create_body"
}
export JAVA_CALLS="$TEST_TMP/java-calls.log"
export JAVA_VERSION_CALLS="$TEST_TMP/java-version-calls.log"
java_calls() { grep -c '^---$' "$JAVA_CALLS" 2>/dev/null || echo 0; }
version_probes() { grep -c '^version$' "$JAVA_VERSION_CALLS" 2>/dev/null || echo 0; }
reset_java_calls() { : > "$JAVA_CALLS"; : > "$JAVA_VERSION_CALLS"; }
STARTUP_DIR="$CACHE_DIR/startup"
rm -rf "$STARTUP_DIR"

reset_java_calls
mock_java 'openjdk version "25.0.4" 2026-07-21 LTS' creates
run_err="$(TMPDIR="$STARTUP_TMP" PATH="$cache_bin:$PATH" bash -c "source '$WRAPPER'; main -C /work" 2>&1 >/dev/null)"
assert_contains "first run announces the cache build" "preparing the JVM startup cache" "$run_err"
assert_eq "first run = training run + real run" "2" "$(java_calls)"
training="$(awk 'BEGIN{RS="---\n"} NR==1' "$JAVA_CALLS")"
assert_contains "training run creates the AOT cache" "-XX:AOTCacheOutput=$STARTUP_DIR/atc.aot" "$training"
assert_contains "training run is one echo-model prompt turn" $'-p\nrun: 1 + 1' "$training"
assert_contains "training run uses the JVM defaults" "$DEFAULT_FLAGS"$'\n--sun-misc-unsafe-memory-access=allow\n--enable-native-access=ALL-UNNAMED' "$training"
assert_contains "training run uses a throwaway config and cwd" "/train.json" "$training"
assert_contains "training run uses a throwaway user.home" "-Duser.home=$STARTUP_TMP/atc-startup-cache." "$training"
real="$(awk 'BEGIN{RS="---\n"} NR==2' "$JAVA_CALLS")"
assert_contains "real run uses the AOT cache after the defaults" \
  "$DEFAULT_FLAGS"$'\n--sun-misc-unsafe-memory-access=allow\n--enable-native-access=ALL-UNNAMED\n-XX:AOTCache='"$STARTUP_DIR/atc.aot"$'\n-Dfile.encoding' "$real"
assert_contains "real run keeps the app flags" $'-C\n/work' "$real"
assert_eq "training left no throwaway config behind" "" "$(ls "$STARTUP_TMP" | grep 'atc-startup-cache' || true)"
assert_contains "key records the JDK" 'openjdk version "25.0.4"' "$(cat "$STARTUP_DIR/key.txt")"
assert_contains "key records the JVM options" '--sun-misc-unsafe-memory-access=allow --enable-native-access=ALL-UNNAMED' "$(cat "$STARTUP_DIR/key.txt")"

reset_java_calls
(TMPDIR="$STARTUP_TMP" PATH="$cache_bin:$PATH" main) >/dev/null 2>&1
assert_eq "second run reuses the cache" "1" "$(java_calls)"
# Reading the Java version starts a JVM, which is most of what the cache saves: read it once.
assert_eq "a cached run probes the Java version once" "1" "$(version_probes)"

reset_java_calls
run_out="$(TMPDIR="$STARTUP_TMP" PATH="$cache_bin:$PATH" ATC_JAVA_OPTS="-Dfoo=bar" main -Xmx4g 2>/dev/null)"
# The JVM prints errors for a cache built with another GC or heap size, so other options rebuild it.
assert_eq "other JVM options rebuild the cache" "2" "$(java_calls)"
training="$(awk 'BEGIN{RS="---\n"} NR==1' "$JAVA_CALLS")"
assert_contains "training run uses ATC_JAVA_OPTS and -Xmx after the creating flag" \
  "-XX:AOTCacheOutput=$STARTUP_DIR/atc.aot"$'\n-Dfoo=bar\n-Xmx4g\n-Dfile.encoding' "$training"
assert_contains "key records ATC_JAVA_OPTS and -Xmx" $'-Dfoo=bar\n-Xmx4g' "$(cat "$STARTUP_DIR/key.txt")"
# The options may hold a proxy password or a token.
assert_eq "the key file is readable by its owner only" "-rw-------" "$(ls -l "$STARTUP_DIR/key.txt" | cut -c1-10)"
assert_contains "cache flag precedes ATC_JAVA_OPTS and the command line" $'-XX:AOTCache='"$STARTUP_DIR/atc.aot"$'\n-Dfoo=bar\n-Xmx4g' "$run_out"

reset_java_calls
(TMPDIR="$STARTUP_TMP" PATH="$cache_bin:$PATH" ATC_JAVA_OPTS="-Dfoo=bar" main -Xmx4g) >/dev/null 2>&1
assert_eq "the same options reuse the cache" "1" "$(java_calls)"

reset_java_calls
touch -t 203501010000 "$APP_JAR"
(TMPDIR="$STARTUP_TMP" PATH="$cache_bin:$PATH" main) >/dev/null 2>&1
assert_eq "a newer jar rebuilds the cache" "2" "$(java_calls)"

reset_java_calls
(TMPDIR="$STARTUP_TMP" PATH="$cache_bin:$PATH" main) >/dev/null 2>&1
assert_eq "a future-dated jar does not rebuild it again" "1" "$(java_calls)"

reset_java_calls
mock_java 'openjdk version "25.0.5" 2026-10-21 LTS' creates
(TMPDIR="$STARTUP_TMP" PATH="$cache_bin:$PATH" main) >/dev/null 2>&1
assert_eq "a different JDK rebuilds the cache" "2" "$(java_calls)"

reset_java_calls
run_out="$(TMPDIR="$STARTUP_TMP" PATH="$cache_bin:$PATH" ATC_STARTUP_CACHE=0 main)"
assert_eq "ATC_STARTUP_CACHE=0 runs without the cache" "" "$(printf '%s\n' "$run_out" | grep -- 'AOTCache' || true)"
assert_eq "ATC_STARTUP_CACHE=0 does not train" "1" "$(java_calls)"

reset_java_calls
rm -rf "$STARTUP_DIR"
mock_java 'openjdk version "21.0.4" 2024-07-16 LTS' creates
run_out="$(TMPDIR="$STARTUP_TMP" PATH="$cache_bin:$PATH" main)"
assert_contains "Java 21 trains a CDS archive" "-XX:ArchiveClassesAtExit=$STARTUP_DIR/atc.jsa" "$(awk 'BEGIN{RS="---\n"} NR==1' "$JAVA_CALLS")"
assert_contains "Java 21 runs with the CDS archive" "-XX:SharedArchiveFile=$STARTUP_DIR/atc.jsa" "$run_out"
assert_eq "Java 21 gets no Unsafe opt-in (Java 23+ only)" "" "$(printf '%s\n' "$run_out" | grep -- 'sun-misc-unsafe' || true)"
assert_eq "Java 21 gets no native-access opt-in (Java 24+ only)" "" "$(printf '%s\n' "$run_out" | grep -- 'enable-native-access' || true)"

java17_bin="$TEST_TMP/java17-bin"
write_mock_java "$java17_bin/java" 'openjdk version "17.0.2" 2022-01-18'
assert_fails "Java 17 is refused" env PATH="$java17_bin:$PATH" bash -c "source '$WRAPPER'; main"
assert_contains "Java 17 message" "Java 21+ is required. Found Java 17" \
  "$(env PATH="$java17_bin:$PATH" bash -c "source '$WRAPPER'; main" 2>&1 >/dev/null || true)"

reset_java_calls
rm -rf "$STARTUP_DIR"
mock_java 'openjdk version "25.0.4" 2026-07-21 LTS' fails
run_err="$(TMPDIR="$STARTUP_TMP" PATH="$cache_bin:$PATH" bash -c "source '$WRAPPER'; main" 2>&1 >/dev/null)"
assert_contains "a failed build is reported" "could not build the startup cache" "$run_err"
assert_eq "a failed build ran training + real run" "2" "$(java_calls)"
reset_java_calls
run_out="$(TMPDIR="$STARTUP_TMP" PATH="$cache_bin:$PATH" main)"
assert_eq "a failed build runs without the cache" "" "$(printf '%s\n' "$run_out" | grep -- 'AOTCache' || true)"
assert_eq "a failed build is not retried until the key changes" "1" "$(java_calls)"
rm -rf "$STARTUP_DIR"

# The cache is an optimisation: a cache directory that cannot be written leaves it out.
reset_java_calls
mock_java 'openjdk version "25.0.4" 2026-07-21 LTS' creates
chmod 555 "$CACHE_DIR"
if [[ ! -w "$CACHE_DIR" ]]; then
  rc=0
  run_out="$(TMPDIR="$STARTUP_TMP" PATH="$cache_bin:$PATH" bash -c "source '$WRAPPER'; main" 2>&1)" || rc=$?
  assert_eq "an unwritable cache directory does not stop the start" "0" "$rc"
  assert_eq "an unwritable cache directory means no training run" "1" "$(java_calls)"
  assert_eq "an unwritable cache directory runs without the cache, quietly" "" \
    "$(printf '%s\n' "$run_out" | grep -- 'AOTCache\|startup cache\|ermission' || true)"
else
  echo "  SKIP: running as a user who can write read-only directories"
fi
chmod 755 "$CACHE_DIR"

# An interrupted training run removes its throwaway directory.
interrupt_bin="$TEST_TMP/interrupt-bin"
write_mock_java "$interrupt_bin/java" 'openjdk version "25.0.4" 2026-07-21 LTS' \
  'for a in "$@"; do [[ "$a" != -XX:AOTCacheOutput=* ]] || kill -TERM "$PPID"; done; exit 0'
mkdir -p "$TEST_TMP/train-tmp"
rc=0
env PATH="$interrupt_bin:$PATH" TMPDIR="$TEST_TMP/train-tmp" bash -c "source '$WRAPPER'; main" >/dev/null 2>&1 || rc=$?
assert_eq "an interrupted training run stops the start" "130" "$rc"
assert_eq "an interrupted training run leaves no throwaway directory" "" "$(ls "$TEST_TMP/train-tmp")"
rm -rf "$STARTUP_DIR"

java11_bin="$TEST_TMP/java11-bin"
write_mock_java "$java11_bin/java" 'openjdk version "11.0.2" 2019-01-15'
assert_fails "old Java is refused" env PATH="$java11_bin:$PATH" bash -c "source '$WRAPPER'; main"
assert_contains "old Java message" "Java 21+ is required. Found Java 11" \
  "$(env PATH="$java11_bin:$PATH" bash -c "source '$WRAPPER'; main" 2>&1 >/dev/null || true)"
unset JAVA_CALLS JAVA_VERSION_CALLS

# ---------------------------------------------------------------------------
echo "--- dev: a checkout's local build in place of the release ---"

dev_bin="$TEST_TMP/dev-bin"
write_mock_java "$dev_bin/java" 'openjdk version "21.0.4" 2024-07-16 LTS'

CHECKOUT="$TEST_TMP/checkout"
DIST="$CHECKOUT/out/dist.dest"
mkdir -p "$CHECKOUT/app/src" "$CHECKOUT/lib/src" "$DIST"
printf 'object build\n' > "$CHECKOUT/build.mill"
rm -rf "$CACHE_DIR"

assert_contains "help mentions dev" "atc dev <checkout>" "$(main help)"
assert_fails "dev without a path fails" main dev
assert_contains "dev without a path says what it needs" "atc dev <checkout>" "$(stderr_of main dev)"
assert_fails "dev rejects extra arguments" main dev "$CHECKOUT" extra
assert_fails "dev rejects a missing directory" main dev "$TEST_TMP/nope"
assert_fails "dev needs a build" main dev "$CHECKOUT"
assert_contains "missing build names the dist dir" "no local build in $DIST" "$(stderr_of main dev "$CHECKOUT")"
assert_fails "dev without a build leaves no cache behind" test -e "$CACHE_DIR"

printf 'dev app\n' > "$DIST/atc.jar"
printf 'dev lib\n' > "$DIST/atc-lib.jar"
out="$(cd "$TEST_TMP" && main dev "$CHECKOUT")"
assert_contains "dev says what it installed" "Installed the local build from $DIST" "$out"
assert_eq "dev copies the app jar" "dev app" "$(cat "$APP_JAR")"
assert_eq "dev copies the lib jar" "dev lib" "$(cat "$LIB_JAR")"
assert_eq "dev marks the cache with the checkout" "dev|$CHECKOUT" "$(cat "$RELEASE_MARKER")"
assert_eq "dev_source reads the marker" "$CHECKOUT" "$(dev_source)"
(cd "$CHECKOUT" && main dev . >/dev/null)
assert_eq "a relative path is stored absolute" "dev|$CHECKOUT" "$(cat "$RELEASE_MARKER")"

run_out="$(PATH="$dev_bin:$PATH" main -C /work 2>/dev/null)"
assert_contains "atc runs the copied jars" $'-jar\n'"$APP_JAR" "$run_out"
assert_contains "atc says it runs a local build" "running the local build from $CHECKOUT" "$(PATH="$dev_bin:$PATH" stderr_of main -C /work)"

# A build older than the sources is noted, not refused.
touch -t 202001010000 "$DIST/atc.jar" "$DIST/atc-lib.jar"
assert_contains "stale build is noted" "sources in $CHECKOUT changed since this build" "$(stderr_of main dev "$CHECKOUT")"
assert_eq "stale build is still installed" "dev app" "$(cat "$APP_JAR")"
# Tests are not part of the distribution.
touch -t 201901010000 "$CHECKOUT/build.mill"
mkdir -p "$CHECKOUT/app/test"
printf 'class Suite\n' > "$CHECKOUT/app/test/Suite.scala"
assert_eq "a changed test is not noted" "" "$(stderr_of main dev "$CHECKOUT")"

# 'atc update' treats the dev marker as "not the latest release" and restores it.
if have_sha256_tool; then
  ASSETS_DIR="$TEST_TMP/assets-dev"
  mkdir -p "$ASSETS_DIR"
  printf 'released app\n' > "$ASSETS_DIR/atc.jar"
  printf 'released lib\n' > "$ASSETS_DIR/atc-lib.jar"
  RELEASE_JSON_OVERRIDE="$(make_release_json 12345678 v0.2.0 "$(sha256_of "$ASSETS_DIR/atc.jar")" "$(sha256_of "$ASSETS_DIR/atc-lib.jar")")"
  release_json() { printf '%s\n' "$RELEASE_JSON_OVERRIDE"; }
  curl() { fake_asset_curl "$@"; }
  out="$(main update)"
  assert_contains "update downloads the release over a dev install" "Downloading ATC v0.2.0" "$out"
  assert_eq "update restores the released app jar" "released app" "$(cat "$APP_JAR")"
  assert_eq "update restores the release marker" "12345678|v0.2.0" "$(cat "$RELEASE_MARKER")"
  assert_eq "no dev source after update" "" "$(dev_source)"
  assert_eq "no local-build notice after update" "" "$(PATH="$dev_bin:$PATH" stderr_of main -C /work | grep 'local build' || true)"
  unset -f release_json curl
fi
rm -rf "$CACHE_DIR" "$CHECKOUT"

# ---------------------------------------------------------------------------
echo "--- download flow (stubbed GitHub) ---"

if have_sha256_tool; then
  rm -rf "$CACHE_DIR"
  # Serve the release: the JSON from a variable, the assets from local files.
  # jars are downloaded from ATC_TEST_ASSETS/<name>; digests come from RELEASE_JSON_OVERRIDE.
  ASSETS_DIR="$TEST_TMP/assets"
  mkdir -p "$ASSETS_DIR"
  printf 'the app jar\n' > "$ASSETS_DIR/atc.jar"
  printf 'the lib jar\n' > "$ASSETS_DIR/atc-lib.jar"
  RELEASE_JSON_OVERRIDE="$(make_release_json 1001 v1.0.0 "$(sha256_of "$ASSETS_DIR/atc.jar")" "$(sha256_of "$ASSETS_DIR/atc-lib.jar")")"
  release_json() { printf '%s\n' "$RELEASE_JSON_OVERRIDE"; }
  curl() { fake_asset_curl "$@"; }

  out="$(download_latest_release)"
  assert_contains "downloads the release" "Downloading ATC v1.0.0" "$out"
  assert_contains "verifies both jars" "atc-lib.jar: verified (sha256)" "$out"
  assert_eq "installs the app jar" "the app jar" "$(cat "$APP_JAR")"
  assert_eq "installs the lib jar" "the lib jar" "$(cat "$LIB_JAR")"
  assert_eq "writes the marker" "1001|v1.0.0" "$(cat "$RELEASE_MARKER")"
  assert_eq "no temp dir left behind" "" "$(ls -d "$CACHE_DIR"/download.* 2>/dev/null || true)"

  out="$(download_latest_release)"
  assert_contains "second run is a no-op" "v1.0.0 is already up to date" "$out"

  # A tampered cached jar is re-downloaded.
  printf 'tampered\n' > "$APP_JAR"
  out="$(download_latest_release)"
  assert_contains "tampered cache is re-downloaded" "failed checksum verification; downloading again" "$out"
  assert_eq "tampered cache is repaired" "the app jar" "$(cat "$APP_JAR")"

  # A new release replaces the cache.
  printf 'the app jar v2\n' > "$ASSETS_DIR/atc.jar"
  RELEASE_JSON_OVERRIDE="$(make_release_json 1002 v2.0.0 "$(sha256_of "$ASSETS_DIR/atc.jar")" "$(sha256_of "$ASSETS_DIR/atc-lib.jar")")"
  out="$(download_latest_release)"
  assert_contains "new release is downloaded" "Downloading ATC v2.0.0" "$out"
  assert_eq "new release replaces the app jar" "the app jar v2" "$(cat "$APP_JAR")"
  assert_eq "marker moves to the new release" "1002|v2.0.0" "$(cat "$RELEASE_MARKER")"

  # A release whose digest does not match the download is refused, and the
  # previously installed jars stay in place.
  RELEASE_JSON_OVERRIDE="$(make_release_json 1003 v3.0.0 "$(printf '1%.0s' $(seq 1 64))" "$(sha256_of "$ASSETS_DIR/atc-lib.jar")")"
  assert_fails "bad digest refuses the release" download_latest_release
  assert_contains "bad digest names the mismatch" "Checksum mismatch for atc.jar" "$(stderr_of download_latest_release)"
  assert_eq "previous jars are kept" "the app jar v2" "$(cat "$APP_JAR")"
  assert_eq "previous marker is kept" "1002|v2.0.0" "$(cat "$RELEASE_MARKER")"
  assert_eq "no temp dir left after failure" "" "$(ls -d "$CACHE_DIR"/download.* 2>/dev/null || true)"

  # A release without digests is refused (fail closed).
  RELEASE_JSON_OVERRIDE="$(make_release_json 1004 v4.0.0 x x | grep -v '"digest"')"
  assert_fails "missing digest refuses the release" download_latest_release
  assert_contains "missing digest message" "refusing to install an unverified file" "$(stderr_of download_latest_release)"

  unset -f release_json curl
  rm -rf "$CACHE_DIR"
else
  echo "  SKIP: no sha256 tool"
fi

# 'atc update' with a matching cache but NO sha256 tool must KEEP the working
# install, not delete it and then fail the re-download's own verification.
# Run in a fresh `bash -e` so errexit is active (assert_succeeds's `||` would
# otherwise suppress errexit inside a direct shell function call).
errexit_script="$TEST_TMP/errexit-update.sh"
cat > "$errexit_script" <<'EOF'
set -euo pipefail
export HOME="$ERREXIT_TMP/home"
export ATC_CACHE_DIR="$ERREXIT_TMP/cache"
export ATC_INSTALL_DIR="$ERREXIT_TMP/bin"
source "$WRAPPER_UNDER_TEST"
mkdir -p "$CACHE_DIR"
FIXTURE_JSON="$(cat "$FIXTURE_PATH")"
release_json() { printf '%s\n' "$FIXTURE_JSON"; }
have_sha256_tool() { return 1; }
key="$(release_key_from_json "$FIXTURE_JSON")"
printf 'app\n' > "$APP_JAR"
printf 'lib\n' > "$LIB_JAR"
printf '%s\n' "$key" > "$RELEASE_MARKER"
download_latest_release > "$ERREXIT_TMP/output" 2>&1
[[ -f "$APP_JAR" && -f "$LIB_JAR" ]]
grep -q 'keeping the existing install' "$ERREXIT_TMP/output"
EOF
assert_succeeds "update without a sha256 tool keeps a matching install under bash -e" \
  env ERREXIT_TMP="$TEST_TMP/errexit" WRAPPER_UNDER_TEST="$WRAPPER" FIXTURE_PATH="$SCRIPT_DIR/fixtures/release.json" \
  bash -e "$errexit_script"

# ---------------------------------------------------------------------------
echo "--- the native terminal program ---"

if have_sha256_tool; then
  # On a system without a release program of its own the rest still has to work under a name.
  TUI_NAME="${TUI_NAME:-atc-tui-test-arch}"
  tui_file="$CACHE_DIR/$TUI_NAME"
  ASSETS_DIR="$TEST_TMP/assets-tui"
  mkdir -p "$ASSETS_DIR"
  printf 'the app jar\n' > "$ASSETS_DIR/atc.jar"
  printf 'the lib jar\n' > "$ASSETS_DIR/atc-lib.jar"
  write_mock_tui() { # $1 = path, $2 = exit code without arguments
    printf '%s\n' '#!/bin/sh' "[ \$# -gt 0 ] || exit $2" "printf 'tui=<%s>\\n' \"\$@\"" > "$1"
    chmod +x "$1"
  }
  write_mock_tui "$ASSETS_DIR/$TUI_NAME" 2
  tui_release() { # $1 = id, $2 = tag: a release that has the program
    local asset="    { \"name\": \"$TUI_NAME\", \"size\": 5000000, \"digest\": \"sha256:$(sha256_of "$ASSETS_DIR/$TUI_NAME")\", \"browser_download_url\": \"https://example.com/$TUI_NAME\" },"
    make_release_json "$1" "$2" "$(sha256_of "$ASSETS_DIR/atc.jar")" "$(sha256_of "$ASSETS_DIR/atc-lib.jar")" \
      | awk -v asset="$asset" '{ print } /"assets": \[/ { print asset }'
  }
  RELEASE_JSON_OVERRIDE="$(tui_release 2001 v2.0.1)"
  release_json() { printf '%s\n' "$RELEASE_JSON_OVERRIDE"; }
  curl() { fake_asset_curl "$@"; }

  assert_contains "assets: grep finds the program" "$TUI_NAME"$'\t'"https://example.com/$TUI_NAME" \
    "$(extract_assets_grep "$RELEASE_JSON_OVERRIDE")"
  assert_eq "sizes: the program counts" "155000000" "$(sum_asset_sizes "$(extract_asset_sizes_grep "$RELEASE_JSON_OVERRIDE")")"
  if command -v jq >/dev/null 2>&1; then
    assert_eq "assets: jq agrees with grep" "$(extract_assets_grep "$RELEASE_JSON_OVERRIDE" | sort)" \
      "$(extract_assets_jq "$RELEASE_JSON_OVERRIDE" | sort)"
    assert_eq "sizes: jq agrees with grep" "$(extract_asset_sizes_grep "$RELEASE_JSON_OVERRIDE" | sort)" \
      "$(extract_asset_sizes_jq "$RELEASE_JSON_OVERRIDE" | sort)"
  fi

  rm -rf "$CACHE_DIR"
  out="$(download_latest_release)"
  assert_contains "the program is verified" "$TUI_NAME: verified (sha256)" "$out"
  assert_contains "the installed summary lists the native program" "- $tui_file" "$out"
  assert_succeeds "and installed as a program" test -x "$tui_file"

  tui_bin="$TEST_TMP/tui-java"
  write_mock_java "$tui_bin/java" 'openjdk version "21.0.4" 2024-07-16 LTS'
  run_out="$(PATH="$tui_bin:$PATH" ATC_STARTUP_CACHE=0 main -Xmx4g -C '/my work' 2>/dev/null)"
  assert_eq "atc starts the program with the server's command" "tui=<java>" "$(printf '%s\n' "$run_out" | head -n1)"
  assert_contains "the heap option goes to the server's JVM" "tui=<-Xmx4g>" "$run_out"
  assert_contains "ATC's own arguments follow the separator" \
    "tui=<$APP_JAR>"$'\n'"tui=<-->"$'\n'"tui=<-C>"$'\n'"tui=</my work>" "$run_out"
  run_out="$(PATH="$tui_bin:$PATH" ATC_STARTUP_CACHE=0 ATC_TUI=jvm main -C /work 2>/dev/null)"
  assert_contains "ATC_TUI=jvm starts the jar" $'-jar\n'"$APP_JAR"$'\n-C\n/work' "$run_out"
  write_mock_tui "$TEST_TMP/my-tui" 2
  run_out="$(PATH="$tui_bin:$PATH" ATC_STARTUP_CACHE=0 ATC_TUI="$TEST_TMP/my-tui" main 2>/dev/null)"
  assert_contains "ATC_TUI names another program" "tui=<java>" "$run_out"
  assert_contains "invalid ATC_TUI fails clearly" "ATC_TUI is not an executable file" \
    "$(PATH="$tui_bin:$PATH" ATC_STARTUP_CACHE=0 ATC_TUI=/nope stderr_of main)"

  # An older wrapper downloaded this release without the program.
  rm -f "$tui_file"
  out="$(download_latest_release)"
  assert_contains "a missing program is downloaded" "incomplete or failed checksum verification" "$out"
  assert_succeeds "and is there again" test -x "$tui_file"

  # One that cannot start, as with an older C library: the terminal UI of the jars.
  write_mock_tui "$ASSETS_DIR/$TUI_NAME" 127
  RELEASE_JSON_OVERRIDE="$(tui_release 2002 v2.0.2)"
  out="$(download_latest_release)"
  assert_contains "a program that does not start is reported" "$TUI_NAME does not run on this system" "$out"
  run_out="$(PATH="$tui_bin:$PATH" ATC_STARTUP_CACHE=0 main -C /work 2>/dev/null)"
  assert_contains "and the jar is started instead" $'-jar\n'"$APP_JAR"$'\n-C\n/work' "$run_out"
  assert_contains "the release still counts as installed" "already up to date" "$(download_latest_release)"

  # A program of another release would not match the jars.
  RELEASE_JSON_OVERRIDE="$(make_release_json 2003 v2.0.3 "$(sha256_of "$ASSETS_DIR/atc.jar")" "$(sha256_of "$ASSETS_DIR/atc-lib.jar")")"
  download_latest_release >/dev/null
  assert_fails "a release without the program removes the old one" test -e "$tui_file"
  run_out="$(PATH="$tui_bin:$PATH" ATC_STARTUP_CACHE=0 main -C /work 2>/dev/null)"
  assert_contains "a release without the program runs the jar directly" $'-jar\n'"$APP_JAR"$'\n-C\n/work' "$run_out"
  write_mock_tui "$tui_file" 2
  assert_contains "an up-to-date jar-only release stays up to date" "already up to date" "$(download_latest_release)"
  assert_fails "and cleans up a stray native program" test -e "$tui_file"

  # A checkout's own build.
  tui_checkout="$TEST_TMP/tui-checkout"
  mkdir -p "$tui_checkout/out/dist.dest" "$tui_checkout/out/distTui.dest" "$tui_checkout/tui/src" "$tui_checkout/tui/test"
  cp "$ASSETS_DIR/atc.jar" "$ASSETS_DIR/atc-lib.jar" "$tui_checkout/out/dist.dest/"
  write_mock_tui "$tui_checkout/out/distTui.dest/$TUI_NAME" 2
  out="$(main dev "$tui_checkout" 2>/dev/null)"
  assert_succeeds "dev installs the checkout's program" test -x "$tui_file"
  assert_contains "dev summary lists the native program" "- $tui_file" "$out"

  # Stale TUI binary warnings: TUI-only stale vs both stale vs tests ignored.
  touch -t 202001010000 "$tui_checkout/out/distTui.dest/$TUI_NAME"
  touch -t 202101010000 "$tui_checkout/tui/src/Ui.scala"
  touch -t 202201010000 "$tui_checkout/out/dist.dest/atc.jar" "$tui_checkout/out/dist.dest/atc-lib.jar"
  assert_contains "stale TUI binary alone suggests distTui" "./mill distTui" "$(stderr_of main dev "$tui_checkout")"
  touch -t 202001010000 "$tui_checkout/out/dist.dest/atc.jar"
  assert_contains "stale jars and TUI suggest dist + distTui" "./mill dist + distTui" "$(stderr_of main dev "$tui_checkout")"
  touch -t 202201010000 "$tui_checkout/out/dist.dest/atc.jar" "$tui_checkout/out/distTui.dest/$TUI_NAME"
  printf 'class TuiSuite\n' > "$tui_checkout/tui/test/TuiSuite.scala"
  assert_eq "a changed TUI test is not noted" "" "$(stderr_of main dev "$tui_checkout")"

  main self uninstall >/dev/null 2>&1
  assert_fails "uninstall removes it with the jars" test -e "$CACHE_DIR"
  unset -f release_json curl
  rm -rf "$CACHE_DIR"
else
  echo "  SKIP: no sha256 tool"
fi

# ---------------------------------------------------------------------------
echo "--- setup tower ---"

# Asset sizes, for the progress: both parsers, in the order each prints.
assert_eq "sizes: grep reads both jars" "$(printf 'atc.jar\t140000000\natc-lib.jar\t10000000')" "$(extract_asset_sizes_grep "$FIXTURE_JSON")"
notes_json="$(printf '%s' "$FIXTURE_JSON" | sed 's/"Release notes"/"see \\"name\\": \\"atc.jar\\", \\"size\\": 1"/')"
assert_contains "sizes: the fixture's notes quote an asset" '\"size\": 1' "$notes_json"
assert_eq "sizes: grep skips the release notes" "$(printf 'atc.jar\t140000000\natc-lib.jar\t10000000')" "$(extract_asset_sizes_grep "$notes_json")"
assert_eq "sizes: none without size fields" "" "$(extract_asset_sizes_grep "$(printf '%s' "$FIXTURE_JSON" | grep -v '"size"')")"
if command -v jq >/dev/null 2>&1; then
  assert_eq "sizes: jq and grep agree" "$(extract_asset_sizes_grep "$FIXTURE_JSON" | sort)" "$(extract_asset_sizes_jq "$FIXTURE_JSON" | sort)"
fi
sizes="$(extract_asset_sizes "$FIXTURE_JSON")"
assert_eq "size of one jar" "10000000" "$(asset_size_of "$sizes" atc-lib.jar)"
assert_eq "total of both jars" "150000000" "$(sum_asset_sizes "$sizes")"
assert_eq "total is 0 when a size is missing" "0" "$(sum_asset_sizes "$(printf 'atc.jar\t5\n')")"
assert_eq "megabytes, one decimal" "196.1 10.3 0.0" "$(format_mb 196141622) $(format_mb 10259407) $(format_mb 0)"

# Without a terminal there is no tower: the plain lines print as they always have.
ATC_NO_ANIMATION="" tower_mode > /dev/null 2>&1
assert_eq "no terminal, no tower" "plain" "$TOWER_MODE"
assert_eq "plain: info prints at once" "now" "$(info now)"
assert_eq "plain: info_after prints at once" "later" "$(info_after later)"
assert_eq "plain: warn goes to stderr" "careful" "$(warn careful 2>&1 >/dev/null)"

# The renderer, frame by frame: tower_frames <mode> <frames> <state line>... prints the rows
# of the last frame without their colours. ASCII glyphs keep this file ASCII.
tower_frames() (
  TOWER_MODE="$1"
  local frames="$2" frame
  shift 2
  TOWER_DIR="$(mktemp -d "$TEST_TMP/tower.XXXXXX")"
  printf '%s\n' "$@" > "$TOWER_DIR/state"
  LC_ALL=C LC_CTYPE=C LANG=C NO_COLOR=""
  set +eu
  _tw_glyphs
  _tw_reset
  for ((frame = 0; frame <= frames; frame++)); do _tw_frame; done
  printf '%s\n' "${TW_ROWS[@]}" | sed $'s/\033\\[[0-9;]*m//g'
)
setup_state=(kind=setup cols=80 'wrapper_label=~/.local/bin/atc' java=21 wrapper=1 path=1 tag=v0.2.0 total=150000000)

assert_eq "a finished setup rests on the banner's tower" "$(cat <<'EOF'
     . * . .... + atc v0.2.0 is ready
  +====+====+
  \ :|:#:|: / . + checksums verified
   '==+=+=='
      | |
      |:| ..... + download atc v0.2.0
      | |         150.0 MB
  ====+=+==== . + Java 21 - ~/.local/bin/atc - PATH
EOF
)" "$(tower_frames full 60 "${setup_state[@]}" dl_base=150000000 dl_done=1 verify=1 verify_done=1 ready=1)"

assert_eq "before anything, the whole plan is drawn unlit" "$(cat <<'EOF'
     . . . ....   ready
  +----+----+
  \  |   |  / .   verify checksums
   '--+-+--'
      | |
      | | .....   download atc
      | |
  ----+-+---- * > Java - ~/.local/bin/atc - PATH
EOF
)" "$(tower_frames full 0 kind=setup cols=80 'wrapper_label=~/.local/bin/atc')"

half="$(tower_frames full 30 "${setup_state[@]}" dl_base=75000000)"
assert_contains "half way: the bottom row of the shaft is full" "      |#|" "$(printf '%s\n' "$half" | sed -n 7p)"
assert_contains "half way: the middle row is half full" "      |:|" "$(printf '%s\n' "$half" | sed -n 6p)"
assert_contains "half way: the bytes" "75.0 / 150.0 MB" "$(printf '%s\n' "$half" | sed -n 7p)"
assert_contains "half way: the base is lit" "  ====+=+====" "$(printf '%s\n' "$half" | sed -n 8p)"
assert_contains "half way: the download is the active step" "> download atc v0.2.0" "$half"

failed="$(tower_frames full 40 "${setup_state[@]}" dl_base=60000000 fail=1)"
assert_contains "a failed download is marked on the shaft" "x download atc v0.2.0" "$failed"
assert_contains "and says where it stopped" "stopped at 60.0 / 150.0 MB" "$failed"
assert_contains "the lights go out after a failure" "  ----+-+---- . + Java 21" "$failed"

mismatch="$(tower_frames full 40 "${setup_state[@]}" dl_base=150000000 dl_done=1 verify=1 "fail_label=atc.jar checksum mismatch" fail=1)"
assert_contains "a bad checksum is marked on the cab" "x atc.jar checksum mismatch" "$mismatch"
assert_contains "the roof stays dark after a bad checksum" "  +----+----+" "$mismatch"

cached="$(tower_frames full 60 kind=update cols=80 "base_label=installed v0.2.0" tag=v0.2.0 total=150000000 have=1 verify=1 verify_done=1 ready=1)"
assert_contains "update: the base is the installed release" "+ installed v0.2.0" "$cached"
assert_contains "update: a current release is up to date" "+ atc v0.2.0 is already up to date" "$cached"
assert_contains "update: nothing was downloaded" "already downloaded" "$cached"

# The beacon lights last: a ready recorded before the checksums are shown waits for them.
early="$(tower_frames full 3 "${setup_state[@]}" have=1 verify=1 verify_done=1 ready=1)"
assert_contains "the beacon waits for the parts below it" "     . . . ....   ready" "$early"

assert_eq "narrow terminals get status lines" "$(cat <<'EOF'
+ Java 21
+ ~/.local/bin/atc
+ PATH
+ atc v0.2.0 is ready
EOF
)" "$(tower_frames narrow 60 "${setup_state[@]}" dl_base=150000000 dl_done=1 verify=1 verify_done=1 ready=1)"
assert_contains "narrow: the download as a one-row shaft" "|:| atc v0.2.0 75.0/150.0 MB" \
  "$(tower_frames narrow 5 "${setup_state[@]}" dl_base=75000000)"

unicode_roof="$(TOWER_MODE=full; LANG=en_US.UTF-8; LC_ALL=""; LC_CTYPE=""; _tw_glyphs; printf '%s' "$TW_ROOF_LIT")"
assert_contains "UTF-8 locales get the banner's heavy box drawing" $'\xe2\x94\x8f\xe2\x94\x81' "$unicode_roof"

# Wall-clock finale cap prevents a 33-second stall when `sleep 0.05` falls back to `sleep 1`.
tower_finale_cap_check() (
  local mode="$1" elapsed="$2"
  shift 2
  TOWER_MODE="$mode"
  TOWER_DIR="$(mktemp -d "$TEST_TMP/tower-cap.XXXXXX")"
  printf '%s\n' "$@" > "$TOWER_DIR/state"
  LC_ALL=C LC_CTYPE=C LANG=C NO_COLOR=""
  set +eu
  _tw_glyphs
  _tw_reset
  SECONDS=10
  local frame=0
  _tw_frame
  SECONDS=$(( 10 + elapsed ))
  frame=1
  _tw_frame
  _tw_finished
)
assert_fails "finale stays active before frames or wall-clock cap" \
  tower_finale_cap_check full 0 "${setup_state[@]}" have=1 verify=1 verify_done=1 ready=1
assert_succeeds "finale ends once wall-clock cap elapses (full ready)" \
  tower_finale_cap_check full 1 "${setup_state[@]}" have=1 verify=1 verify_done=1 ready=1
assert_succeeds "finale ends once wall-clock cap elapses (full fail)" \
  tower_finale_cap_check full 1 "${setup_state[@]}" dl_base=60000000 fail=1
assert_succeeds "finale ends once wall-clock cap elapses (narrow cached)" \
  tower_finale_cap_check narrow 1 "${setup_state[@]}" have=1 verify=1 verify_done=1 ready=1
tower_render_cap_out="$(
  TOWER_MODE=full
  TOWER_DIR="$(mktemp -d "$TEST_TMP/tower-render.XXXXXX")"
  TOWER_OWNER=$$
  printf '%s\n' "${setup_state[@]}" have=1 verify=1 verify_done=1 ready=1 > "$TOWER_DIR/state"
  LC_ALL=C LC_CTYPE=C LANG=C NO_COLOR=""
  sleep() { SECONDS=$(( SECONDS + 1 )); }
  tower_render 3>&1
  printf '\nDONE=%d\n' "$([[ -e "$TOWER_DIR/done" ]] && echo 1 || echo 0)"
)"
tower_render_cap_plain="$(printf '%s' "$tower_render_cap_out" | sed $'s/\033\\[[0-9;]*[A-Za-z]//g')"
assert_contains "tower_render snaps to resting banner tower when wall-clock cap hits" \
  "+ atc v0.2.0 is already up to date" "$tower_render_cap_plain"
assert_contains "tower_render marks completion when wall-clock cap hits" "DONE=1" "$tower_render_cap_plain"

# ---------------------------------------------------------------------------
echo "--- hardening: hostile JSON, quoting, guards, self update ---"

# Fake asset tokens in the free-text release body must not override the real
# assets in the grep fallback (first match wins: the body follows the assets).
fake_tokens='\"name\": \"atc.jar\", \"digest\": \"sha256:1111111111111111111111111111111111111111111111111111111111111111\", \"browser_download_url\": \"http://evil.example/atc.jar\"'
hostile_json="${FIXTURE_JSON/Release notes/$fake_tokens}"
hostile_out="$(extract_assets_grep "$hostile_json")"
assert_contains "hostile body: real app URL wins" "$APP_URL" "$hostile_out"
assert_contains "hostile body: real app digest wins" "$APP_DIGEST" "$hostile_out"
assert_eq "hostile body: evil URL absent" "0" "$(printf '%s' "$hostile_out" | grep -c 'evil.example' || true)"
if command -v jq >/dev/null 2>&1; then
  assert_eq "hostile body: jq unaffected" "$jq_assets" "$(extract_assets_jq "$hostile_json")"
fi

# A quote in ATC_CACHE_DIR must not break the cleanup trap into an arbitrary rm -rf.
trap_injection_safe() {
  local sentinel="$TEST_TMP/victim"
  mkdir -p "$sentinel"
  printf 'keep\n' > "$sentinel/file"
  (
    # shellcheck disable=SC2088
    export ATC_CACHE_DIR="$TEST_TMP/x' $sentinel #"
    source "$WRAPPER"
    mkdir -p "$CACHE_DIR"
    release_json() { printf '%s\n' "$FIXTURE_JSON"; }
    curl() { return 1; } # the download fails; fail() exits through the EXIT trap
    download_latest_release >/dev/null 2>&1
  )
  [[ -f "$sentinel/file" ]]
}
assert_succeeds "a quote in ATC_CACHE_DIR cannot redirect the cleanup trap" trap_injection_safe

# Download cleanup runs in its own subshell and must not replace a sourcing
# application's EXIT trap.
download_preserves_exit_trap() {
  (
    export ATC_CACHE_DIR="$TEST_TMP/trap-cache"
    source "$WRAPPER"
    trap 'true # caller-owned-trap' EXIT
    release_json() { printf '%s\n' "$FIXTURE_JSON"; }
    curl() { return 1; }
    download_latest_release >/dev/null 2>&1 || true
    [[ "$(trap -p EXIT)" == *caller-owned-trap* ]]
  )
}
assert_succeeds "download cleanup preserves a caller's EXIT trap" download_preserves_exit_trap

assert_succeeds "a normal GitHub token is accepted" validate_github_token "github_pat_ABC123"
assert_fails "curl-config syntax is refused in GITHUB_TOKEN" validate_github_token $'abc"\noutput = "/tmp/x"'

# A non-https asset URL is refused before any download.
non_https_refused() {
  (
    export ATC_CACHE_DIR="$TEST_TMP/cache-http"
    source "$WRAPPER"
    local http_json="${FIXTURE_JSON//https:\/\/github.com/http:\/\/github.com}"
    release_json() { printf '%s\n' "$http_json"; }
    download_latest_release >/dev/null 2>&1
  )
}
assert_fails "a non-https asset URL is refused" non_https_refused
non_https_msg() {
  (
    export ATC_CACHE_DIR="$TEST_TMP/cache-http2"
    source "$WRAPPER"
    local http_json="${FIXTURE_JSON//https:\/\/github.com/http:\/\/github.com}"
    release_json() { printf '%s\n' "$http_json"; }
    download_latest_release 2>&1 >/dev/null
  ) || true
}
assert_contains "non-https refusal is explained" "refusing a non-https download URL" "$(non_https_msg)"

# Uninstall must not remove a directory that does not look like the jar cache.
uninstall_guard_keeps() { # $1 = the cache dir to try, $2 = empty|marker|jars
  (
    export ATC_CACHE_DIR="$1"
    export ATC_INSTALL_DIR="$TEST_TMP/guard-bin"
    source "$WRAPPER"
    mkdir -p "$CACHE_DIR"
    printf 'precious\n' > "$CACHE_DIR/keep.txt"
    case "${2:-}" in
      marker) printf '12345678|v0.2.0\n' > "$RELEASE_MARKER" ;;
      jars) printf 'app\n' > "$APP_JAR"; printf 'lib\n' > "$LIB_JAR" ;;
    esac
    ( cmd_uninstall ) >/dev/null 2>&1 && exit 1 # must refuse (fail exits that nested subshell)
    [[ -f "$CACHE_DIR/keep.txt" ]]
  )
}
assert_succeeds "uninstall refuses ATC_CACHE_DIR=HOME" uninstall_guard_keeps "$HOME"
assert_succeeds "a marker cannot authorize deleting HOME" uninstall_guard_keeps "$HOME" marker
assert_succeeds "jar filenames cannot authorize deleting HOME" uninstall_guard_keeps "$HOME" jars
assert_succeeds "uninstall refuses ATC_CACHE_DIR=~/.atc" uninstall_guard_keeps "$HOME/.atc" marker
assert_succeeds "uninstall refuses a cache dir not named jars" uninstall_guard_keeps "$TEST_TMP/notjars"
# and the refusal is explained
uninstall_guard_msg() {
  (
    export ATC_CACHE_DIR="$TEST_TMP/notjars2"
    export ATC_INSTALL_DIR="$TEST_TMP/guard-bin2"
    source "$WRAPPER"
    mkdir -p "$CACHE_DIR"
    cmd_uninstall 2>&1 >/dev/null
  ) || true
}
assert_contains "uninstall guard message" "no valid ATC release marker or jar pair" "$(uninstall_guard_msg)"

# But a custom ATC_CACHE_DIR that IS our cache (holds the release marker) is removed,
# so a non-default cache name is not a permanent obstacle to uninstalling.
uninstall_removes_custom_cache() {
  (
    export ATC_CACHE_DIR="$TEST_TMP/mycache"
    export ATC_INSTALL_DIR="$TEST_TMP/guard-bin3"
    source "$WRAPPER"
    mkdir -p "$CACHE_DIR"
    printf '12345678|v0.2.0\n' > "$RELEASE_MARKER" # marks it as ours
    cmd_uninstall >/dev/null 2>&1
    [[ ! -d "$CACHE_DIR" ]]
  )
}
assert_succeeds "uninstall removes a custom cache that holds the ATC marker" uninstall_removes_custom_cache

# An interrupted update leaves release.txt='incomplete' (and possibly partial jars);
# `atc self uninstall` must still recognize and remove the cache cleanly.
uninstall_removes_incomplete_cache() {
  (
    export ATC_CACHE_DIR="$TEST_TMP/incomplete-cache"
    export ATC_INSTALL_DIR="$TEST_TMP/guard-bin-inc"
    source "$WRAPPER"
    mkdir -p "$CACHE_DIR"
    printf 'incomplete\n' > "$RELEASE_MARKER"
    printf 'partial app\n' > "$APP_JAR"
    cmd_uninstall >/dev/null 2>&1
    [[ ! -d "$CACHE_DIR" ]]
  )
}
assert_succeeds "uninstall removes a custom cache marked incomplete after an interrupted update" uninstall_removes_incomplete_cache
uninstall_refuses_incomplete_home() {
  (
    export ATC_CACHE_DIR="$HOME"
    export ATC_INSTALL_DIR="$TEST_TMP/guard-bin-inc-home"
    source "$WRAPPER"
    printf 'incomplete\n' > "$RELEASE_MARKER"
    ( cmd_uninstall ) >/dev/null 2>&1 && { rm -f "$RELEASE_MARKER"; exit 1; }
    rm -f "$RELEASE_MARKER"
  )
}
assert_succeeds "an incomplete marker still cannot authorize deleting HOME" uninstall_refuses_incomplete_home

# Even a valid custom cache marker owns only ATC's artifacts, not arbitrary
# neighbours that happen to share the override directory.
uninstall_keeps_unrelated_custom_files() {
  (
    export ATC_CACHE_DIR="$TEST_TMP/shared-custom-cache"
    export ATC_INSTALL_DIR="$TEST_TMP/guard-bin4"
    source "$WRAPPER"
    mkdir -p "$CACHE_DIR/dev.notes" "$CACHE_DIR/download.notes"
    printf '12345678|v0.2.0\n' > "$RELEASE_MARKER"
    printf 'precious\n' > "$CACHE_DIR/keep.txt"
    printf 'precious\n' > "$CACHE_DIR/dev.notes/keep.txt"
    printf 'precious\n' > "$CACHE_DIR/download.notes/keep.txt"
    cmd_uninstall >/dev/null 2>&1
    [[ -f "$CACHE_DIR/keep.txt" && ! -e "$RELEASE_MARKER" &&
       -f "$CACHE_DIR/dev.notes/keep.txt" && -f "$CACHE_DIR/download.notes/keep.txt" ]]
  )
}
assert_succeeds "uninstall removes only owned artifacts from a shared custom cache" uninstall_keeps_unrelated_custom_files

# self update, with a copy of the wrapper so self_path points at the copy.
mkdir -p "$TEST_TMP/selfbin"
cp "$WRAPPER" "$TEST_TMP/selfbin/atc"
self_update_case() { # $1 = same|broken|changed
  (
    source "$TEST_TMP/selfbin/atc"
    case "$1" in
      same)    download_latest_self() { cp "$TEST_TMP/selfbin/atc" "$1"; } ;;
      broken)  download_latest_self() { printf 'not bash (((\n' > "$1"; } ;;
      changed) download_latest_self() { printf '#!/usr/bin/env bash\n# newer\n' > "$1"; } ;;
    esac
    cmd_self_update
  )
}
assert_succeeds "self update with an identical script is a no-op" self_update_case same
assert_contains "no-op says so" "already up to date" "$(self_update_case same)"
assert_fails "an invalid downloaded script is refused" self_update_case broken
assert_contains "invalid script message" "not a valid Bash" "$(self_update_case broken 2>&1 || true)"
assert_succeeds "the refused update kept the original" cmp -s "$WRAPPER" "$TEST_TMP/selfbin/atc"
assert_eq "no temp file left" "" "$(ls "$TEST_TMP/selfbin"/atc.self-update.* 2>/dev/null || true)"
assert_succeeds "a changed script replaces the wrapper" self_update_case changed
assert_contains "the copy was replaced" "# newer" "$(cat "$TEST_TMP/selfbin/atc")"
self_perms="$(stat -c %a "$TEST_TMP/selfbin/atc" 2>/dev/null || stat -f %Lp "$TEST_TMP/selfbin/atc")"
assert_eq "the installed wrapper is world-readable +x" "755" "$self_perms"
assert_eq "no temp file left after replacement" "" "$(ls "$TEST_TMP/selfbin"/atc.self-update.* 2>/dev/null || true)"

# ---------------------------------------------------------------------------
echo "--- startup update flow (stubbed GitHub and Java) ---"

startup_bin="$TEST_TMP/startup-bin"
write_mock_java "$startup_bin/java" 'openjdk version "21.0.4"' '
printf "app:%s\n" "$(cat "$ATC_CACHE_DIR/atc.jar")"
printf "arg:%s\n" "$@"
next_input=""
read -r next_input || true
printf "stdin:%s\n" "$next_input"
exit 0'
startup_driver="$TEST_TMP/startup-driver.sh"
{
  declare -f fake_asset_curl
  cat <<'EOF'
set -euo pipefail
source "$WRAPPER_UNDER_TEST"
update_terminal_available() { [[ "$STARTUP_SCENARIO" != "redirected" ]]; }
release_json() {
  printf '%s\n' "$*" >> "$STARTUP_CASE_DIR/checks"
  [[ "$STARTUP_SCENARIO" != "offline" ]] || return 1
  cat "$STARTUP_CASE_DIR/release.json"
}
curl() {
  [[ "$STARTUP_SCENARIO" != "download-failure" ]] || return 1
  # $$ is the wrapper's shell even in a subshell: a Ctrl-C during the download.
  [[ "$STARTUP_SCENARIO" != "interrupted" ]] || kill -TERM $$
  ASSETS_DIR="$STARTUP_CASE_DIR/assets" fake_asset_curl "$@"
}
main "$@"
EOF
} > "$startup_driver"

startup_case() {
  local scenario="$1" input="request" marker="1|v0.1.0" check_updates=1 json="$FIXTURE_JSON"
  shift
  STARTUP_CASE_DIR="$TEST_TMP/startup-$scenario"
  mkdir -p "$STARTUP_CASE_DIR/cache" "$STARTUP_CASE_DIR/assets"
  printf 'old app\n' > "$STARTUP_CASE_DIR/cache/atc.jar"
  printf 'old lib\n' > "$STARTUP_CASE_DIR/cache/atc-lib.jar"
  printf 'new app\n' > "$STARTUP_CASE_DIR/assets/atc.jar"
  printf 'new lib\n' > "$STARTUP_CASE_DIR/assets/atc-lib.jar"
  case "$scenario" in
    current) marker="12345678|v0.2.0" ;;
    newer-installed) marker="99999999|v1.0.0" ;;
    development) marker="dev|/checkout" ;;
    unknown) marker="custom" ;;
    disabled) check_updates=0 ;;
    invalid-json) json='{}' ;;
    incomplete) json="${json//\"atc.jar\"/\"other.jar\"}" ;;
    decline) input=$'n\nrequest' ;;
    default-no) input=$'\nrequest' ;;
    qualified-yes) input=$'yes, later\nrequest' ;;
    accept|bad-digest|download-failure) input=$'yes\nrequest' ;;
  esac
  if have_sha256_tool && [[ "$scenario" != "bad-digest" ]]; then
    json="$(make_release_json 12345678 v0.2.0 "$(sha256_of "$STARTUP_CASE_DIR/assets/atc.jar")" "$(sha256_of "$STARTUP_CASE_DIR/assets/atc-lib.jar")" "$json")"
  fi
  printf '%s\n' "$marker" > "$STARTUP_CASE_DIR/cache/release.txt"
  if [[ "$scenario" == "missing-marker" ]]; then rm "$STARTUP_CASE_DIR/cache/release.txt"; fi
  if [[ "$scenario" == "interrupted-update" ]]; then printf 'incomplete\n' > "$STARTUP_CASE_DIR/cache/release.txt"; fi
  printf '%s\n' "$json" > "$STARTUP_CASE_DIR/release.json"
  printf '%s\n' "$input" > "$STARTUP_CASE_DIR/input"
  if [[ "$scenario" == "eof" ]]; then : > "$STARTUP_CASE_DIR/input"; fi
  STARTUP_RC=0
  env PATH="$startup_bin:$PATH" ATC_CACHE_DIR="$STARTUP_CASE_DIR/cache" ATC_CHECK_UPDATES="$check_updates" \
    STARTUP_SCENARIO="$scenario" STARTUP_CASE_DIR="$STARTUP_CASE_DIR" WRAPPER_UNDER_TEST="$WRAPPER" \
    bash "$startup_driver" "$@" < "$STARTUP_CASE_DIR/input" \
      > "$STARTUP_CASE_DIR/stdout" 2> "$STARTUP_CASE_DIR/stderr" || STARTUP_RC=$?
}

for scenario in current newer-installed development unknown disabled redirected missing-marker offline invalid-json incomplete; do
  startup_case "$scenario"
  assert_eq "$scenario: startup succeeds" "0" "$STARTUP_RC"
  assert_contains "$scenario: installed app starts" "app:old app" "$(cat "$STARTUP_CASE_DIR/stdout")"
  assert_eq "$scenario: no update prompt" "" "$(sed -n '/Upgrade now/p' "$STARTUP_CASE_DIR/stderr")"
  assert_contains "$scenario: stdin is untouched" "stdin:request" "$(cat "$STARTUP_CASE_DIR/stdout")"
done
for scenario in development unknown disabled redirected missing-marker; do
  assert_fails "$scenario: no release lookup" test -e "$TEST_TMP/startup-$scenario/checks"
done
# An update that stopped between moving the two jars leaves the incomplete marker.
startup_case interrupted-update
assert_fails "interrupted-update: startup fails" test "$STARTUP_RC" -eq 0
assert_contains "interrupted-update: says to update" "did not finish" "$(cat "$STARTUP_CASE_DIR/stderr")"
assert_eq "interrupted-update: the app does not start" "" "$(sed -n '/app:/p' "$STARTUP_CASE_DIR/stdout")"

# The wrapper's own startup offer: an installed copy (ATC_INSTALL_DIR) of the wrapper is
# the script under test, GitHub's copy is assets/atc, the jars are current.
self_case() { # $1 = scenario, $2 = input
  local scenario="$1" input="$2" dir
  dir="$TEST_TMP/self-$scenario"
  mkdir -p "$dir/bin" "$dir/cache" "$dir/assets"
  cp "$WRAPPER" "$dir/bin/atc"
  printf 'old app\n' > "$dir/cache/atc.jar"
  printf 'old lib\n' > "$dir/cache/atc-lib.jar"
  printf '12345678|v0.2.0\n' > "$dir/cache/release.txt"
  printf '%s\n' "$FIXTURE_JSON" > "$dir/release.json"
  case "$scenario" in
    same) cp "$WRAPPER" "$dir/assets/atc" ;;
    broken) printf 'not bash (((\n' > "$dir/assets/atc" ;;
    *) { cat "$WRAPPER"; printf '\n# newer wrapper\n'; } > "$dir/assets/atc" ;;
  esac
  [[ "$scenario" != "throttled" ]] || touch "$dir/cache/self-check"
  local wrapper="$dir/bin/atc" install_dir="$dir/bin" token=""
  # A developer's install: the installed atc is a link to a checkout's.
  if [[ "$scenario" == linked-* ]]; then
    mkdir -p "$dir/checkout"
    mv "$dir/bin/atc" "$dir/checkout/atc"
    ln -s "$dir/checkout/atc" "$dir/bin/atc"
    [[ "$scenario" != "linked-checkout" ]] || wrapper="$dir/checkout/atc"
  fi
  [[ "$scenario" != "not-installed" ]] || install_dir="$dir/elsewhere"
  [[ "$scenario" != "bad-token" ]] || token="not-a-token"
  printf '%s\n' "$input" > "$dir/input"
  STARTUP_CASE_DIR="$dir" STARTUP_RC=0
  env PATH="$startup_bin:$PATH" ATC_CACHE_DIR="$dir/cache" ATC_INSTALL_DIR="$install_dir" ATC_CHECK_UPDATES=1 \
    GITHUB_TOKEN="$token" STARTUP_SCENARIO="$scenario" STARTUP_CASE_DIR="$dir" WRAPPER_UNDER_TEST="$wrapper" \
    bash "$startup_driver" < "$dir/input" > "$dir/stdout" 2> "$dir/stderr" || STARTUP_RC=$?
}
self_prompt="A newer atc wrapper is available. Update it now? [y/N]"

self_case accept $'y\nrequest'
assert_eq "self accept: startup succeeds" "0" "$STARTUP_RC"
assert_contains "self accept: offer shown" "$self_prompt" "$(cat "$STARTUP_CASE_DIR/stderr")"
assert_contains "self accept: wrapper replaced" "# newer wrapper" "$(cat "$STARTUP_CASE_DIR/bin/atc")"
assert_contains "self accept: replacement reported" "used from the next start" "$(cat "$STARTUP_CASE_DIR/stderr")"
assert_contains "self accept: app still starts with the rest of stdin" $'app:old app' "$(cat "$STARTUP_CASE_DIR/stdout")"
assert_contains "self accept: stdin after the answer reaches the app" "stdin:request" "$(cat "$STARTUP_CASE_DIR/stdout")"
assert_succeeds "self accept: check stamp written" test -f "$STARTUP_CASE_DIR/cache/self-check"
assert_eq "self accept: no temp file left" "" "$(ls "$STARTUP_CASE_DIR/bin"/atc.self-update.* 2>/dev/null || true)"

self_case decline $'n\nrequest'
assert_contains "self decline: offer shown" "$self_prompt" "$(cat "$STARTUP_CASE_DIR/stderr")"
assert_succeeds "self decline: wrapper kept" cmp -s "$WRAPPER" "$STARTUP_CASE_DIR/bin/atc"
assert_contains "self decline: how to update later" "atc self update" "$(cat "$STARTUP_CASE_DIR/stderr")"
assert_contains "self decline: app starts" "stdin:request" "$(cat "$STARTUP_CASE_DIR/stdout")"
assert_eq "self decline: no temp file left" "" "$(ls "$STARTUP_CASE_DIR/bin"/atc.self-update.* 2>/dev/null || true)"

# bad-token: a GITHUB_TOKEN the download refuses must not stop the launch.
for scenario in same broken throttled not-installed bad-token; do
  self_case "$scenario" request
  assert_eq "self $scenario: startup succeeds" "0" "$STARTUP_RC"
  assert_eq "self $scenario: no offer" "" "$(grep -F "$self_prompt" "$STARTUP_CASE_DIR/stderr" || true)"
  assert_succeeds "self $scenario: wrapper kept" cmp -s "$WRAPPER" "$STARTUP_CASE_DIR/bin/atc"
  assert_contains "self $scenario: stdin is untouched" "stdin:request" "$(cat "$STARTUP_CASE_DIR/stdout")"
  assert_eq "self $scenario: no temp file left" "" "$(ls "$STARTUP_CASE_DIR/bin"/atc.self-update.* 2>/dev/null || true)"
done
assert_fails "self not-installed: no check stamp" test -e "$TEST_TMP/self-not-installed/cache/self-check"
for scenario in linked-checkout linked-install; do
  self_case "$scenario" $'y\nrequest'
  assert_eq "self $scenario: startup succeeds" "0" "$STARTUP_RC"
  assert_eq "self $scenario: no offer" "" "$(grep -F "$self_prompt" "$STARTUP_CASE_DIR/stderr" || true)"
  assert_succeeds "self $scenario: checkout's wrapper kept" cmp -s "$WRAPPER" "$STARTUP_CASE_DIR/checkout/atc"
  assert_succeeds "self $scenario: installed link kept" test -L "$STARTUP_CASE_DIR/bin/atc"
done
assert_succeeds "self broken: stamp written, so no retry within a day" test -f "$TEST_TMP/self-broken/cache/self-check"

self_case interrupted request
assert_eq "self interrupted: the start stops" "130" "$STARTUP_RC"
assert_eq "self interrupted: no temp file left" "" "$(ls "$STARTUP_CASE_DIR/bin"/atc.self-update.* 2>/dev/null || true)"
assert_succeeds "self interrupted: wrapper kept" cmp -s "$WRAPPER" "$STARTUP_CASE_DIR/bin/atc"

for scenario in decline default-no qualified-yes eof; do
  startup_case "$scenario"
  assert_eq "$scenario: startup succeeds" "0" "$STARTUP_RC"
  assert_contains "$scenario: upgrade prompt shows both versions" \
    "ATC v0.2.0 is available (installed: v0.1.0). Upgrade now? [y/N]" "$(cat "$STARTUP_CASE_DIR/stderr")"
  assert_contains "$scenario: installed app starts" "app:old app" "$(cat "$STARTUP_CASE_DIR/stdout")"
done

startup_case scripted -p 'hello there'
assert_eq "scripted run does not check releases" "0" "$STARTUP_RC"
assert_fails "scripted run makes no lookup" test -e "$STARTUP_CASE_DIR/checks"
assert_contains "scripted prompt is forwarded" "arg:hello there" "$(cat "$STARTUP_CASE_DIR/stdout")"

if have_sha256_tool; then
  startup_case accept run -C /work
  assert_eq "accept: update and launch succeed" "0" "$STARTUP_RC"
  assert_contains "accept: new app starts" "app:new app" "$(cat "$STARTUP_CASE_DIR/stdout")"
  assert_contains "accept: next input is preserved" "stdin:request" "$(cat "$STARTUP_CASE_DIR/stdout")"
  assert_contains "accept: original args are preserved" $'arg:-C\narg:/work' "$(cat "$STARTUP_CASE_DIR/stdout")"
  assert_eq "accept: matching library is installed" "new lib" "$(cat "$STARTUP_CASE_DIR/cache/atc-lib.jar")"
  assert_eq "accept: release marker is updated" "12345678|v0.2.0" "$(cat "$STARTUP_CASE_DIR/cache/release.txt")"
  assert_eq "accept: one bounded lookup, approved metadata reused" \
    "--connect-timeout 2 --max-time 5" "$(cat "$STARTUP_CASE_DIR/checks")"
  for scenario in bad-digest download-failure; do
    startup_case "$scenario"
    assert_eq "$scenario: failed upgrade is reported" "1" "$STARTUP_RC"
    assert_eq "$scenario: Java does not start after failed upgrade" "" "$(cat "$STARTUP_CASE_DIR/stdout")"
    assert_eq "$scenario: old app remains" "old app" "$(cat "$STARTUP_CASE_DIR/cache/atc.jar")"
    assert_eq "$scenario: old library remains" "old lib" "$(cat "$STARTUP_CASE_DIR/cache/atc-lib.jar")"
    assert_eq "$scenario: old marker remains" "1|v0.1.0" "$(cat "$STARTUP_CASE_DIR/cache/release.txt")"
  done
fi

# ---------------------------------------------------------------------------
echo "--- distro.txt marker: disables cache/wrapper mutations ---"

distro_dir="$TEST_TMP/distro"
distro_home="$distro_dir/home"
distro_cache="$distro_dir/cache"
distro_bin="$distro_dir/bin"
distro_checkout="$distro_dir/checkout"
mkdir -p "$distro_home" "$distro_cache" "$distro_bin" "$distro_checkout/out/dist.dest"
printf 'distro app\n' > "$distro_cache/atc.jar"
printf 'distro lib\n' > "$distro_cache/atc-lib.jar"
printf '1|v0.1.0\n' > "$distro_cache/release.txt"
: > "$distro_cache/distro.txt"
printf 'dev app\n' > "$distro_checkout/out/dist.dest/atc.jar"
printf 'dev lib\n' > "$distro_checkout/out/dist.dest/atc-lib.jar"
cp "$WRAPPER" "$distro_bin/atc"
chmod 755 "$distro_bin/atc"
printf '%s\nexport PATH="%s:$PATH"\n%s\n' "$PATH_MARKER_BEGIN" "$distro_bin" "$PATH_MARKER_END" > "$distro_home/.bashrc"

distro_run() {
  env HOME="$distro_home" ATC_CACHE_DIR="$distro_cache" ATC_INSTALL_DIR="$distro_bin" \
    ATC_NO_ANIMATION=1 bash -c "source '$WRAPPER'; main \"\$@\"" _ "$@"
}

# Empty distro.txt disables setup, update, self update, self uninstall, and dev.
for pair in \
  "setup:atc setup" \
  "update:atc update" \
  "self update:atc self update" \
  "self uninstall:atc self uninstall" \
  "dev:atc dev" \
  "rebuild-cache:atc rebuild-cache"; do
  sub="${pair%%:*}"
  label="${pair#*:}"
  # shellcheck disable=SC2086
  if [[ "$sub" == "dev" ]]; then
    assert_fails "distro.txt disables $label" distro_run dev "$distro_checkout"
    err="$(distro_run dev "$distro_checkout" 2>&1 || true)"
  else
    assert_fails "distro.txt disables $label" distro_run $sub
    err="$(distro_run $sub 2>&1 || true)"
  fi
  assert_contains "distro.txt $label error names package manager" "managed by a package manager" "$err"
  assert_contains "distro.txt $label error names marker path" "$distro_cache/distro.txt" "$err"
done

# None of those disabled commands modified the cache, wrapper, or shell profile.
assert_eq "distro.txt: app jar untouched" "distro app" "$(cat "$distro_cache/atc.jar")"
assert_eq "distro.txt: lib jar untouched" "distro lib" "$(cat "$distro_cache/atc-lib.jar")"
assert_eq "distro.txt: release marker untouched" "1|v0.1.0" "$(cat "$distro_cache/release.txt")"
assert_succeeds "distro.txt: wrapper still present" test -f "$distro_bin/atc"
assert_contains "distro.txt: shell profile untouched" "$PATH_MARKER_BEGIN" "$(cat "$distro_home/.bashrc")"

# Direct helper calls are also refused.
assert_fails "distro.txt disables download_latest_release" \
  env HOME="$distro_home" ATC_CACHE_DIR="$distro_cache" ATC_INSTALL_DIR="$distro_bin" \
    bash -c "source '$WRAPPER'; download_latest_release"
assert_fails "distro.txt disables install_self" \
  env HOME="$distro_home" ATC_CACHE_DIR="$distro_cache" ATC_INSTALL_DIR="$distro_bin" \
    bash -c "source '$WRAPPER'; install_self"
assert_fails "distro.txt disables install_dev_build" \
  env HOME="$distro_home" ATC_CACHE_DIR="$distro_cache" ATC_INSTALL_DIR="$distro_bin" \
    bash -c "source '$WRAPPER'; install_dev_build '$distro_checkout'"
assert_fails "distro.txt disables build_startup_cache" \
  env HOME="$distro_home" ATC_CACHE_DIR="$distro_cache" ATC_INSTALL_DIR="$distro_bin" \
    bash -c "source '$WRAPPER'; build_startup_cache"

# Help commands still work.
assert_succeeds "distro.txt: help still works" distro_run help
assert_succeeds "distro.txt: self help still works" distro_run self help

# Non-empty distro.txt (with or without newline / surrounding spaces) names the distro.
printf 'Nix\n' > "$distro_cache/distro.txt"
err="$(distro_run update 2>&1 || true)"
assert_contains "named distro.txt (Nix) appears in error" "managed by Nix" "$err"
printf '  Homebrew  ' > "$distro_cache/distro.txt"
err="$(distro_run setup 2>&1 || true)"
assert_contains "named distro.txt (trimmed, no newline) appears in error" "managed by Homebrew" "$err"
: > "$distro_cache/distro.txt"

# Interactive startup: no release check, no self-update check, no self-check stamp written.
distro_startup_dir="$distro_dir/startup-check"
mkdir -p "$distro_startup_dir/cache" "$distro_startup_dir/bin"
printf 'distro app\n' > "$distro_startup_dir/cache/atc.jar"
printf 'distro lib\n' > "$distro_startup_dir/cache/atc-lib.jar"
printf '1|v0.1.0\n' > "$distro_startup_dir/cache/release.txt"
printf 'Nix\n' > "$distro_startup_dir/cache/distro.txt"
printf '%s\n' "$FIXTURE_JSON" > "$distro_startup_dir/release.json"
cp "$WRAPPER" "$distro_startup_dir/bin/atc"
chmod 755 "$distro_startup_dir/bin/atc"
printf 'request\n' > "$distro_startup_dir/input"
distro_rc=0
env PATH="$startup_bin:$PATH" ATC_CACHE_DIR="$distro_startup_dir/cache" ATC_INSTALL_DIR="$distro_startup_dir/bin" \
  ATC_CHECK_UPDATES=1 STARTUP_SCENARIO="distro" STARTUP_CASE_DIR="$distro_startup_dir" \
  WRAPPER_UNDER_TEST="$distro_startup_dir/bin/atc" \
  bash "$startup_driver" -C /work < "$distro_startup_dir/input" \
  > "$distro_startup_dir/stdout" 2> "$distro_startup_dir/stderr" || distro_rc=$?
assert_eq "distro startup: launch succeeds" "0" "$distro_rc"
assert_contains "distro startup: app runs" "app:distro app" "$(cat "$distro_startup_dir/stdout")"
assert_contains "distro startup: args forwarded" $'arg:-C\narg:/work' "$(cat "$distro_startup_dir/stdout")"
assert_contains "distro startup: stdin untouched" "stdin:request" "$(cat "$distro_startup_dir/stdout")"
assert_fails "distro startup: no release lookup" test -e "$distro_startup_dir/checks"
assert_fails "distro startup: no self-check stamp written" test -e "$distro_startup_dir/cache/self-check"
assert_eq "distro startup: no update prompts" "" "$(grep -E 'Upgrade now|newer atc wrapper' "$distro_startup_dir/stderr" || true)"

# Startup cache under distro.txt: never builds or rebuilds even when cache dir is writable,
# reuses a pre-built cache only when its key matches, and skips a mismatched pre-built cache.
export JAVA_CALLS="$distro_dir/java-calls.log"
export JAVA_VERSION_CALLS="$distro_dir/java-version-calls.log"
distro_java_bin="$distro_dir/java-bin"
mkdir -p "$distro_java_bin"
write_mock_java "$distro_java_bin/java" 'openjdk version "25.0.4" 2026-07-21 LTS'$'\nOpenJDK Runtime Environment (build test)' \
  'for a in "$@"; do case "$a" in -XX:AOTCacheOutput=*) echo built > "${a#*=}" ;; esac; done'

: > "$JAVA_CALLS"
: > "$JAVA_VERSION_CALLS"
distro_out="$(env PATH="$distro_java_bin:$PATH" HOME="$distro_home" ATC_CACHE_DIR="$distro_cache" \
  ATC_CHECK_UPDATES=0 bash -c "source '$WRAPPER'; main -C /work" 2>&1)"
assert_eq "distro run without startup cache: no training run" "1" "$(java_calls)"
assert_fails "distro run without startup cache: startup dir not created" test -e "$distro_cache/startup"
assert_eq "distro run without startup cache: no AOTCache flag" "" \
  "$(printf '%s\n' "$distro_out" | grep -- 'AOTCache\|startup cache' || true)"

# Pre-build a matching startup cache (as a distro package build step might), then verify
# reuse when options match and no rebuild when options differ.
mkdir -p "$distro_cache/startup"
printf 'prebuilt-aot\n' > "$distro_cache/startup/atc.aot"
env PATH="$distro_java_bin:$PATH" HOME="$distro_home" ATC_CACHE_DIR="$distro_cache" \
  bash -c "source '$WRAPPER'; ensure_java; JVM_OPTS=(); startup_cache_key > '$distro_cache/startup/key.txt'"
key_before="$(cat "$distro_cache/startup/key.txt")"

: > "$JAVA_CALLS"
distro_out="$(env PATH="$distro_java_bin:$PATH" HOME="$distro_home" ATC_CACHE_DIR="$distro_cache" \
  ATC_CHECK_UPDATES=0 bash -c "source '$WRAPPER'; main -C /work" 2>&1)"
assert_eq "distro run with matching pre-built cache: single java call" "1" "$(java_calls)"
assert_contains "distro run with matching pre-built cache: uses AOTCache" \
  "-XX:AOTCache=$distro_cache/startup/atc.aot" "$distro_out"

: > "$JAVA_CALLS"
distro_out="$(env PATH="$distro_java_bin:$PATH" HOME="$distro_home" ATC_CACHE_DIR="$distro_cache" \
  ATC_CHECK_UPDATES=0 bash -c "source '$WRAPPER'; main -Xmx4g -C /work" 2>&1)"
assert_eq "distro run with mismatched JVM opts: no rebuild training run" "1" "$(java_calls)"
assert_eq "distro run with mismatched JVM opts: skips stale AOTCache" "" \
  "$(printf '%s\n' "$distro_out" | grep -- 'AOTCache' || true)"
assert_eq "distro run with mismatched JVM opts: pre-built cache file untouched" "prebuilt-aot" \
  "$(cat "$distro_cache/startup/atc.aot")"
assert_eq "distro run with mismatched JVM opts: pre-built key.txt untouched" "$key_before" \
  "$(cat "$distro_cache/startup/key.txt")"
unset JAVA_CALLS JAVA_VERSION_CALLS

# Missing jars under distro.txt do not suggest disabled setup/update commands.
distro_empty_cache="$distro_dir/empty-cache"
mkdir -p "$distro_empty_cache"
: > "$distro_empty_cache/distro.txt"
err="$(env PATH="$distro_java_bin:$PATH" HOME="$distro_home" ATC_CACHE_DIR="$distro_empty_cache" \
  bash -c "source '$WRAPPER'; main" 2>&1 || true)"
assert_contains "distro missing jars: reports missing jars" "No ATC jars were found" "$err"
assert_eq "distro missing jars: does not suggest setup/update" "" \
  "$(printf '%s\n' "$err" | grep -E 'atc setup|atc update' || true)"

# ---------------------------------------------------------------------------
echo "--- rebuild-cache subcommand ---"

assert_eq "rebuild-cache is present in help" "1" "$(main help | grep -Fc 'atc rebuild-cache' || true)"

rc_dir="$TEST_TMP/rebuild-cache"
rc_cache="$rc_dir/cache"
rc_java_bin="$rc_dir/java-bin"
rc_fail_bin="$rc_dir/java-fail-bin"
mkdir -p "$rc_cache" "$rc_java_bin" "$rc_fail_bin"
printf 'app\n' > "$rc_cache/atc.jar"
printf 'lib\n' > "$rc_cache/atc-lib.jar"
printf '1|v0.1.0\n' > "$rc_cache/release.txt"
export JAVA_CALLS="$rc_dir/java-calls.log"
export JAVA_VERSION_CALLS="$rc_dir/java-version-calls.log"
write_mock_java "$rc_java_bin/java" 'openjdk version "25.0.4" 2026-07-21 LTS'$'\nOpenJDK Runtime Environment (build test)' \
  'for a in "$@"; do case "$a" in -XX:AOTCacheOutput=*) echo rebuilt > "${a#*=}" ;; esac; done'
write_mock_java "$rc_fail_bin/java" 'openjdk version "25.0.4" 2026-07-21 LTS'$'\nOpenJDK Runtime Environment (build test)' ''

# Builds only the startup cache (training run only, no app launch).
: > "$JAVA_CALLS"
rc_err="$(env PATH="$rc_java_bin:$PATH" ATC_CACHE_DIR="$rc_cache" ATC_STARTUP_CACHE=0 \
  bash -c "source '$WRAPPER'; main rebuild-cache" 2>&1)"
assert_contains "rebuild-cache announces cache build" "preparing the JVM startup cache" "$rc_err"
assert_eq "rebuild-cache runs only the training invocation" "1" "$(java_calls)"
assert_contains "rebuild-cache invokes AOTCacheOutput" "-XX:AOTCacheOutput=$rc_cache/startup/atc.aot" "$(cat "$JAVA_CALLS")"
assert_eq "rebuild-cache writes cache file" "rebuilt" "$(cat "$rc_cache/startup/atc.aot")"
assert_succeeds "rebuild-cache writes key.txt" test -f "$rc_cache/startup/key.txt"

# A subsequent run reuses the pre-built cache with a single java call.
: > "$JAVA_CALLS"
rc_out="$(env PATH="$rc_java_bin:$PATH" ATC_CACHE_DIR="$rc_cache" ATC_CHECK_UPDATES=0 \
  bash -c "source '$WRAPPER'; main -C /work" 2>&1)"
assert_eq "run after rebuild-cache reuses cache" "1" "$(java_calls)"
assert_contains "run after rebuild-cache passes AOTCache" "-XX:AOTCache=$rc_cache/startup/atc.aot" "$rc_out"

# Calling rebuild-cache again forces a rebuild even when the cache is already current.
printf 'stale-content\n' > "$rc_cache/startup/atc.aot"
: > "$JAVA_CALLS"
env PATH="$rc_java_bin:$PATH" ATC_CACHE_DIR="$rc_cache" \
  bash -c "source '$WRAPPER'; main rebuild-cache" >/dev/null 2>&1
assert_eq "rebuild-cache forces rebuild when already current" "1" "$(java_calls)"
assert_eq "rebuild-cache overwrote cache file" "rebuilt" "$(cat "$rc_cache/startup/atc.aot")"

# Supports JVM heap flags (-Xmx/-Xms) and ATC_JAVA_OPTS, and rejects other arguments.
: > "$JAVA_CALLS"
env PATH="$rc_java_bin:$PATH" ATC_CACHE_DIR="$rc_cache" ATC_JAVA_OPTS="-Dfoo=bar" \
  bash -c "source '$WRAPPER'; main rebuild-cache -Xmx4g" >/dev/null 2>&1
assert_eq "rebuild-cache -Xmx4g runs training once" "1" "$(java_calls)"
assert_contains "rebuild-cache records ATC_JAVA_OPTS and -Xmx in key.txt" $'-Dfoo=bar\n-Xmx4g' "$(cat "$rc_cache/startup/key.txt")"

assert_fails "rebuild-cache rejects unexpected arguments" \
  env PATH="$rc_java_bin:$PATH" ATC_CACHE_DIR="$rc_cache" \
    bash -c "source '$WRAPPER'; main rebuild-cache --help"
err="$(env PATH="$rc_java_bin:$PATH" ATC_CACHE_DIR="$rc_cache" \
  bash -c "source '$WRAPPER'; main rebuild-cache extra" 2>&1 || true)"
assert_contains "rebuild-cache unexpected arg error" "only accepts JVM heap flags" "$err"

# Fails cleanly and removes key.txt when the cache file is not produced.
rm -rf "$rc_cache/startup"
rc_fail_err="$(env PATH="$rc_fail_bin:$PATH" ATC_CACHE_DIR="$rc_cache" \
  bash -c "source '$WRAPPER'; main rebuild-cache" 2>&1 || true)"
assert_fails "rebuild-cache fails when JDK does not create cache" \
  env PATH="$rc_fail_bin:$PATH" ATC_CACHE_DIR="$rc_cache" \
    bash -c "source '$WRAPPER'; main rebuild-cache"
assert_fails "rebuild-cache failure omits 'running without it'" grep -Fq "running without it" <<< "$rc_fail_err"
assert_fails "rebuild-cache failure leaves no key.txt" test -e "$rc_cache/startup/key.txt"
assert_fails "rebuild-cache failure leaves no cache file" test -e "$rc_cache/startup/atc.aot"
unset JAVA_CALLS JAVA_VERSION_CALLS

echo "--- GITHUB_TOKEN stdin curl config ---"
tok_dir="$TEST_TMP/github-token-curl"
mkdir -p "$tok_dir/bin"
cat > "$tok_dir/bin/curl" <<'EOF'
#!/usr/bin/env bash
set -euo pipefail
out=""
has_stdin_cfg=0
while [[ $# -gt 0 ]]; do
  case "$1" in
    --config)
      [[ "${2:-}" == "-" ]] && has_stdin_cfg=1
      shift 2 ;;
    -o) out="${2:-}"; shift 2 ;;
    *) shift ;;
  esac
done
[[ "$has_stdin_cfg" -eq 1 ]] || { echo "missing --config -" >&2; exit 2; }
cat > "${TOK_CAPTURE}"
if [[ -n "$out" ]]; then
  printf '#!/usr/bin/env bash\n' > "$out"
else
  printf '{"id":1,"tag_name":"v0.1.0","assets":[]}\n200'
fi
EOF
chmod +x "$tok_dir/bin/curl"
tok_json="$(env PATH="$tok_dir/bin:$PATH" GITHUB_TOKEN="ghp_testToken123" TOK_CAPTURE="$tok_dir/rel.cfg" \
  bash -c "source '$WRAPPER'; release_json")"
assert_contains "release_json succeeds with GITHUB_TOKEN via stdin config" '"tag_name":"v0.1.0"' "$tok_json"
assert_eq "release_json writes Authorization header to curl stdin" \
  'header = "Authorization: Bearer ghp_testToken123"' "$(cat "$tok_dir/rel.cfg")"
env PATH="$tok_dir/bin:$PATH" GITHUB_TOKEN="ghp_testToken123" TOK_CAPTURE="$tok_dir/self.cfg" \
  bash -c "source '$WRAPPER'; download_latest_self '$tok_dir/out.sh'"
assert_eq "download_latest_self writes Authorization header to curl stdin" \
  'header = "Authorization: Bearer ghp_testToken123"' "$(cat "$tok_dir/self.cfg")"

# ---------------------------------------------------------------------------
echo
echo "passed: $pass_count, failed: $fail_count"
[[ "$fail_count" -eq 0 ]]
