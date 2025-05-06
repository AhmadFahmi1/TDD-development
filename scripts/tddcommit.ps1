<#
Run `cabal v2-test`, append the output to test-log.txt,
then commit and push.  Works no matter where you call it from.
#>

$ErrorActionPreference = "Stop"

# ---------- 1.  Find the repo root ------------------------------------
# Rule: repo root is the nearest parent that contains either .git or a *.cabal file
function Get-RepoRoot {
    $Here = Get-Location
    while ($true) {
        if (Test-Path ".git" -PathType Container -ErrorAction SilentlyContinue) { return (Get-Location) }
        if (Test-Path "*.cabal" -PathType Leaf       -ErrorAction SilentlyContinue) { return (Get-Location) }
        if ($Here.Path -eq (Split-Path $Here.Path -Parent)) { break }  # reached filesystem root
        Set-Location ..
        $Here = Get-Location
    }
    throw "Not inside a Haskell project that has a .cabal file!"
}

$OriginalDir = Get-Location
try {
    $RepoRoot = Get-RepoRoot
    Write-Host "Running in: $($RepoRoot.Path)" -ForegroundColor Cyan
    Set-Location $RepoRoot
}
catch {
    Write-Error $_
    exit 1
}

# ---------- 2.  Ensure cabal.project exists ---------------------------
if (-not (Test-Path "cabal.project")) {
    'packages: .' | Set-Content -Encoding utf8 -NoNewline cabal.project
}

# ---------- 3.  Run the test‑suite ------------------------------------
$LogFile   = "test-log.txt"
$TimeStamp = Get-Date -Format "yyyy-MM-dd HH:mm:ss"

"`n===== $TimeStamp =====" | Out-File -FilePath $LogFile -Append
# $cabalOut = & cabal v2-test `
#               --project-file="$RepoRoot\cabal.project" `
#               --test-show-details=direct 2>&1
$cabalOut = cabal v2-test --project-file=./cabal.project --test-show-details=direct

$cabalOut  | Tee-Object -FilePath $LogFile -Append
$Status    = $LASTEXITCODE

# ---------- 4.  Build commit message ----------------------------------
$CommitNo  = (git rev-list --count HEAD).Trim()
$TestCount = (Select-String -Path $LogFile -Pattern '^### BEGIN TEST' | Measure-Object).Count
$ImplFlag  = if ($Status -eq 0) { 1 } else { 0 }

# ---------- 5.  Commit & push -----------------------------------------
git add -A
git commit -m "commit $CommitNo  test $TestCount  implementation $ImplFlag"
git push origin HEAD

# ---------- 6.  Return test exit code ---------------------------------
Set-Location $OriginalDir
exit $Status
