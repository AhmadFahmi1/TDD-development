[CmdletBinding()]
param(
    [string]$Message
)

$ErrorActionPreference = "Stop"

function Get-RepoRoot {
    $Here = Get-Location
    while ($true) {
        if (Test-Path ".git" -PathType Container -ErrorAction SilentlyContinue) { return (Get-Location) }
        if (Test-Path "*.cabal" -PathType Leaf       -ErrorAction SilentlyContinue) { return (Get-Location) }
        if ($Here.Path -eq (Split-Path $Here.Path -Parent)) { break }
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

if (-not (Test-Path "cabal.project")) {
    'packages: .' | Set-Content -Encoding utf8 -NoNewline cabal.project
}

$LogFile   = "test-log.txt"
$TimeStamp = Get-Date -Format "yyyy-MM-dd HH:mm:ss"

"`n===== $TimeStamp =====" | Out-File -FilePath $LogFile -Append

$cabalOut = cabal v2-test --test-show-details=direct
$cabalOut | Tee-Object -FilePath $LogFile -Append
$Status = $LASTEXITCODE

# compute auto-message parts
$CommitNo  = (git rev-list --count HEAD).Trim()
$TestCount = (Select-String -Path $LogFile -Pattern '^### BEGIN TEST' | Measure-Object).Count
$ImplFlag  = if ($Status -eq 0) { 1 } else { 0 }

# decide final commit message
if ($PSBoundParameters.ContainsKey('Message') -and $Message) {
    $CommitMsg = $Message
} else {
    $CommitMsg = "commit $CommitNo  test $TestCount  implementation $ImplFlag"
}

git add -A
git commit -m $CommitMsg
git push origin HEAD

Set-Location $OriginalDir
exit $Status
