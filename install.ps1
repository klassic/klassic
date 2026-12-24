# Klassic installer for Windows:
#
#   irm https://raw.githubusercontent.com/klassic/klassic/main/install.ps1 | iex
#
# Downloads the latest release klassic.exe into ~\.klassic\bin, after comparing
# it with the checksum of the release. It takes the same settings as
# install.sh: KLASSIC_VERSION, KLASSIC_HOME and KLASSIC_DOWNLOAD_URL.
$ErrorActionPreference = "Stop"
# Windows PowerShell 5.1 downloads many times slower while it draws progress.
$ProgressPreference = "SilentlyContinue"

$repo = "klassic/klassic"
$root = if ($env:KLASSIC_HOME) { $env:KLASSIC_HOME } else { Join-Path $env:USERPROFILE ".klassic" }
$installDir = Join-Path $root "bin"
$downloads = if ($env:KLASSIC_DOWNLOAD_URL) { $env:KLASSIC_DOWNLOAD_URL } else { "https://github.com/$repo/releases/download" }

if ([System.Environment]::Is64BitOperatingSystem -eq $false) {
    throw "no prebuilt binary for 32-bit Windows (try: cargo install --git https://github.com/$repo)"
}

$tag = $env:KLASSIC_VERSION
if (-not $tag) {
    if ($env:KLASSIC_DOWNLOAD_URL) { throw "KLASSIC_DOWNLOAD_URL needs KLASSIC_VERSION" }
    # The page of the latest release redirects to its tag. The API would say it
    # too, but answers only so many questions an hour.
    $response = (Invoke-WebRequest "https://github.com/$repo/releases/latest" -UseBasicParsing).BaseResponse
    # Windows PowerShell 5.1 and PowerShell 7 keep the final address elsewhere.
    $address = if ($response.ResponseUri) { $response.ResponseUri } else { $response.RequestMessage.RequestUri }
    $tag = $address.AbsoluteUri.Split("/")[-1]
}
if ($tag -notmatch '^v[0-9]') {
    throw "'$tag' is not a release like v0.11.0"
}

$asset = "klassic-$tag-x86_64-pc-windows-msvc.zip"
New-Item -ItemType Directory -Force -Path $installDir | Out-Null
# On the disk it is installed to, so that the last step only renames the file:
# an installation that fails leaves the one before as it was.
$work = Join-Path $installDir ".installing-$PID"
New-Item -ItemType Directory -Force -Path $work | Out-Null
try {
    $zip = Join-Path $work $asset
    Write-Host "downloading klassic $tag (x86_64-pc-windows-msvc)..."
    Invoke-WebRequest "$downloads/$tag/$asset" -OutFile $zip -UseBasicParsing

    if ($tag -match '^v0\.([0-9]|10)\.') {
        Write-Host "note: releases before v0.11.0 have no checksums to compare with"
    } else {
        $sums = Join-Path $work "SHA256SUMS"
        Invoke-WebRequest "$downloads/$tag/SHA256SUMS" -OutFile $sums -UseBasicParsing
        $expected = Get-Content $sums | ForEach-Object {
            $sum, $name = -split $_
            if ($name -eq $asset) { $sum }
        }
        if (-not $expected) { throw "the checksums of $tag do not name $asset" }
        if ((Get-FileHash $zip -Algorithm SHA256).Hash -ne $expected) {
            throw "$asset does not have the checksum of the release"
        }
    }

    Expand-Archive -Path $zip -DestinationPath $work -Force
    $new = Join-Path $work "klassic.exe"

    # The new compiler proves itself by building and running a program. A file
    # (not -e) sidesteps the way Windows PowerShell 5.1 mangles quotes.
    $probe = Join-Path $work "probe.kl"
    Set-Content -Path $probe -Value 'println("klassic " + "is " + "alive")' -Encoding Ascii
    $alive = & $new $probe
    if ($alive -ne "klassic is alive") {
        throw "the downloaded klassic.exe failed its self-check (got: $alive)"
    }
    $version = & $new --version

    $klassic = Join-Path $installDir "klassic.exe"
    # A program that is running, such as `klassic lsp` in an editor, can be
    # renamed but not replaced.
    $old = Join-Path $installDir "klassic.old.exe"
    Remove-Item $old -Force -ErrorAction SilentlyContinue
    if (Test-Path $klassic) { Move-Item $klassic $old -Force }
    Move-Item $new $klassic
    Remove-Item $old -Force -ErrorAction SilentlyContinue
} finally {
    Remove-Item $work -Recurse -Force -ErrorAction SilentlyContinue
}
Write-Host "installed: $version -> $installDir"

$onPath = ($env:Path -split ";") -contains $installDir
if (-not $onPath) {
    Write-Host ""
    Write-Host "add it to your PATH (persists for your user):"
    Write-Host "  [Environment]::SetEnvironmentVariable('Path', [Environment]::GetEnvironmentVariable('Path', 'User') + ';$installDir', 'User')"
}
