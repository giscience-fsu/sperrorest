$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $false

# Test each candidate in a fresh R process. Export the selected locale so
# future multisession workers start with the same character encoding.
$candidates = if ($IsWindows) {
    @('.UTF-8', 'English_United States.utf8')
} else {
    @('C.UTF-8', 'en_US.UTF-8', 'UTF-8')
}
$candidates += @($env:LC_ALL, $env:LC_CTYPE, $env:LANG)
$original = $env:LC_ALL
$probe = "ok <- nzchar(suppressWarnings(Sys.setlocale('LC_CTYPE', Sys.getenv('LC_ALL')))) && isTRUE(l10n_info()[['UTF-8']]); quit(status = if (ok) 0L else 1L)"
foreach ($candidate in ($candidates | Where-Object { $_ } | Select-Object -Unique)) {
    $env:LC_ALL = $candidate
    & Rscript --vanilla -e $probe
    if ($LASTEXITCODE -eq 0) {
        if ($env:GITHUB_ENV) {
            "LC_ALL=$candidate" | Add-Content -LiteralPath $env:GITHUB_ENV -Encoding utf8
        }
        Write-Output "Using UTF-8 locale $candidate"
        return
    }
}
$env:LC_ALL = $original
throw 'No tested locale provides UTF-8 character handling in this R installation.'
