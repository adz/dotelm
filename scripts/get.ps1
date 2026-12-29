# Installs the newest release of dotelm for this user, on 64-bit Windows 10 or later:
#   irm https://raw.githubusercontent.com/adz/dotelm/main/scripts/get.ps1 | iex
# DOTELM_PACKAGE names a package to install in place of the newest, and DOTELM_PREFIX another folder.
& {
    $ErrorActionPreference = "Stop"
    $ProgressPreference = "SilentlyContinue"
    $name = "dotelm-win-x64.zip"
    $folder = if ($env:DOTELM_PREFIX) { $env:DOTELM_PREFIX } else { "$env:LOCALAPPDATA\Programs" }
    $fresh = "$folder\dotelm.new"
    if (Test-Path "$folder\dotelm") {
        throw "dotelm is in $folder\dotelm already. Run: dotelm upgrade"
    }
    New-Item -ItemType Directory -Force $fresh | Out-Null
    $package = $env:DOTELM_PACKAGE
    if (-not $package) {
        [Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12
        $release = Invoke-RestMethod "https://api.github.com/repos/adz/dotelm/releases/latest"
        $file = $release.assets | Where-Object { $_.name -eq $name }
        if (-not $file -or -not $file.digest) { throw "The newest release has no $name with a checksum." }
        $package = "$fresh\$name"
        Invoke-WebRequest $file.browser_download_url -OutFile $package -UseBasicParsing
        $found = "sha256:" + (Get-FileHash $package -Algorithm SHA256).Hash.ToLowerInvariant()
        if ($found -ne $file.digest) { throw "The download is damaged. Nothing was installed." }
    }
    Expand-Archive $package $fresh -Force
    & "$fresh\dotelm\dotelm.exe" --version
    if ($LASTEXITCODE -ne 0) { throw "dotelm does not run here. It needs .NET 10 or 11: https://dotnet.microsoft.com/download" }
    Move-Item "$fresh\dotelm" "$folder\dotelm"
    $path = [Environment]::GetEnvironmentVariable("Path", "User")
    if (($path -split ";") -notcontains "$folder\dotelm") {
        [Environment]::SetEnvironmentVariable("Path", "$path;$folder\dotelm".TrimStart(";"), "User")
    }
    $env:Path += ";$folder\dotelm"
    Write-Output "Installed $folder\dotelm. In a new window, try: dotelm new shop"
}
