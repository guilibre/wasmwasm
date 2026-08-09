param(
    [Parameter(Position = 0)]
    [int]$Jobs = 0
)

$ErrorActionPreference = "Stop"

function Invoke-CMake {
    cmake @args
    if ($LASTEXITCODE -ne 0) {
        throw "cmake failed with exit code $LASTEXITCODE"
    }
}

function Invoke-Compose {
    & $engine compose -f docker-compose.dev.yml @args
    if ($LASTEXITCODE -ne 0) {
        throw "$engine compose failed with exit code $LASTEXITCODE"
    }
}

$exitCode = 1
Push-Location -Path (Join-Path $PSScriptRoot "backend")
try {
    if (-not (Test-Path ".env")) {
        throw "backend/.env not found. Copy backend/.env.example to backend/.env and fill it in."
    }

    foreach ($line in Get-Content ".env" -Encoding UTF8) {
        if ($line -match '^\s*([A-Za-z_][A-Za-z0-9_]*)=(.*)$') {
            $name = $Matches[1]
            $value = $Matches[2]
            if ($value -match '^"(.*)"$' -or $value -match "^'(.*)'$") {
                $value = $Matches[1]
            }
            [Environment]::SetEnvironmentVariable($name, $value, "Process")
        }
    }

    $usesLocalDb = $env:DB_CONNECT_STRING -match '^(//)?(localhost|127\.0\.0\.1)[:/]'
    if ($usesLocalDb) {
        $engine = "docker", "podman" |
            Where-Object { Get-Command $_ -ErrorAction SilentlyContinue } |
            Select-Object -First 1
        if (-not $engine) {
            throw "docker or podman is required to run the local database."
        }
        Invoke-Compose up -d --build oracle-dev
    }
    else {
        Write-Host "DB_CONNECT_STRING is not local: skipping database startup and migrations."
    }

    if (-not (Test-Path "build/CMakeCache.txt")) {
        Invoke-CMake -S . -B build "-DCMAKE_BUILD_TYPE=Release"
    }

    if ($Jobs -gt 0) {
        Invoke-CMake --build build --config Release --parallel $Jobs
    }
    else {
        Invoke-CMake --build build --config Release
    }

    if ($usesLocalDb) {
        Invoke-Compose exec -T oracle-dev bash /opt/backwasm/db/migrate.sh
    }

    $clientPath = Join-Path $PWD "vendor/instantclient"
    $env:PATH = $clientPath + [IO.Path]::PathSeparator + $env:PATH

    $candidates = "build/backwasm.exe", "build/Release/backwasm.exe", "build/backwasm"
    $binary = $candidates | Where-Object { Test-Path $_ } | Select-Object -First 1
    if (-not $binary) {
        throw "backwasm binary not found in backend/build"
    }

    & (Resolve-Path $binary).Path
    $exitCode = $LASTEXITCODE
}
catch {
    Write-Host "Error: $_"
}
finally {
    Pop-Location
}
exit $exitCode
