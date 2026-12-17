$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.IO.Compression.FileSystem
Set-Location (Join-Path $PSScriptRoot '../..')
$sourceRoot = (Get-Location).Path
$version = (Select-String -Path 'analysis/DESCRIPTION' -Pattern '^Version:\s*(.+)$').Matches[0].Groups[1].Value.Trim()
$ollamaVersion = '0.40.21'
$repoUrl = 'https://github.com/rustlluk/scRNA-Studio'
$stage = Join-Path ([System.IO.Path]::GetTempPath()) "scrna-studio-$PID"
$payload = Join-Path $stage 'payload'
$dist = Join-Path $sourceRoot 'dist'

function Assert-Success {
    param([string]$Step, [int]$ExitCode)
    if ($ExitCode -ne 0) { throw "$Step failed with exit code $ExitCode" }
}

try {
    New-Item -ItemType Directory -Force $payload, $dist, "$payload/app", "$payload/library" | Out-Null

    $setup = Join-Path $stage 'R-install.exe'
    Invoke-WebRequest -Uri 'https://cloud.r-project.org/bin/windows/base/old/4.6.2/R-4.6.2-win.exe' -OutFile $setup
    if ((Get-FileHash $setup -Algorithm SHA256).Hash -ne 'b0b0053baa1963b6d8a28c9642d50107ef9ce2f41c8b9a90e952846c8918b38a') {
        throw 'The downloaded R installer checksum differs from the pinned runtime.'
    }
    $runtime = Join-Path $payload 'runtime'
    $process = Start-Process -FilePath $setup -Wait -PassThru -ArgumentList @(
        '/VERYSILENT', '/SUPPRESSMSGBOXES', '/NORESTART', '/NOREGISTRY', '/NOICONS', "/DIR=`"$runtime`"")
    Assert-Success 'Bundling R' $process.ExitCode
    Get-ChildItem -Path $runtime -Filter 'unins*' -File | Remove-Item

    $rscript = Join-Path $runtime 'bin/x64/Rscript.exe'
    $r = Join-Path $runtime 'bin/x64/R.exe'
    $env:R_LIBS_USER = Join-Path $payload 'library'
    $env:R_LIBS_SITE = $env:R_LIBS_USER
    $env:R_LIBS = $env:R_LIBS_USER
    & $rscript --vanilla packaging/restore.R renv.lock $env:R_LIBS_USER 'https://p3m.dev/cran/2026-12-10'
    Assert-Success 'Restoring the locked packages' $LASTEXITCODE
    & $r CMD INSTALL "--library=$env:R_LIBS_USER" analysis
    Assert-Success 'Installing scRNAStudio' $LASTEXITCODE
    Copy-Item app.R, run-app.R, ui, www, demo -Destination "$payload/app" -Recurse
    & python packaging/bundle-desktop.py $payload
    Assert-Success 'Bundling the desktop application' $LASTEXITCODE
    Copy-Item renv.lock, LICENSE, THIRD_PARTY_LICENSES.md, packaging/windows/launch.cmd, packaging/windows/scrna-studio.ico -Destination $payload

    $ollamaArchive = Join-Path $stage 'ollama-windows-amd64.zip'
    $ollama = Join-Path $payload 'ollama'
    Invoke-WebRequest -Uri "https://github.com/ollama/ollama/releases/download/v$ollamaVersion/ollama-windows-amd64.zip" -OutFile $ollamaArchive
    if ((Get-FileHash $ollamaArchive -Algorithm SHA256).Hash -ne 'fa72024c5efea1161a595d09838e045f2a100feb8ab0c01f4d5b3c9d92c64130') {
        throw 'The downloaded Ollama archive checksum differs from the pinned runtime.'
    }
    New-Item -ItemType Directory -Force $ollama | Out-Null
    Invoke-WebRequest -Uri "https://raw.githubusercontent.com/ollama/ollama/v$ollamaVersion/LICENSE" -OutFile "$ollama/LICENSE"

    $releaseBase = "$repoUrl/releases/download/v$version"
    $cudaBackends = @()
    $archive = [System.IO.Compression.ZipFile]::OpenRead($ollamaArchive)
    try {
        # Keep CPU backends, helpers, licenses and Vulkan in the base installer.
        foreach ($entry in $archive.Entries) {
            $relative = $entry.FullName.Replace('\', '/')
            if ($entry.Name -and $relative -match '^(ollama\.exe|lib/ollama/(vulkan/)?[^/]+)$') {
                $destination = Join-Path $ollama $relative
                New-Item -ItemType Directory -Force (Split-Path -Parent $destination) | Out-Null
                [System.IO.Compression.ZipFileExtensions]::ExtractToFile($entry, $destination, $true)
            }
        }
        if (!(Test-Path "$ollama/ollama.exe" -PathType Leaf) -or
            !(Test-Path "$ollama/lib/ollama/llama-server.exe" -PathType Leaf) -or
            !(Test-Path "$ollama/lib/ollama/vulkan/ggml-vulkan.dll" -PathType Leaf)) {
            throw 'The standalone Ollama archive did not contain the expected CPU and Vulkan runtime.'
        }
        if ((Test-Path "$ollama/lib/ollama/cuda_v12") -or (Test-Path "$ollama/lib/ollama/cuda_v13")) {
            throw 'Base Windows installer must not bundle CUDA backends.'
        }

        # Split optional CUDA 13 and CUDA 12 backends into separate verified ZIP archives.
        foreach ($cuda in 13, 12) {
            $cudaStage = Join-Path $stage "cuda_v$cuda"
            $cudaDir = Join-Path $cudaStage "cuda_v$cuda"
            $noticesDir = Join-Path $cudaStage 'notices'
            New-Item -ItemType Directory -Force $cudaDir, $noticesDir | Out-Null

            $prefix = "lib/ollama/cuda_v$cuda/"
            foreach ($entry in $archive.Entries) {
                $relative = $entry.FullName.Replace('\', '/')
                if ($entry.Name -and $relative.StartsWith($prefix)) {
                    $sub = $relative.Substring($prefix.Length)
                    $dest = Join-Path $cudaDir $sub
                    New-Item -ItemType Directory -Force (Split-Path -Parent $dest) | Out-Null
                    [System.IO.Compression.ZipFileExtensions]::ExtractToFile($entry, $dest, $true)
                }
            }
            $requiredDlls = @('ggml-cuda.dll', "cudart64_$cuda.dll", "cublas64_$cuda.dll", "cublasLt64_$cuda.dll")
            foreach ($dll in $requiredDlls) {
                if (!(Test-Path "$cudaDir/$dll" -PathType Leaf) -or (Get-Item "$cudaDir/$dll").Length -le 0) {
                    throw "Ollama CUDA $cuda is missing $dll."
                }
            }

            Copy-Item "$ollama/LICENSE" -Destination "$noticesDir/OLLAMA_LICENSE"
            if (Test-Path "$ollama/lib/ollama/LLAMA_CPP_LICENSE" -PathType Leaf) {
                Copy-Item "$ollama/lib/ollama/LLAMA_CPP_LICENSE" -Destination "$noticesDir/LLAMA_CPP_LICENSE"
            }
            Copy-Item 'packaging/CUDA_NOTICE.txt' -Destination "$noticesDir/CUDA_NOTICE.txt"
            Copy-Item 'THIRD_PARTY_LICENSES.md' -Destination "$noticesDir/THIRD_PARTY_LICENSES.md"

            $unpackedBytes = [int64]((Get-ChildItem -Path $cudaStage -Recurse -File | Measure-Object -Property Length -Sum).Sum)
            $filename = "scrna-studio-ollama-$ollamaVersion-windows-x64-cuda$cuda.zip"
            $zipPath = Join-Path $dist $filename
            if (Test-Path $zipPath) { Remove-Item -Force $zipPath }
            [System.IO.Compression.ZipFile]::CreateFromDirectory(
                $cudaStage,
                $zipPath,
                [System.IO.Compression.CompressionLevel]::Optimal,
                $false
            )
            $sizeBytes = [int64](Get-Item $zipPath).Length
            if ($sizeBytes -le 0 -or $sizeBytes -ge 2147483648) {
                throw "Invalid archive size for ${filename}: $sizeBytes"
            }
            $sha256 = (Get-FileHash $zipPath -Algorithm SHA256).Hash.ToLowerInvariant()
            Remove-Item -Recurse -Force $cudaStage

            $cudaBackends += [ordered]@{
                id = "cuda$cuda"
                label = "CUDA $cuda"
                cuda_major = $cuda
                subdir = "cuda_v$cuda"
                filename = $filename
                url = "$releaseBase/$filename"
                format = 'zip'
                size_bytes = $sizeBytes
                unpacked_bytes = $unpackedBytes
                sha256 = $sha256
                min_driver = if ($cuda -eq 13) { '580.65' } else { '551.61' }
                min_compute_cap = if ($cuda -eq 13) { '7.5' } else { '5.0' }
                legacy_compute_cap_below = if ($cuda -eq 13) { $null } else { '7.0' }
                min_driver_legacy = if ($cuda -eq 13) { $null } else { '570.0' }
                required_files = $requiredDlls
            }
        }
    } finally {
        $archive.Dispose()
        Remove-Item $ollamaArchive -ErrorAction SilentlyContinue
    }

    $manifest = [ordered]@{
        schema_version = 1
        studio_version = $version
        ollama_version = $ollamaVersion
        platform = 'windows-x64'
        release_base_url = $releaseBase
        backends = $cudaBackends
    }
    $manifestJson = $manifest | ConvertTo-Json -Depth 6
    [System.IO.File]::WriteAllText(
        (Join-Path $ollama 'cuda-manifest.json'),
        $manifestJson + "`n",
        [System.Text.UTF8Encoding]::new($false)
    )

    $compilerSetup = Join-Path $stage 'innosetup-6.7.4.exe'
    $compiler = Join-Path $stage 'compiler'
    Invoke-WebRequest -Uri 'https://github.com/jrsoftware/issrc/releases/download/is-6_7_4/innosetup-6.7.4.exe' -OutFile $compilerSetup
    if ((Get-FileHash $compilerSetup -Algorithm SHA256).Hash -ne 'a549929319f9120716677c685535ca4671e4b937b5fdc87e2585f32d8eb30e8c') {
        throw 'The downloaded Inno Setup checksum differs from the pinned compiler.'
    }
    $process = Start-Process -FilePath $compilerSetup -Wait -PassThru -ArgumentList @(
        '/PORTABLE=1', '/VERYSILENT', '/SUPPRESSMSGBOXES', '/NORESTART', "/DIR=`"$compiler`"")
    Assert-Success 'Preparing Inno Setup' $process.ExitCode
    $iscc = Join-Path $compiler 'ISCC.exe'
    & $iscc "/DPayload=$payload" "/DOutputFolder=$dist" "/DAppVersion=$version" packaging/windows/scrna-studio.iss
    Assert-Success 'Building the Windows installer' $LASTEXITCODE
} finally {
    Remove-Item -Recurse -Force $stage -ErrorAction SilentlyContinue
}
