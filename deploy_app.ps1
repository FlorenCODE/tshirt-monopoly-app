$ErrorActionPreference = "Stop"

$repoOwner = "FlorenCODE"
$repoName  = "tshirt-monopoly-app"

Write-Host "Step 1. Exporting Shinylive app..."
& "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" deploy_app.R

if (-not (Test-Path ".git")) {
    Write-Host "Step 2. Initializing local git repository..."
    git init
    git branch -M main
}

if (-not (Test-Path "README.md")) {
    "Shinylive app deployment repo." | Out-File -Encoding utf8 README.md
}

Write-Host "Step 3. Staging files..."
git add .

$timestamp = Get-Date -Format "yyyy-MM-dd HH:mm:ss"
git commit -m "Update app export $timestamp" 2>$null
if ($LASTEXITCODE -ne 0) {
    Write-Host "No new commit created. Continuing anyway."
}

$remoteExists = $false
try {
    git remote get-url origin | Out-Null
    $remoteExists = $true
} catch {
    $remoteExists = $false
}

if (-not $remoteExists) {
    Write-Host "Step 4. Creating GitHub repository and pushing..."
    gh repo create "$repoOwner/$repoName" --public --source=. --remote=origin --push
} else {
    Write-Host "Step 4. Pushing updates..."
    git push origin main
}

Write-Host ""
Write-Host "Done."
Write-Host "If GitHub Pages is already set to publish from main /docs, your site will update automatically."
Write-Host "Expected site URL:"
Write-Host "https://$repoOwner.github.io/$repoName/"