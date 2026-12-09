$AppExeFilePath = ".\src\O2\o2.exe"
$SetupScriptFilePath = ".\setup\O2.iss"
$TestResultsFilePath = ".\test-results.md"

# Run the tests

.\src\Tests\Win32\Release\O2TestProject.exe -xml:$TestResultsFilePath

if ($LASTEXITCODE -ne 0) {
  Exit 1
}

# Compress the main executable file

upx --compress-icons=0 $AppExeFilePath

# Build the installer file

iscc $SetupScriptFilePath
