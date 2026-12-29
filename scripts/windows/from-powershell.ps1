# Runs a program and shows what PowerShell caught of it: from-powershell.ps1 PROGRAM ARGUMENT...
$program, $rest = $args
$said = & $program @rest 2>&1
$code = $LASTEXITCODE
$said | ForEach-Object { "$_" }
exit $code
