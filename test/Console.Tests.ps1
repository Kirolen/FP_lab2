$ErrorActionPreference = 'Stop'
Push-Location (Split-Path $PSScriptRoot -Parent)
try {
    & cabal build exe:discrete-log --offline
    if ($LASTEXITCODE -ne 0) { throw 'Build failed.' }
    $solverPath = (& cabal list-bin exe:discrete-log --offline).Trim()
    if ($LASTEXITCODE -ne 0) { throw 'Cannot locate executable.' }
    $scenarios = @(
        @{ Name = 'Sequential input'; Args = ''; Input = "2`n8`n13`n1`n"; Exit = 0; Expected = @('x = 3') },
        @{ Name = 'Parallel input'; Args = '+RTS -N2 -RTS'; Input = "2`n8`n13`n2`n3`n"; Exit = 0; Expected = @('Requested workers: 3', 'GHC capabilities: 2', 'x = 3') },
        @{ Name = 'No solution'; Args = ''; Input = "4`n3`n7`n2`n8`n"; Exit = 0; Expected = @('No solution in the subgroup') },
        @{ Name = 'Retry invalid values'; Args = ''; Input = "bad`n8`n13`n2`n8`n9`n2`n8`n13`nwrong`n2`n0`n3`n"; Exit = 0; Expected = @('Invalid integer: bad', 'Modulus must be prime.', 'enter 1 or 2', 'Worker count must be positive.', 'x = 3') },
        @{ Name = 'End of input'; Args = ''; Input = "2`n"; Exit = 1; Expected = @('Input ended before all parameters were supplied.') },
        @{ Name = 'Parallel arguments'; Args = 'parallel 3 2 8 13 +RTS -N2 -RTS'; Input = ''; Exit = 0; Expected = @('Requested workers: 3', 'GHC capabilities: 2', 'x = 3') },
        @{ Name = 'Invalid argument worker count'; Args = 'parallel 0 2 8 13'; Input = ''; Exit = 1; Expected = @('Worker count must be positive.') },
        @{ Name = 'Sequential arguments'; Args = '2 8 13'; Input = ''; Exit = 0; Expected = @('x = 3') },
        @{ Name = 'Sequential benchmark'; Args = 'benchmark sequential 2 8 13'; Input = ''; Exit = 0; Expected = @('x = 3', 'Elapsed seconds: ') },
        @{ Name = 'Parallel benchmark'; Args = 'benchmark parallel 2 2 8 13 +RTS -N2 -RTS'; Input = ''; Exit = 0; Expected = @('x = 3', 'Elapsed seconds: ', 'GHC capabilities: 2') }
    )
    foreach ($scenario in $scenarios) {
        $startInfo = [System.Diagnostics.ProcessStartInfo]::new()
        $startInfo.FileName = $solverPath
        $startInfo.Arguments = $scenario.Args
        $startInfo.UseShellExecute = $false
        $startInfo.CreateNoWindow = $true
        $startInfo.RedirectStandardInput = $true
        $startInfo.RedirectStandardOutput = $true
        $startInfo.RedirectStandardError = $true
        $process = [System.Diagnostics.Process]::new()
        $process.StartInfo = $startInfo
        try {
            [void]$process.Start()
            $outputTask = $process.StandardOutput.ReadToEndAsync()
            $errorTask = $process.StandardError.ReadToEndAsync()
            $process.StandardInput.Write($scenario.Input)
            $process.StandardInput.Close()
            if (-not $process.WaitForExit(10000)) {
                $process.Kill()
                throw "$($scenario.Name): process timed out."
            }
            $output = $outputTask.Result + $errorTask.Result
            if ($process.ExitCode -ne $scenario.Exit) {
                throw "$($scenario.Name): unexpected exit status $($process.ExitCode). Output: $output"
            }
            foreach ($expected in $scenario.Expected) {
                if (-not $output.Contains($expected)) {
                    throw "$($scenario.Name): missing '$expected'. Output: $output"
                }
            }
            Write-Output "PASS: $($scenario.Name)"
        }
        finally { $process.Dispose() }
    }
}
finally { Pop-Location }
