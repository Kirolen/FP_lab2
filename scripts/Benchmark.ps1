param([ValidateRange(3, 100)][int]$Repetitions = 5)
$ErrorActionPreference = 'Stop'
$benchmarkCulture = [System.Threading.Thread]::CurrentThread.CurrentCulture
[System.Threading.Thread]::CurrentThread.CurrentCulture = [System.Globalization.CultureInfo]::InvariantCulture
Push-Location (Split-Path $PSScriptRoot -Parent)
try {
    & cabal build exe:discrete-log --offline
    if ($LASTEXITCODE -ne 0) { throw 'Build failed.' }
    $solverPath = (& cabal list-bin exe:discrete-log --offline).Trim()
    if ($LASTEXITCODE -ne 0) { throw 'Cannot locate executable.' }
    $cases = @(
        @{ Name = 'early'; G = '2'; H = '1'; P = '1000000007'; Expected = '0' },
        @{ Name = 'late'; G = '2'; H = '500000000020'; P = '1000000000039'; Expected = $null },
        @{ Name = 'absent'; G = '4'; H = '3'; P = '1000000000039'; Expected = 'none' }
    )
    $configs = @(
        @{ Mode = 'sequential'; Workers = 0; N = 1 },
        @{ Mode = 'parallel'; Workers = 1; N = 1 },
        @{ Mode = 'parallel'; Workers = 2; N = 2 },
        @{ Mode = 'parallel'; Workers = 4; N = 4 }
    )
    $rows = [System.Collections.Generic.List[object]]::new()
    foreach ($case in $cases) {
        $reference = $case.Expected
        for ($rep = 1; $rep -le $Repetitions; $rep++) {
            # Rotate execution order to reduce systematic order effects.
            for ($offset = 0; $offset -lt $configs.Count; $offset++) {
                $config = $configs[($offset + $rep - 1) % $configs.Count]
                $arguments = @('benchmark', $config.Mode)
                if ($config.Mode -eq 'parallel') { $arguments += [string]$config.Workers }
                $arguments += @($case.G, $case.H, $case.P, '+RTS', "-N$($config.N)", '-RTS')
                # Every measurement starts a fresh process, avoiding shared lazy results.
                $output = (& $solverPath @arguments) -join "`n"
                if ($LASTEXITCODE -ne 0) { throw "Solver failed: $output" }
                if ($output -match 'Smallest nonnegative solution: x = ([0-9]+)') {
                    $result = $Matches[1]
                    $verified = [System.Numerics.BigInteger]::ModPow(
                        [System.Numerics.BigInteger]::Parse($case.G),
                        [System.Numerics.BigInteger]::Parse($result),
                        [System.Numerics.BigInteger]::Parse($case.P))
                    if ($verified -ne [System.Numerics.BigInteger]::Parse($case.H)) {
                        throw 'Returned exponent does not satisfy the equation.'
                    }
                }
                elseif ($output.Contains('No solution in the subgroup')) { $result = 'none' }
                else { throw "Missing solver result: $output" }
                if ($null -eq $reference) { $reference = $result }
                if ($result -ne $reference) { throw "Inconsistent result for $($case.Name)." }
                if ($output -notmatch 'Elapsed seconds: ([0-9]+\.[0-9]+)') {
                    throw "Missing elapsed time: $output"
                }
                $seconds = [double]::Parse($Matches[1], [System.Globalization.CultureInfo]::InvariantCulture)
                $rows.Add([pscustomobject]@{
                    Case = $case.Name; G = $case.G; H = $case.H; P = $case.P
                    Mode = $config.Mode; Workers = $config.Workers; Capabilities = $config.N
                    Repetition = $rep; Seconds = $seconds; Result = $result
                })
                Write-Output "$($case.Name): $($config.Mode), N=$($config.N), repetition=$rep, seconds=$seconds"
            }
        }
    }
    $summary = foreach ($case in $cases) {
        $baseline = $null
        foreach ($config in $configs) {
            $times = @($rows | Where-Object {
                $_.Case -eq $case.Name -and $_.Mode -eq $config.Mode -and $_.Capabilities -eq $config.N
            } | ForEach-Object { $_.Seconds } | Sort-Object)
            $middle = [int][Math]::Floor($times.Count / 2)
            $median = if ($times.Count % 2) { $times[$middle] } else { ($times[$middle-1] + $times[$middle]) / 2 }
            if ($config.Mode -eq 'sequential') { $baseline = $median }
            [pscustomobject]@{
                Case = $case.Name; Mode = $config.Mode; Workers = $config.Workers
                Capabilities = $config.N; MedianSeconds = $median
                Speedup = if ($median -gt 0) { $baseline / $median } else { $null }
            }
        }
    }
    [void](New-Item -ItemType Directory -Force -Path benchmarks)
    $rows | Export-Csv -NoTypeInformation -Encoding UTF8 -LiteralPath benchmarks/runs.csv
    $summary | Export-Csv -NoTypeInformation -Encoding UTF8 -LiteralPath benchmarks/summary.csv
    $cpu = Get-CimInstance Win32_Processor | Select-Object Name, NumberOfCores, NumberOfLogicalProcessors
    [ordered]@{
        RecordedAtUtc = [DateTimeOffset]::UtcNow.ToString('o')
        CPU = $cpu
        OS = (Get-CimInstance Win32_OperatingSystem).Caption
        GHC = (& ghc --numeric-version)
        Repetitions = $Repetitions
        BuildOptions = '-O2 -threaded -rtsopts'
        Clock = 'GHC.Clock.getMonotonicTimeNSec'
        Scope = 'Full solver including table preparation and forced result; excludes validation, printing and pre-run GC'
        Processes = 'One fresh process per measurement; rotated configuration order'
        Baseline = 'Sequential solver with -N1; parallel configurations change both solver and capabilities'
        Notes = 'Desktop load is uncontrolled; results describe this run, not guaranteed speedup'
    } | ConvertTo-Json -Depth 4 | Set-Content -Encoding UTF8 -LiteralPath benchmarks/environment.json
    $summary | Format-Table -AutoSize
}
finally {
    Pop-Location
    [System.Threading.Thread]::CurrentThread.CurrentCulture = $benchmarkCulture
}
