<#
The XAE side of `make xae-check' (see twincat-st-xae.el).

  xae-check.ps1 -Plan PLAN.json -Out DIR -Limit SECONDS

Opens the plan's solution in a fresh headless XAE and, per object file
and step, has XAE carry out the step's operations through the
Automation Interface, then copies the object file XAE wrote to
DIR\<file>.<edit>.  A file whose step fails is not taken further.
XAE is killed if still running SECONDS after it started.  Prints
names, steps and errors only, never code.  The solution's own
directory is restored afterwards.

Must run under powershell -NoProfile -STA -ExecutionPolicy Bypass, over
ssh (session 0: no desktop, so nothing may raise a dialog).
#>
param([Parameter(Mandatory)][string]$Plan, [Parameter(Mandatory)][string]$Out,
      [int]$Limit = 900, [string]$ProgId = 'TcXaeShell.DTE.17.0')
$ErrorActionPreference = 'Stop'
$clock = [Diagnostics.Stopwatch]::StartNew()
function Step([string]$msg) { Write-Host ("== {0,6:F1}s  {1}" -f $clock.Elapsed.TotalSeconds, $msg) }

# XAE rejects calls while it is busy: retry them for up to 120 s.
Add-Type -TypeDefinition @'
using System;
using System.Runtime.InteropServices;
[ComImport, Guid("00000016-0000-0000-C000-000000000046"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
interface IOleMessageFilter {
    [PreserveSig] int HandleInComingCall(int dwCallType, IntPtr hTaskCaller, int dwTickCount, IntPtr lpInterfaceInfo);
    [PreserveSig] int RetryRejectedCall(IntPtr hTaskCallee, int dwTickCount, int dwRejectType);
    [PreserveSig] int MessagePending(IntPtr hTaskCallee, int dwTickCount, int dwPendingType);
}
public class RetryFilter : IOleMessageFilter {
    [DllImport("Ole32.dll")] static extern int CoRegisterMessageFilter(IOleMessageFilter newFilter, out IOleMessageFilter oldFilter);
    public static void Register() { IOleMessageFilter old; CoRegisterMessageFilter(new RetryFilter(), out old); }
    public static void Revoke() { IOleMessageFilter old; CoRegisterMessageFilter(null, out old); }
    int IOleMessageFilter.HandleInComingCall(int t, IntPtr h, int c, IntPtr i) { return 0; }
    int IOleMessageFilter.RetryRejectedCall(IntPtr h, int ticks, int type) { return (type == 2 && ticks < 120000) ? 100 : -1; }
    int IOleMessageFilter.MessagePending(IntPtr h, int c, int t) { return 2; }
}
'@
# The section texts are not reachable late-bound from PowerShell: cast in C#.
$tcLib = 'C:\Windows\Microsoft.NET\assembly\GAC_MSIL\TCatSysManagerLib\v4.0_3.4.0.0__180016cd49e5e8c3\TCatSysManagerLib.dll'
Add-Type -Path $tcLib
Add-Type -ReferencedAssemblies $tcLib -TypeDefinition @'
using TCatSysManagerLib;
public static class Plc {
    public static void SetDecl(object o, string s) { ((ITcPlcDeclaration)o).DeclarationText = s; }
    public static void SetImpl(object o, string s) { ((ITcPlcImplementation)o).ImplementationText = s; }
}
'@
if ([Threading.Thread]::CurrentThread.ApartmentState -ne 'STA') { throw 'run with -STA' }

$work = Get-Content -Raw -Encoding UTF8 $Plan | ConvertFrom-Json
$solution = $work.solution
if (-not (Test-Path $solution)) { throw "no solution $solution" }
$slnDir = Split-Path $solution

# The PLC project's directory, from the solution's .tsproj.
$prjFile = $null
foreach ($ts in Get-ChildItem $slnDir -Filter *.tsproj) {
    $xml = [xml](Get-Content -Raw $ts.FullName)
    foreach ($p in $xml.SelectNodes('//Plc/Project')) {
        if ($p.Name -eq $work.project) { $prjFile = $p.PrjFilePath }
    }
}
if (-not $prjFile) { throw "the solution has no PLC project $($work.project)" }
# Over ssh a mapped share is not connected: reconnect a remembered one.
$drive = Split-Path -Qualifier $prjFile
if ($drive -and -not (Test-Path "$drive\")) {
    $remote = (Get-ItemProperty "HKCU:\Network\$($drive.TrimEnd(':'))" -ErrorAction SilentlyContinue).RemotePath
    if ($remote) { net use $drive $remote | Out-Null }
}
$objects = Join-Path (Split-Path $prjFile) $work.folder
if (-not (Test-Path $objects)) { throw "no folder $objects" }

$prj = "TIPC^$($work.project)^$($work.project) Project^$($work.folder)"
# Items created in this run are used as CreateChild returned them: a new
# accessor is not always found by its path.
$created = @{}
function Item($path) {
    $key = $path -join "^"
    if ($created.ContainsKey($key)) { return , $created[$key] }
    , $sys.LookupTreeItem("$prj^$key")
}

# Keep the solution directory as it was found.
$backup = Join-Path $env:TEMP ("twincat-st-xae-sln-" + [Guid]::NewGuid())
Copy-Item -Recurse -Force $slnDir $backup

$dte = $null; $xaePid = $null; $watchdog = $null; $failed = 0
try {
    [RetryFilter]::Register()
    Step 'starting XAE'
    $before = @(Get-Process TcXaeShell -ErrorAction SilentlyContinue | ForEach-Object Id)
    $dte = New-Object -ComObject $ProgId
    $dte.SuppressUI = $true; $dte.MainWindow.Visible = $false; $dte.UserControl = $false
    $xaePid = Get-Process TcXaeShell | Where-Object { $_.Id -notin $before } | Select-Object -First 1 -ExpandProperty Id
    Write-Host "##xae pid $xaePid"
    # The time limit: a hung XAE is killed, so the call waiting on it
    # fails and the solution directory is still restored below.
    $watchdog = Start-Process powershell -PassThru -WindowStyle Hidden -ArgumentList (
        "-NoProfile -Command Start-Sleep $Limit; Stop-Process -Force -Id $xaePid")
    Step 'opening the solution'
    $dte.Solution.Open($solution)
    $sys = $dte.Solution.Projects.Item(1).Object
    foreach ($file in $work.files) {
        foreach ($step in $file.steps) {
            try {
                foreach ($op in $step.ops) {
                    switch ($op.op) {
                        'set' {
                            $item = Item $op.path
                            if ($op.part -eq 'declaration') { [Plc]::SetDecl($item, $op.text) }
                            else { [Plc]::SetImpl($item, $op.text) }
                        }
                        'create' {
                            $created[(@($op.path) + $op.name) -join '^'] = (Item $op.path).CreateChild($op.name, $op.type, '', $op.info)
                        }
                        'delete' { (Item $op.path).DeleteChild($op.name) }
                    }
                }
                Copy-Item (Join-Path $objects $file.file) (Join-Path $Out "$($file.file).$($step.edit)")
                Write-Host "##step $($file.file) $($step.edit) ok"
            } catch {
                $failed++
                Write-Host "##step $($file.file) $($step.edit) error $($_.Exception.Message -replace '\s+', ' ')"
                break
            }
        }
    }
    Step 'done'
} catch {
    $failed++
    Step "failed: $($_.Exception.Message)"
} finally {
    if ($dte) {
        Step 'closing XAE'
        try { $dte.Quit() } catch { Write-Host "Quit: $($_.Exception.Message)" }
        if ($xaePid) { Wait-Process -Id $xaePid -Timeout 30 -ErrorAction SilentlyContinue }
    }
    [RetryFilter]::Revoke()
    if ($watchdog) {
        if ($watchdog.HasExited) { $failed++; Write-Host "##timeout XAE killed after $Limit s" }
        else { Stop-Process -Force -Id $watchdog.Id -ErrorAction SilentlyContinue }
    }
    Get-ChildItem -Recurse -Force -File $slnDir | Where-Object {
        -not (Test-Path (Join-Path $backup $_.FullName.Substring($slnDir.Length))) } |
        Remove-Item -Force
    Get-ChildItem -Recurse -Force -Directory $slnDir | Sort-Object { $_.FullName.Length } -Descending |
        Where-Object { -not (Test-Path (Join-Path $backup $_.FullName.Substring($slnDir.Length))) } |
        Remove-Item -Force -Recurse
    foreach ($f in Get-ChildItem -Recurse -Force -File $backup) {
        $to = Join-Path $slnDir $f.FullName.Substring($backup.Length)
        New-Item -ItemType Directory -Force (Split-Path $to) | Out-Null
        Copy-Item -Force $f.FullName $to
    }
    Remove-Item -Recurse -Force $backup
    Step 'exit'
}
if ($failed) { exit 1 }
