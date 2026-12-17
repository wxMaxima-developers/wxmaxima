# DIAGNOSTIC ONLY (not for merging): why does wxmaxima-cli exit with
# 0xC000041D on a user's desktop? Runs the user's cases and, since nobody is
# active on a CI runner (so a notification balloon never times out), plays
# Explorer's part by sending the taskbar balloon-timeout message to the
# process's hidden windows.
param([string]$BuildSrc)
$ErrorActionPreference = 'Continue'
Add-Type @"
using System; using System.Runtime.InteropServices; using System.Collections.Generic; using System.Text;
public static class W {
 public delegate bool EnumProc(IntPtr h, IntPtr l);
 [DllImport("user32.dll")] public static extern bool EnumWindows(EnumProc p, IntPtr l);
 [DllImport("user32.dll")] public static extern uint GetWindowThreadProcessId(IntPtr h, out uint pid);
 [DllImport("user32.dll", CharSet=CharSet.Unicode)] public static extern uint RegisterWindowMessage(string s);
 [DllImport("user32.dll")] public static extern bool SendNotifyMessage(IntPtr h, uint m, IntPtr w, IntPtr l);
 [DllImport("user32.dll", CharSet=CharSet.Unicode)] public static extern int GetClassName(IntPtr h, StringBuilder s, int n);
 [DllImport("user32.dll", CharSet=CharSet.Unicode)] public static extern int GetWindowText(IntPtr h, StringBuilder s, int n);
 [DllImport("user32.dll")] public static extern bool IsWindowVisible(IntPtr h);
 public static List<IntPtr> Of(uint pid){ var r=new List<IntPtr>(); EnumWindows((h,l)=>{uint p; GetWindowThreadProcessId(h,out p); if(p==pid) r.Add(h); return true;}, IntPtr.Zero); return r;}
 public static string Describe(IntPtr h){var c=new StringBuilder(256); GetClassName(h,c,256); var t=new StringBuilder(256); GetWindowText(h,t,256); return String.Format("0x{0:X} class={1} title='{2}' visible={3}", h.ToInt64(), c, t, IsWindowVisible(h));}
}
"@
$taskbarMsg = [W]::RegisterWindowMessage("wxTaskBarIconMessage")
$work = Join-Path $env:RUNNER_TEMP 'clidiag'
New-Item $work -ItemType Directory -Force | Out-Null
$hdr = '/* [wxMaxima batch file version 1] [ DO NOT EDIT BY HAND! ]*/'
Set-Content -Encoding utf8 (Join-Path $work 'ok.wxm') @($hdr, '/* [wxMaxima: input   start ] */', 'a: 1+1;', '/* [wxMaxima: input   end   ] */')
Set-Content -Encoding utf8 (Join-Path $work 'error.wxm') @($hdr, '/* [wxMaxima: input   start ] */', 'a: 1+1;', '/* [wxMaxima: input   end   ] */', '/* [wxMaxima: input   start ] */', 'error("deliberate");', '/* [wxMaxima: input   end   ] */', '/* [wxMaxima: input   start ] */', 'b: 3;', '/* [wxMaxima: input   end   ] */')
$cli = Join-Path $BuildSrc 'wxmaxima-cli.exe'
$exe = Join-Path $BuildSrc 'wxmaxima.exe'

function Show-Windows([int]$procId) {
  foreach ($h in [W]::Of([uint32]$procId)) { "    " + [W]::Describe($h) }
}
function Find-Wx([int]$parentId) {
  Get-CimInstance Win32_Process | Where-Object { $_.Name -eq 'wxmaxima.exe' -and ($_.ParentProcessId -eq $parentId -or $_.ProcessId -eq $parentId) } | Select-Object -First 1
}

# $poke: send balloon-timeout to the hidden windows after $pokeAfter seconds
function Run-Wx([string]$label, [string]$file, [string]$arguments, [int]$timeoutSec, [int]$pokeAfter) {
  $psi = New-Object System.Diagnostics.ProcessStartInfo $file
  $psi.Arguments = $arguments; $psi.WorkingDirectory = $work; $psi.UseShellExecute = $false
  $psi.RedirectStandardOutput = $true; $psi.RedirectStandardError = $true
  $sw = [Diagnostics.Stopwatch]::StartNew()
  $p = [System.Diagnostics.Process]::Start($psi)
  $o = $p.StandardOutput.ReadToEndAsync(); $e = $p.StandardError.ReadToEndAsync()
  "=== $label :: $file $arguments"
  $poked = $false
  while (-not $p.HasExited -and $sw.Elapsed.TotalSeconds -lt $timeoutSec) {
    Start-Sleep -Milliseconds 500
    if ($pokeAfter -gt 0 -and -not $poked -and $sw.Elapsed.TotalSeconds -ge $pokeAfter) {
      $poked = $true
      $wx = Find-Wx $p.Id
      if ($wx) {
        "  t=$([int]$sw.Elapsed.TotalSeconds)s windows of wxmaxima.exe pid $($wx.ProcessId) before the poke:"
        Show-Windows $wx.ProcessId
        foreach ($h in [W]::Of([uint32]$wx.ProcessId)) {
          [void][W]::SendNotifyMessage($h, $taskbarMsg, [IntPtr]99, [IntPtr]0x404)
        }
        "  sent NIN_BALLOONTIMEOUT to them"
      } else { "  no wxmaxima.exe to poke" }
    }
  }
  if (-not $p.HasExited) {
    $wx = Find-Wx $p.Id
    if ($wx) { "  still running; windows of pid $($wx.ProcessId):"; Show-Windows $wx.ProcessId }
    $p.Kill($true); $p.WaitForExit(); "  TIMEOUT after ${timeoutSec}s (killed)"
  } else {
    "  exit={0} (0x{0:X8}) after {1:N1}s" -f $p.ExitCode, $sw.Elapsed.TotalSeconds
  }
  "  stdout: " + $o.Result.Trim(); "  stderr: " + $e.Result.Trim()
}

Run-Wx 'version' $cli '--version' 30 0
Run-Wx 'batch, no notification' $cli "--batch ok.wxm" 60 0
$env:WXM_DIAG_FORCE_NOTIFY = '1'
Run-Wx 'batch, forced notification, no poke' $cli "--batch ok.wxm" 40 0
Run-Wx 'batch, forced notification, poke at 10s' $cli "--batch ok.wxm" 60 10
Run-Wx 'export only, forced notification, poke at 10s' $cli "--export=out1.mac ok.wxm" 60 10
Run-Wx 'exit-on-error, forced notification, poke at 10s' $cli "--batch --exit-on-error error.wxm" 60 10
Run-Wx 'exe direct batch, forced notification, poke at 10s' $exe "--batch ok.wxm" 60 10
# The same under gdb, for a backtrace of whatever goes wrong.
$gdb = Get-Command gdb -ErrorAction SilentlyContinue
if ($gdb) {
  $cmds = Join-Path $work 'gdbcmds.txt'
  Set-Content -Path $cmds -Value @('set pagination off', 'set print thread-events off', 'define hook-stop', 'echo ==== stopped\n', 'bt 60', 'end', 'run', 'continue', 'continue', 'continue', 'quit')
  $gdbOut = Join-Path $work 'gdb.txt'
  $gp = Start-Process -FilePath $gdb.Source -ArgumentList @('-batch', '-x', $cmds, '--args', $exe, '--batch', 'ok.wxm') -WorkingDirectory $work -RedirectStandardOutput $gdbOut -RedirectStandardError (Join-Path $work 'gdberr.txt') -PassThru
  Start-Sleep -Seconds 12
  $wx = Get-CimInstance Win32_Process | Where-Object { $_.Name -eq 'wxmaxima.exe' } | Select-Object -First 1
  if ($wx) {
    "=== gdb run: windows of pid $($wx.ProcessId):"; Show-Windows $wx.ProcessId
    foreach ($h in [W]::Of([uint32]$wx.ProcessId)) { [void][W]::SendNotifyMessage($h, $taskbarMsg, [IntPtr]99, [IntPtr]0x404) }
    "  sent NIN_BALLOONTIMEOUT"
  } else { "=== gdb run: no wxmaxima.exe found under gdb" }
  if (-not $gp.WaitForExit(60000)) { "gdb still running after 60 s; killing"; Stop-Process -Id $gp.Id -Force }
  "----- gdb stdout -----"; Get-Content $gdbOut
  "----- gdb stderr -----"; Get-Content (Join-Path $work 'gdberr.txt')
} else { "no gdb" }
