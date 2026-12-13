param([string]$Path)
# Debug (supervisor-protocol#15): name the processes that hold PATH open (Restart Manager).
$src = @"
using System;
using System.Collections.Generic;
using System.Runtime.InteropServices;
public static class RmHolders {
  [StructLayout(LayoutKind.Sequential)]
  struct RM_UNIQUE_PROCESS { public int dwProcessId; public System.Runtime.InteropServices.ComTypes.FILETIME ProcessStartTime; }
  [StructLayout(LayoutKind.Sequential, CharSet = CharSet.Unicode)]
  struct RM_PROCESS_INFO {
    public RM_UNIQUE_PROCESS Process;
    [MarshalAs(UnmanagedType.ByValTStr, SizeConst = 256)] public string strAppName;
    [MarshalAs(UnmanagedType.ByValTStr, SizeConst = 64)] public string strServiceShortName;
    public int ApplicationType; public uint AppStatus; public uint TSSessionId;
    [MarshalAs(UnmanagedType.Bool)] public bool bRestartable;
  }
  [DllImport("rstrtmgr.dll", CharSet = CharSet.Unicode)] static extern int RmStartSession(out uint h, int f, string key);
  [DllImport("rstrtmgr.dll")] static extern int RmEndSession(uint h);
  [DllImport("rstrtmgr.dll", CharSet = CharSet.Unicode)]
  static extern int RmRegisterResources(uint h, uint nFiles, string[] files, uint nApps, RM_UNIQUE_PROCESS[] apps, uint nSvc, string[] svcs);
  [DllImport("rstrtmgr.dll")]
  static extern int RmGetList(uint h, out uint needed, ref uint n, [In, Out] RM_PROCESS_INFO[] info, ref uint reasons);
  public static string Who(string path) {
    uint h; int r = RmStartSession(out h, 0, Guid.NewGuid().ToString());
    if (r != 0) return "RmStartSession " + r;
    try {
      r = RmRegisterResources(h, 1, new string[] { path }, 0, null, 0, null);
      if (r != 0) return "RmRegisterResources " + r;
      uint needed = 0, n = 0, reasons = 0;
      r = RmGetList(h, out needed, ref n, null, ref reasons);
      if (r == 0) return "(none)";
      if (r != 234) return "RmGetList " + r;
      var info = new RM_PROCESS_INFO[needed]; n = needed;
      r = RmGetList(h, out needed, ref n, info, ref reasons);
      if (r != 0) return "RmGetList " + r;
      var s = new List<string>();
      for (int i = 0; i < n; i++) s.Add(info[i].Process.dwProcessId + ":" + info[i].strAppName);
      return string.Join(", ", s);
    } finally { RmEndSession(h); }
  }
}
"@
Add-Type -TypeDefinition $src
Write-Output ("holders: " + [RmHolders]::Who($Path))
