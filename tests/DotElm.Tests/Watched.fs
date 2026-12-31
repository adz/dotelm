/// The files that this process watches for changes.
module DotElm.Tests.Watched

open System
open System.IO

/// The folder's own watches in this process, as Linux lists them by its number. No other system lists them.
let inCurrentFolder () =
    if not (OperatingSystem.IsLinux()) then
        []
    else
        let asked = Diagnostics.ProcessStartInfo("stat", [ "-c"; "ino:%i "; "." ], RedirectStandardOutput = true)
        use number = Diagnostics.Process.Start asked
        let folder = number.StandardOutput.ReadToEnd().Trim().Substring 4 |> Int64.Parse
        [
            for file in Directory.GetFiles "/proc/self/fdinfo" do
                // Files come and go while they are listed.
                let lines =
                    try
                        File.ReadAllLines file
                    with :? IOException -> [||]
                for line in lines do
                    if line.StartsWith "inotify" && line.Contains $" ino:{folder:x} " then line
        ]
