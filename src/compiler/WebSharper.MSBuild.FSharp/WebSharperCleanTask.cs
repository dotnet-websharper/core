// $begin{copyright}
//
// This file is part of WebSharper
//
// Copyright (c) 2008-2026 IntelliFactory
//
// Licensed under the Apache License, Version 2.0 (the "License"); you
// may not use this file except in compliance with the License.  You may
// obtain a copy of the License at
//
//     http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or
// implied.  See the License for the specific language governing
// permissions and limitations under the License.
//
// $end{copyright}

using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using Microsoft.Build.Framework;
using Microsoft.Build.Utilities;

namespace WebSharper.MSBuild
{
    /// Deletes the files that WebSharper wrote for a project, listed by the compiler next to the intermediate assembly:
    /// <AssemblyName>.websharper.files has the files of the last successful compilation, <AssemblyName>.websharper.oldfiles
    /// has files of earlier and failed ones, with their last write times.
    public class WebSharperCleanTask : Task
    {
        [Required]
        public string ProjectDirectory { get; set; }

        [Required]
        public string ProjectFile { get; set; }

        /// Full path of @(IntermediateAssembly).
        [Required]
        public string IntermediateAssembly { get; set; }

        /// Never deleted.
        public ITaskItem[] SourceFiles { get; set; } = new ITaskItem[0];

        /// Folders whose whole contents are generated, for example bundles written by esbuild.
        public ITaskItem[] Folders { get; set; } = new ITaskItem[0];

        /// Items that can contain deleted files.
        public ITaskItem[] ProjectItems { get; set; } = new ITaskItem[0];

        /// The items of ProjectItems whose files were deleted.
        [Output]
        public ITaskItem[] DeletedItems { get; set; } = new ITaskItem[0];

        private static readonly StringComparer PathComparer =
            Path.DirectorySeparatorChar == '\\' ? StringComparer.OrdinalIgnoreCase : StringComparer.Ordinal;

        private readonly HashSet<string> deleted = new HashSet<string>(PathComparer);

        private void Delete(string file)
        {
            if (!File.Exists(file))
                return;
            try
            {
                File.Delete(file);
                deleted.Add(file);
                Log.LogMessage(MessageImportance.Low, "Deleted {0}", file);
            }
            catch (Exception e) when (e is IOException || e is UnauthorizedAccessException)
            {
                Log.LogWarning("Could not delete the WebSharper output file {0}: {1}", file, e.Message);
            }
        }

        private static bool HasTime(string file, string ticks) =>
            long.TryParse(ticks, out var time) && File.Exists(file) && File.GetLastWriteTimeUtc(file).Ticks == time;

        /// Full paths of the files to delete.
        private IEnumerable<string> ReadLists(string listFile)
        {
            var objDir = Path.GetDirectoryName(listFile);
            if (File.Exists(listFile))
            {
                var files = File.ReadAllLines(listFile).Where(f => f != "").Select(Path.GetFullPath).ToArray();
                // the list has files next to itself: if not, it was written before the project was copied or moved here,
                // and has the files of the other project
                if (files.Any(f => PathComparer.Equals(Path.GetDirectoryName(f), objDir)))
                {
                    foreach (var f in files)
                        yield return f;
                }
                else
                {
                    Log.LogMessage("{0} was written in another folder, the files in it are not deleted", listFile);
                    yield break;
                }
            }
            var oldListFile = Path.ChangeExtension(listFile, ".oldfiles");
            if (File.Exists(oldListFile))
            {
                foreach (var line in File.ReadAllLines(oldListFile))
                {
                    var i = line.IndexOf('|');
                    // a file written since is not from WebSharper
                    if (i > 0 && HasTime(line.Substring(i + 1), line.Substring(0, i)))
                        yield return Path.GetFullPath(line.Substring(i + 1));
                }
            }
        }

        /// Files in a folder, without following links to other folders.
        private static IEnumerable<string> FilesIn(string dir) =>
            Directory.GetFiles(dir).Concat(
                Directory.GetDirectories(dir)
                    .Where(d => !File.GetAttributes(d).HasFlag(FileAttributes.ReparsePoint))
                    .SelectMany(FilesIn));

        /// The project folder and the folders that contain it.
        private HashSet<string> ProjectFolders()
        {
            var res = new HashSet<string>(PathComparer);
            for (var d = Path.GetFullPath(ProjectDirectory).TrimEnd(Path.DirectorySeparatorChar); d != null; d = Path.GetDirectoryName(d))
                res.Add(d);
            return res;
        }

        private void DeleteEmptyDirectories(string objDir)
        {
            var keep = ProjectFolders();
            keep.Add(objDir);
            foreach (var dir in deleted.Select(Path.GetDirectoryName).Distinct(PathComparer).ToArray())
            {
                for (var d = dir; d != null && !keep.Contains(d) && Path.GetPathRoot(d) != d; d = Path.GetDirectoryName(d))
                {
                    try
                    {
                        if (Directory.Exists(d))
                        {
                            if (Directory.EnumerateFileSystemEntries(d).Any())
                                break;
                            Directory.Delete(d);
                        }
                    }
                    catch (Exception e) when (e is IOException || e is UnauthorizedAccessException)
                    {
                        Log.LogMessage("Could not delete the empty folder {0}: {1}", d, e.Message);
                        break;
                    }
                }
            }
        }

        public override bool Execute()
        {
            var listFile = Path.GetFullPath(Path.ChangeExtension(IntermediateAssembly, ".websharper.files"));
            var objDir = Path.GetDirectoryName(listFile);
            var assemblyName = Path.GetFileNameWithoutExtension(IntermediateAssembly);

            var sources = new HashSet<string>(SourceFiles.Select(i => i.GetMetadata("FullPath")), PathComparer) { Path.GetFullPath(ProjectFile) };
            // with "changeTracking", the output folder has the changes that the user made to the output
            var changeTracking = Directory.Exists(Path.Combine(ProjectDirectory, ".websharper", "baseline"));

            foreach (var file in ReadLists(listFile).ToArray())
            {
                if (sources.Contains(file) || (changeTracking && !PathComparer.Equals(Path.GetDirectoryName(file), objDir)))
                    Log.LogMessage("Not deleted: {0}", file);
                else
                    Delete(file);
            }

            var projectFolders = ProjectFolders();
            foreach (var folder in Folders.Select(i => Path.GetFullPath(i.GetMetadata("FullPath")).TrimEnd(Path.DirectorySeparatorChar)))
            {
                if (projectFolders.Contains(folder))
                    Log.LogWarning("WebSharperCleanFolder {0} contains the project, it is not deleted", folder);
                else if (Directory.Exists(folder))
                    foreach (var file in FilesIn(folder).Where(f => !sources.Contains(f)).ToArray())
                        Delete(file);
            }

            // files next to the intermediate assembly: the lists, inputs of the next compilation, and the output of a failed one
            if (Directory.Exists(objDir))
            {
                foreach (var file in Directory.GetFiles(objDir, assemblyName + ".websharper*"))
                    Delete(file);
                Delete(Path.Combine(objDir, Path.GetFileName(IntermediateAssembly) + ".failed"));
            }
            // cached outputs of F# source generators
            Delete(Path.Combine(ProjectDirectory, "obj", Path.GetFileName(ProjectFile) + ".websharper.props"));
            // the second one is used when the first one belongs to another user
            foreach (var log in new[] { "websharper.log", "websharper." + Environment.UserName + ".log" })
            {
                var path = Path.Combine(ProjectDirectory, log);
                // the F# booster can have it open
                try { File.Delete(path); }
                catch (Exception e) when (e is IOException || e is UnauthorizedAccessException) { Log.LogMessage("Could not delete {0}: {1}", path, e.Message); }
            }

            DeleteEmptyDirectories(objDir);
            DeletedItems = ProjectItems.Where(i => deleted.Contains(i.GetMetadata("FullPath"))).ToArray();
            if (deleted.Count > 0)
                Log.LogMessage(MessageImportance.Normal, "Deleted {0} WebSharper output file(s)", deleted.Count);
            return true;
        }
    }
}
