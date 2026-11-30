Option Explicit
Dim shell, filesystem, root, command
Set shell = CreateObject("WScript.Shell")
Set filesystem = CreateObject("Scripting.FileSystemObject")
root = filesystem.GetParentFolderName(WScript.ScriptFullName)
command = "powershell.exe -NoProfile -File " & Chr(34) & root & "\scripts\launch.ps1" & Chr(34)
shell.Run command, 0, False
