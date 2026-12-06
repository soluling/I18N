rem Visual Studio 2026 (18): the projects target .NET 10, which the MSBuild of Visual Studio 2022 can't build
set MSBUILD=C:\Program Files\Microsoft Visual Studio\18\Insiders\MSBuild\Current\Bin\MSBuild.exe

rem https://docs.microsoft.com/en-us/nuget/schema/target-frameworks#supported-frameworks

rem Build the assemblies and their XML documentation (Soluling.xml and the others), which the
rem package ships next to each assembly for IntelliSense. /restore first: the .NET Framework targets
rem (net20 to net47) get their reference assemblies from the Microsoft.NETFramework.ReferenceAssemblies
rem package, so a machine without those developer packs - they can't be downloaded any more - builds too
"%MSBUILD%" NET.sln /restore /t:Rebuild /p:Configuration=Release
if errorlevel 1 (
  echo BUILD FAILED
  exit /b 1
)

rem Make zip
del /S Tempo*.cs
del Net.zip
zip -R Net *.sln *.csproj *.cs *.resx *.xaml

rem Inc the NuGet package version
..\..\..\Desktop\Tools\IncXmlVer\IncXmlVer Soluling.nuspec Upload.bat

rem Make NuGet package
nuget pack Soluling.nuspec

rem Make the ASP.NET Core package, with the same version as Soluling.nuspec
for /f %%v in ('powershell -NoProfile -Command "([xml](Get-Content Soluling.nuspec)).package.metadata.version"') do set VERSION=%%v
nuget pack Soluling.AspNet.nuspec -Properties version=%VERSION%