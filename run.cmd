@echo off
setlocal
chcp 65001 >nul
cd /d "%~dp0"
if not defined COURSIER_REPOSITORIES set "COURSIER_REPOSITORIES=https://repo.maven.apache.org/maven2"
scala-cli run project.scala src --server=false --main-class backup.backupApp
