@echo off
cd /d "D:\quicklisp\local-projects\wouldwork" || (pause & exit /b 1)
powershell.exe -NoExit -Command "sbcl --dynamic-space-size 24000 --eval '(progn (ql:quickload :wouldwork) (in-package :ww))'"
