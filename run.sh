#!/bin/bash
rm GoOutput/out*.png
rm heartbeat.mp4
go run visualise.go
ffmpeg -framerate 320 -i GoOutput/out%04d.png -c:v libx264 -pix_fmt yuv420p heartbeat.mp4
