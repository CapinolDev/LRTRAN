package main

import (
    "bufio"
    "fmt"
    "os"
    "strconv"
    "strings"
    "github.com/fogleman/gg"
)

func main() {
    
    os.MkdirAll("GoOutput", os.ModePerm)

    file, err := os.Open("output.txt")
    if err != nil {
        fmt.Println("Error opening file:", err)
        return
    }
    defer file.Close()

    scanner := bufio.NewScanner(file)
    frameCount := 0

	for scanner.Scan() {
        line := strings.TrimSpace(scanner.Text())
        if line == "" { continue }

        parts := strings.Fields(line)
        if len(parts) < 2 { continue }

        voltage, _ := strconv.ParseFloat(parts[0], 64)

       
        dc := gg.NewContext(1000, 1000)
        dc.SetRGB(1, 1, 1)
        dc.Clear()

        
        
        normalized := ((voltage + 84.0) / (30.0 + 84.0))*0.8
        radius := 100 + (normalized * 300)

        
        dc.DrawCircle(500, 500, radius)
        dc.SetRGB(normalized, 0, 0)
        dc.Fill()

        
        frameCount++
        fileName := fmt.Sprintf("GoOutput/out%04d.png", frameCount)
        dc.SavePNG(fileName)
        
        
    }
    fmt.Printf("Done! Generated %d frames in /GoOutput\n", frameCount)
	
	
	
}

