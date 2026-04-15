# Debug Console Feature

## Overview

The Debug Console is a user-facing debugging tool that allows users to view application logs, create session snapshots, and export debug information for sharing with developers.

## Access

The Debug Console can be accessed from the application menu:
- Navigate to **Edit** → **Debug Console**

## Features

### 1. Log Preview
- Displays the last 100 log entries from the current session
- Shows timestamp, log level, origin, and message for each entry
- Updates automatically when the console is opened

### 2. Download Logs
- Downloads all application logs from the current session as a text file
- Format: `iphra_logs_YYYYMMDD_HHMMSS.txt`
- Each log entry includes timestamp, level, origin, and message

### 3. Download Snapshot (.rds)
- Creates an R data snapshot of the current session state
- Format: `iphra_snapshot_YYYYMMDD_HHMMSS.rds`
- Can be read with `readRDS()` in R
- Includes:
  - Session ID and start time
  - IPHRASession object state (if available)
  - Settings, project data, and flags

### 4. Download Inputs (JSON)
- Exports all current input values as JSON
- Format: `iphra_inputs_YYYYMMDD_HHMMSS.json`
- Contains all Shiny input IDs and their current values

### 5. Download Debug Bundle (ZIP)
- Creates a comprehensive debug package containing:
  - `sessionInfo.txt` - R session information, package versions, system info
  - `logs.txt` - Full application logs
  - `inputs.json` - Current input values
  - `reactive_values.rds` - Snapshot of reactive session state
- Format: `iphra_debug_bundle_YYYYMMDD_HHMMSS.zip`
- This is the recommended export for sharing with developers when reporting issues

## Usage for Bug Reports

When reporting a bug or issue:

1. Open the Debug Console (Edit → Debug Console)
2. Click "Download Debug Bundle (ZIP)"
3. Attach the downloaded ZIP file to your bug report
4. This bundle contains all necessary information for developers to diagnose the issue

## Technical Details

### Implementation
- Module: `mod_debug_console.R`
- UI function: `mod_debug_console_ui()`
- Server function: `mod_debug_console_server()`
- Log source: `session$userData$iphra_log_store`

### Dependencies
- `jsonlite` - For JSON export
- `zip` - For bundle creation
- Shiny reactive values and download handlers

### Security
- The Debug Console is non-destructive and read-only
- It only exports data that is already in the user's session
- No sensitive credentials or system paths are exposed
- All exports are local to the user's machine

## Future Enhancements

Potential future improvements:
- Log filtering by level or origin
- Log search functionality
- Ability to clear logs
- Export specific log date ranges
- Email debug bundle directly to support
