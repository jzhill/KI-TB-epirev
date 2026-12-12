"""PreToolUse guard: keep patient-level register data out of Claude's context.

Claude Code runs this before Read, Grep, Bash, PowerShell and Positron R/Python
tool calls. It receives the planned tool call as JSON on stdin and replies with
a decision on stdout:
  - nothing printed  -> allow (normal permission flow continues)
  - "ask"            -> you get a prompt and decide
  - "deny"           -> the call is blocked and Claude is told why

It looks only at what Claude is ABOUT to do, never at output. It cannot see
inside an R script that is run by name (e.g. `Rscript R/02_clean_data.R`), so it
is a tripwire, not a guarantee. Aggregate-only R code (counts, tables) passes.
"""
import json
import re
import sys

# Files that hold patient-level rows or free-text identifiers --------------------
# (raw register, cleaned/raw combined register, error log with a `name` column,
#  raw free-text geography strings: unique_geo.csv contains names and addresses)
# These files are kept in the project on purpose (see README "Data protection"),
# so they are protected from AI agents here instead of being stripped of identifiers.
PROTECTED = re.compile(
    r"data-raw/register/"
    r"|register_combined_(raw|clean)\.(csv|qs2?|rds|xlsx?)"
    r"|register_raw_list\.(qs2?|rds)"
    r"|data_error_log\.csv"
    r"|unique_geo\w*\.csv",
    re.IGNORECASE,
)

# Shell commands that print file contents (used only when a protected file is named)
VIEW_CMD = re.compile(
    r"\b(cat|head|tail|less|more|type|sed|awk|cut|grep|rg|findstr|strings|xxd"
    r"|Get-Content|gc|Select-String|sls|Import-Csv|Format-Table)\b",
    re.IGNORECASE,
)

# Command is running R or Python code (so `cat(`/`print(` mean something different)
RUNS_CODE = re.compile(r"\b(Rscript|Rterm|R\s+-e|python3?)\b", re.IGNORECASE)

# R/Python calls that display rows
ROW_DISPLAY = re.compile(
    r"\b(head|tail|slice_head|slice_tail|slice_sample|sample_n|glimpse|View|print)\s*\(",
    re.IGNORECASE,
)

# Identifier columns referenced as object syntax: x$name, x[["name"]], pull(name), select(..name..)
ID_COLUMN = re.compile(
    r"\$\s*(name|address)\b"
    r"|\[\[\s*[\"'](name|address)[\"']\s*\]\]"
    r"|\bpull\(\s*(name|address)\b"
    r"|\bselect\([^)]*\b(name|address)\b",
    re.IGNORECASE,
)


def all_strings(value):
    """Every string inside the tool input (any nesting), joined for searching."""
    if isinstance(value, str):
        return [value]
    if isinstance(value, dict):
        return [s for v in value.values() for s in all_strings(v)]
    if isinstance(value, list):
        return [s for v in value for s in all_strings(v)]
    return []


def decide(tool, tool_input):
    """Return (decision, reason) or None to allow."""
    if tool in ("Bash", "PowerShell"):
        text = str(tool_input.get("command", ""))
    else:
        text = "\n".join(all_strings(tool_input))
    text = text.replace("\\", "/")  # Windows paths -> forward slashes

    protected_hit = bool(PROTECTED.search(text))

    # Hard blocks: reading the files directly
    if tool == "Read" and protected_hit:
        return "deny", "This file holds patient-level data. Ask for an aggregate instead (e.g. a count() of unique values)."
    if tool == "Grep" and (protected_hit or re.search(r"data-(raw|processed)", text)):
        return "deny", "Searching data-raw/ or data-processed/ can print patient-level rows. Search code, or ask for an aggregate."
    if tool in ("Bash", "PowerShell") and protected_hit and not RUNS_CODE.search(text) and VIEW_CMD.search(text):
        return "deny", "This command would print contents of a patient-level file. Use an R summary (counts only) instead."

    # Soft flags: running code that might display identifier rows
    if tool not in ("Read", "Grep"):
        if protected_hit and ROW_DISPLAY.search(text):
            return "ask", "Code reads a patient-level file and displays rows (head/print/glimpse). Confirm only aggregates will be shown."
        if ID_COLUMN.search(text):
            return "ask", "Code touches an identifier column (name/address). Confirm only aggregates will be shown."
    return None


def main():
    payload = json.load(sys.stdin)
    result = decide(payload.get("tool_name", ""), payload.get("tool_input", {}) or {})
    if result is None:
        return  # allow silently
    decision, reason = result
    print(json.dumps({
        "hookSpecificOutput": {
            "hookEventName": "PreToolUse",
            "permissionDecision": decision,
            "permissionDecisionReason": "PII guard: " + reason,
        }
    }))


if __name__ == "__main__":
    main()
