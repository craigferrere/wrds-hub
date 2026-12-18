"""Install an idempotent WRDS startup block, preserving the existing profile."""
from pathlib import Path
from datetime import datetime, timezone
import json

hub = Path(__file__).resolve().parent.parent
profile = Path.home() / ".Rprofile"
original = profile.read_text() if profile.exists() else ""
begin = "# BEGIN research-tools WRDS hub"
end = "# END research-tools WRDS hub"
if begin in original:
    before, rest = original.split(begin, 1)
    _, after = rest.split(end, 1)
    original_without_block = before.rstrip() + after
else:
    original_without_block = original
block = f'''{begin}
if (interactive()) {{
  .wrds_startup_file <- {json.dumps(str(hub / 'R' / 'startup.R'))}
  if (file.exists(.wrds_startup_file)) {{
    tryCatch(source(.wrds_startup_file), error = function(e)
      warning("WRDS hub startup: ", conditionMessage(e), call. = FALSE))
  }}
  rm(.wrds_startup_file)
}}
{end}
'''
updated = original_without_block.rstrip() + "\n\n" + block
if updated != original:
    stamp = datetime.now(timezone.utc).strftime("%Y%m%dT%H%M%SZ")
    backup = hub / "config" / f"Rprofile-before-{stamp}.txt"
    backup.write_text(original)
    backup.chmod(0o600)
    profile.write_text(updated)
    print(f"Updated {profile}; original saved to {backup}")
else:
    print(f"Already configured: {profile}")
