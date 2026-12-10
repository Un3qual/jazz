"""Batch document structure through the shared Node documentation parser."""

import json
from pathlib import Path
import subprocess

PARSER = Path(__file__).resolve().parent.parent / "website/scripts/markdown.mjs"


def inspect_documents(texts: dict[str, str]) -> dict:
    try:
        result = subprocess.run(
            ["node", str(PARSER)],
            input=json.dumps(texts),
            encoding="utf-8",
            capture_output=True,
            check=True,
        )
    except (FileNotFoundError, subprocess.CalledProcessError) as error:
        detail = error.stderr if isinstance(error, subprocess.CalledProcessError) else str(error)
        raise SystemExit(
            "Markdown inspection needs Node and website dependencies. Run "
            f"`pnpm --dir website install --frozen-lockfile`.\n{detail}"
        ) from error
    return json.loads(result.stdout)
