#!/usr/bin/env python3
import sys
import traceback

from browser_check.runner import main


if __name__ == "__main__":
    try:
        main()
    except Exception as exc:
        traceback.print_exc()
        print(f"browser-check: FAILED: {exc}", file=sys.stderr)
        sys.exit(1)
