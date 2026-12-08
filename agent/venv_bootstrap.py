"""Re-exec a CLI entry point under the repo's canonical interpreter.

The canonical interpreter is `.venv/bin/python` (CLAUDE.md -> Running the System):
since the 2026-08-18 OS upgrade, system `python3` has none of the repo's packages,
so `python3 agent/foo.py` dies on the first lazy `import anthropic` -- or, where the
import sits inside a try/except, "runs" with every step failed.

Call `ensure_venv()` as the FIRST line of a script's `main()`. Resolution order
matches scripts/gate.sh: $SDM_PYTHON -> .venv/bin/python -> (stay put).
"""

import os
import sys
from pathlib import Path

_REPO_ROOT = Path(__file__).resolve().parent.parent
_GUARD = "SDM_VENV_REEXEC"


def ensure_venv() -> None:
    target = os.environ.get("SDM_PYTHON") or str(_REPO_ROOT / ".venv" / "bin" / "python")
    if not os.path.isfile(target):
        return                                   # no venv here; let imports speak
    venv_root = Path(target).parent.parent       # .venv/bin/python -> .venv
    if Path(sys.prefix).resolve() == venv_root.resolve():
        return                                   # already the canonical interpreter
    if os.environ.get(_GUARD):
        sys.exit(f"venv_bootstrap: re-exec under {target} did not land in its "
                 f"environment (sys.prefix={sys.prefix}); activate the venv manually.")
    os.environ[_GUARD] = "1"
    print(f"[venv] system interpreter lacks the repo packages; re-running under {target}",
          file=sys.stderr)
    os.execv(target, [target, *sys.argv])
