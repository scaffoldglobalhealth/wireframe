#!/usr/bin/env python3
"""
Multi-Model Independent Peer-Review & Adversarial Feedback Engine.
Queries local agy models (Gemini, Claude Sonnet) and optional OpenRouter/Codex models.
Cross-platform support for Windows and Linux.
"""

import argparse
from concurrent.futures import ThreadPoolExecutor, as_completed
from datetime import datetime
import json
import os
from pathlib import Path
import shutil
import ssl
import subprocess
import sys
import tempfile
import urllib.error
import urllib.request

OPENROUTER_URL = "https://openrouter.ai/api/v1/chat/completions"
SSL_CTX = ssl.create_default_context()

AGY_MODEL_MAP = {
    "claude sonnet 4.6 (thinking)": "claude-sonnet-4-6",
    "claude sonnet 4.6": "claude-sonnet-4-6",
    "claude-sonnet-4-6": "claude-sonnet-4-6",
    "claude sonnet 5.5": "claude-sonnet-5-5-high",
    "claude-sonnet-5-5": "claude-sonnet-5-5-high",
    "claude-sonnet-5-5-high": "claude-sonnet-5-5-high",
    "claude opus 4.6 (thinking)": "claude-opus-4-6-thinking",
    "claude-opus-4-6-thinking": "claude-opus-4-6-thinking",
    "gemini 3.1 pro (high)": "gemini-3.1-pro-high",
    "gemini 3.1 pro": "gemini-3.1-pro-high",
    "gemini-3.1-pro-high": "gemini-3.1-pro-high",
    "gemini-3.1-pro-low": "gemini-3.1-pro-low",
    "gemini 3.7 flash": "gemini-3.7-flash-high",
    "gemini-3.7-flash-high": "gemini-3.7-flash-high",
    "gemini 4 neon": "gemini-4-neon-high",
    "gemini-4-neon-high": "gemini-4-neon-high",
}


def get_agy_bin() -> str:
    """Cross-platform resolution of the Antigravity (agy) CLI binary."""
    candidates: list[str] = []
    if os.name == "nt":
        local_appdata = Path(os.environ.get("LOCALAPPDATA", ""))
        user_profile = Path(os.environ.get("USERPROFILE", ""))
        if str(local_appdata):
            candidates.append(str(local_appdata / "agy" / "bin" / "agy.exe"))
        if str(user_profile):
            candidates.extend([
                str(user_profile / "AppData" / "Local" / "agy" / "bin" / "agy.exe"),
                str(user_profile / "AppData" / "Roaming" / "Antigravity" / "bin" / "agy.exe"),
                str(user_profile / "AppData" / "Roaming" / "npm" / "agy.cmd"),
            ])
        candidates.extend(["agy.exe", "agy"])
    else:
        home = Path.home()
        candidates = [
            str(home / ".local" / "bin" / "agy"),
            "/usr/local/bin/agy",
            "/usr/bin/agy",
            "agy",
        ]

    for candidate in candidates:
        if candidate and Path(candidate).exists():
            return candidate
        found = shutil.which(candidate)
        if found:
            return found
    return "agy.exe" if os.name == "nt" else "agy"


def get_codex_bin() -> str:
    """Cross-platform resolution of the OpenAI Codex CLI binary."""
    candidates: list[str] = []
    if os.name == "nt":
        local_appdata = Path(os.environ.get("LOCALAPPDATA", ""))
        user_profile = Path(os.environ.get("USERPROFILE", ""))
        if str(user_profile):
            candidates.append(str(user_profile / "AppData" / "Roaming" / "npm" / "codex.cmd"))
        if str(local_appdata):
            candidates.append(str(local_appdata / "codex" / "bin" / "codex.exe"))
        candidates.extend(["codex.exe", "codex"])
    else:
        home = Path.home()
        candidates = [
            str(home / ".local" / "bin" / "codex"),
            "/usr/local/bin/codex",
            "/usr/bin/codex",
            "codex",
        ]

    for candidate in candidates:
        if candidate and Path(candidate).exists():
            return candidate
        found = shutil.which(candidate)
        if found:
            return found
    return "codex.exe" if os.name == "nt" else "codex"


def load_config() -> dict:
    """Load configuration from workspace override or skill directory."""
    skill_dir = Path(__file__).resolve().parent.parent
    search_paths = [
        Path("Feedback") / "config.json",
        skill_dir / "config.json",
    ]
    for path in search_paths:
        if path.exists():
            return json.loads(path.read_text(encoding="utf-8"))

    return {
        "openrouter_api_key": os.environ.get("OPENROUTER_API_KEY", "").strip(),
        "models": [
            {
                "name": "Gemini",
                "provider": "local_agy",
                "model": "gemini-4-neon-high",
                "output_file": "Feedback/gemini.txt",
            },
            {
                "name": "Claude Sonnet",
                "provider": "local_agy",
                "model": "claude-sonnet-5-5",
                "output_file": "Feedback/claude.txt",
            },
        ],
        "temperature": 0.1,
        "system_prompt": (
            "You are an independent, rigorous peer reviewer. Critically examine the "
            "provided diff or document for source accuracy, editorial quality, and "
            "technical/build integrity."
        ),
    }


def resolve_agy_model_id(raw_model: str) -> str:
    normalized = raw_model.strip().lower()
    return AGY_MODEL_MAP.get(normalized, raw_model.strip())


def query_local_agy(model_id: str, system_prompt: str, user_content: str) -> str:
    """Execute a local agy model non-interactively."""
    resolved_id = resolve_agy_model_id(model_id)
    combined_prompt = f"{system_prompt}\n\n=== MATERIAL UNDER REVIEW ===\n{user_content}"
    agy_bin = get_agy_bin()
    tmp_review_path: Path | None = None
    try:
        prompt_arg = combined_prompt
        # Linux MAX_ARG_STRLEN is 128 KiB per argv entry; spill large dossiers to a temporary file under Feedback/
        if len(combined_prompt.encode("utf-8")) > 120_000:
            fb_dir = Path("Feedback")
            fb_dir.mkdir(parents=True, exist_ok=True)
            with tempfile.NamedTemporaryFile(
                mode="w",
                encoding="utf-8",
                dir=fb_dir,
                prefix=".review_input_",
                suffix=".txt",
                delete=False,
            ) as tmp_f:
                tmp_f.write(user_content)
                tmp_review_path = Path(tmp_f.name)
            rel_path = tmp_review_path.as_posix()
            prompt_arg = (
                f"{system_prompt}\n\n"
                f"=== MATERIAL UNDER REVIEW ===\n"
                f"The material under review exceeds single-argument CLI length limits and has been saved to `{rel_path}`.\n"
                f"Read `{rel_path}` in full (reading in chunks if needed) and conduct your complete, independent blind review based strictly on it and the repository rules.\n"
                f"CRITICAL BLINDNESS RULE: Do NOT read any other files inside `Feedback/` (especially `Feedback/gemini.txt`, `Feedback/claude.txt`, or `Feedback/archive/`)."
            )
        cmd = [agy_bin, "--model", resolved_id, "--disable-slash-commands", "--dangerously-skip-permissions", "--print", prompt_arg]
        res = subprocess.run(cmd, stdin=subprocess.DEVNULL, capture_output=True, text=True, encoding="utf-8", errors="replace", timeout=480)
        if res.stdout and res.stdout.strip():
            return res.stdout.strip()
        if res.stderr:
            return f"Error from agy: {res.stderr.strip()}"
        return "Error: Empty output from agy."
    except Exception as exc:
        return f"Error executing local agy ({agy_bin}): {exc}"
    finally:
        if tmp_review_path and tmp_review_path.exists():
            try:
                tmp_review_path.unlink()
            except OSError:
                pass


def query_local_codex(model_id: str, system_prompt: str, user_content: str) -> str:
    """Execute local OpenAI Codex CLI non-interactively."""
    resolved_id = model_id.strip()
    if resolved_id.startswith("openai/"):
        resolved_id = resolved_id[len("openai/"):]
    combined_prompt = f"{system_prompt}\n\n=== MATERIAL UNDER REVIEW ===\n{user_content}"
    codex_bin = get_codex_bin()
    tmp_out_path = None
    try:
        with tempfile.NamedTemporaryFile(delete=False, suffix=".txt") as tmp:
            tmp_out_path = tmp.name
        cmd = [
            codex_bin, "exec",
            "-m", resolved_id,
            "--ephemeral",
            "--skip-git-repo-check",
            "--sandbox", "read-only",
            "-o", tmp_out_path,
            "-",
        ]
        res = subprocess.run(cmd, input=combined_prompt, capture_output=True, text=True, encoding="utf-8", errors="replace", timeout=300)
        if tmp_out_path and Path(tmp_out_path).exists():
            out_text = Path(tmp_out_path).read_text(encoding="utf-8", errors="replace").strip()
            if out_text:
                return out_text
        if res.stdout and res.stdout.strip():
            return res.stdout.strip()
        if res.stderr and res.stderr.strip():
            return f"Error from codex: {res.stderr.strip()}"
        return "Error: Empty output from codex."
    except Exception as exc:
        return f"Error executing local codex ({codex_bin}): {exc}"
    finally:
        if tmp_out_path and Path(tmp_out_path).exists():
            try:
                Path(tmp_out_path).unlink()
            except OSError:
                pass


def query_openrouter(
    api_key: str,
    model_id: str,
    system_prompt: str,
    user_content: str,
    temperature: float = 0.1,
    service_tier: str | None = None,
) -> str:
    """Query an OpenRouter model via HTTPS."""
    if not api_key:
        return "Error: OpenRouter API key missing in config.json or OPENROUTER_API_KEY environment variable."

    headers = {
        "Authorization": f"Bearer {api_key}",
        "Content-Type": "application/json",
        "HTTP-Referer": "https://antigravity.ai",
        "X-Title": "Antigravity Multi-Model Peer Review Engine",
    }

    payload: dict = {
        "model": model_id,
        "temperature": temperature,
        "messages": [
            {"role": "system", "content": system_prompt},
            {"role": "user", "content": user_content},
        ],
    }
    if service_tier:
        payload["service_tier"] = service_tier

    req = urllib.request.Request(
        OPENROUTER_URL,
        data=json.dumps(payload).encode("utf-8"),
        headers=headers,
        method="POST",
    )

    try:
        with urllib.request.urlopen(req, context=SSL_CTX, timeout=180) as resp:
            data = json.loads(resp.read().decode("utf-8"))
            return data["choices"][0]["message"]["content"]
    except urllib.error.HTTPError as exc:
        err_msg = exc.read().decode("utf-8", errors="ignore")
        return f"Error (HTTP {exc.code}): {err_msg}"
    except Exception as exc:
        return f"Error: {exc}"


def run_feedback_pipeline(
    document_text: str,
    target_model_filter: str = "all",
    custom_prompt: str | None = None,
) -> dict[str, str]:
    """Dispatch blind independent queries across configured models."""
    if not document_text or not document_text.strip():
        print("[!] Error: No content provided for review. Specify a file with -f or pass text via stdin.")
        sys.exit(1)

    config = load_config()
    api_key = config.get("openrouter_api_key") or os.environ.get("OPENROUTER_API_KEY", "").strip()
    all_models = config.get("models", [])
    sys_prompt = custom_prompt if custom_prompt else config.get(
        "system_prompt",
        "You are an independent, rigorous peer reviewer. Critically examine the provided diff or document.",
    )
    temp = config.get("temperature", 0.1)

    if target_model_filter and target_model_filter.lower() != "all":
        filt = target_model_filter.lower().strip()
        models = [
            m for m in all_models
            if filt in m.get("name", "").lower() or filt in m.get("model", "").lower()
        ]
        if not models:
            print(f"[!] Warning: No model matching '{target_model_filter}' found in config.json.")
            print(f"    Available models: {[m.get('name') for m in all_models]}")
            return {}
    else:
        models = all_models

    archive_dir = Path("Feedback") / "archive"
    archive_dir.mkdir(parents=True, exist_ok=True)
    timestamp = datetime.now().strftime("%Y%m%d_%H%M%S")

    print("=" * 84)
    print(f" DUAL BLIND PEER REVIEW PIPELINE ({len(models)} Target Models) ")
    print("=" * 84)

    def execute_single_query(model_cfg: dict) -> tuple[str, str]:
        name = model_cfg.get("name", model_cfg.get("model", "unknown"))
        provider = model_cfg.get("provider", "openrouter").lower()
        model_id = model_cfg.get("model", "")
        default_out = Path("Feedback") / f"{name.lower().replace(' ', '_')}.txt"
        out_path = Path(model_cfg.get("output_file", str(default_out)))

        print(f"\n[>] Querying {name} ({model_id}) via [{provider.upper()}]...")
        service_tier = model_cfg.get("service_tier")

        if provider in ["local_agy", "agy", "local"]:
            result_text = query_local_agy(model_id, sys_prompt, document_text)
        elif provider in ["local_codex", "codex"]:
            result_text = query_local_codex(model_id, sys_prompt, document_text)
        else:
            result_text = query_openrouter(api_key, model_id, sys_prompt, document_text, temp, service_tier)

        out_path.parent.mkdir(parents=True, exist_ok=True)
        out_path.write_text(result_text, encoding="utf-8")
        print(f"    [OK] Saved response to '{out_path.as_posix()}'")

        clean_name = name.lower().replace(" ", "_").replace(".", "_")
        archive_path = archive_dir / f"{clean_name}_{timestamp}.txt"
        archive_path.write_text(result_text, encoding="utf-8")
        print(f"    [OK] Archived to '{archive_path.as_posix()}'")

        return name, result_text

    results: dict[str, str] = {}
    with ThreadPoolExecutor(max_workers=min(4, max(1, len(models)))) as executor:
        futures = {executor.submit(execute_single_query, m): m for m in models}
        for future in as_completed(futures):
            name, result_text = future.result()
            results[name] = result_text

    print("\n" + "=" * 84)
    print(f"[OK] Feedback saved for {len(results)} model(s) in 'Feedback/'.")
    print("=" * 84)
    return results


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description="Fetch independent peer reviews from configured models.")
    parser.add_argument("-m", "--model", default="all", help="Target model to query (e.g. claude, gemini, or all)")
    parser.add_argument("-f", "--file", default="", help="Path to diff, proposal, or document file to review")
    parser.add_argument("-p", "--prompt", default="", help="Custom system prompt for the review")
    parser.add_argument("raw_input", nargs="*", help="Optional raw text input")

    args = parser.parse_args()

    content = ""
    if args.file and Path(args.file).exists():
        content = Path(args.file).read_text(encoding="utf-8")
    elif args.raw_input:
        content = " ".join(args.raw_input)
    elif not sys.stdin.isatty():
        content = sys.stdin.read()
    else:
        for candidate in ["Feedback/release_diff.patch", "README.md"]:
            if Path(candidate).exists():
                content = Path(candidate).read_text(encoding="utf-8")
                print(f"[*] Defaulting to reviewing '{candidate}'...")
                break

    if not content.strip():
        print("Usage: python3 fetch_feedback.py [-m MODEL] -f <file_path> [-p PROMPT]")
        print("   or: cat document.md | python3 fetch_feedback.py [-m MODEL]")
        sys.exit(1)

    run_feedback_pipeline(
        content,
        target_model_filter=args.model,
        custom_prompt=args.prompt if args.prompt else None,
    )
