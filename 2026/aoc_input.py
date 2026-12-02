"""Fetch and cache your personal Advent of Code puzzle input."""

from hashlib import sha256
from os import environ
from pathlib import Path
from tempfile import TemporaryDirectory
from urllib.request import Request, urlopen

session = (Path.home() / ".config/aoc/session").read_text().strip()

def get_input(year: int, day: int) -> str:
    """Return the input as text, reusing this session's on-disk cache."""
    account = sha256(session.encode()).hexdigest()[:16]
    root = Path(environ.get("XDG_CACHE_HOME") or Path.home() / ".cache")
    cache = root / "aoc-input" / account / f"{year}-{day:02d}.txt"
    try:
        return cache.read_bytes().decode("utf-8")
    except FileNotFoundError:
        cache.parent.mkdir(mode=0o700, parents=True, exist_ok=True)

    url = f"https://adventofcode.com/{year}/day/{day}/input"
    headers = {"Cookie": f"session={session}"}
    with urlopen(Request(url, headers=headers), timeout=10) as response:
        data = response.read()
    text = data.decode("utf-8")
    with TemporaryDirectory(dir=cache.parent) as tmp:
        staged = Path(tmp) / "input"
        staged.write_bytes(data)
        staged.replace(cache)
    return text
