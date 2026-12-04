#!/usr/bin/env python3
# /// script
# requires-python = ">=3.14"
# dependencies = [
#     "requests>=2.34.2",
# ]
# ///

import argparse
import re
import tomllib
from pathlib import Path

import requests

YEAR = 2026
ROOT = Path(__file__).resolve().parent

MAIN = """module Main where

part1 :: String -> Int
part1 = const 0

part2 :: String -> Int
part2 = const 0

main :: IO ()
main = do
    input <- readFile "inputs/{name}.txt"
    print (part1 input)
    print (part2 input)
"""

EXECUTABLE = """executable {name}
    import:           solution
    main-is:          Main.hs
    hs-source-dirs:   app/{name}
"""


def download_input(day: int) -> bytes:
    with (ROOT / "config.toml").open("rb") as f:
        config = tomllib.load(f)["aoc"]

    response = requests.get(
        f"https://adventofcode.com/{YEAR}/day/{day}/input",
        cookies={"session": config["session"]},
        headers={"User-Agent": config["user_agent"]},
        timeout=30,
        allow_redirects=False,
    )

    if response.status_code != 200:
        raise SystemExit(f"Download failed: HTTP {response.status_code}")

    content_type = response.headers.get("Content-Type", "")
    if content_type.split(";")[0].strip().lower() != "text/plain":
        raise SystemExit("Expected a plain-text puzzle input")

    if not response.content:
        raise SystemExit("Received an empty puzzle input")

    return response.content


def main() -> None:
    parser = argparse.ArgumentParser(description="Initialise an AoC day")
    parser.add_argument("day", type=int, choices=range(1, 13))
    day = parser.parse_args().day

    name = f"day{day}"
    cabal = ROOT / "aoc2026.cabal"
    source = ROOT / "app" / name / "Main.hs"
    puzzle = ROOT / "inputs" / f"{name}.txt"

    contents = cabal.read_text(encoding="utf-8")

    if not puzzle.exists():
        data = download_input(day)
        puzzle.parent.mkdir(parents=True, exist_ok=True)
        puzzle.write_bytes(data)
        print(f"Downloaded {puzzle.relative_to(ROOT)}")

    if not source.exists():
        source.parent.mkdir(parents=True, exist_ok=True)
        source.write_text(MAIN.format(name=name), encoding="utf-8")
        print(f"Created {source.relative_to(ROOT)}")

    if not re.search(
        rf"^executable[ \t]+{name}(?=[ \t]|$)",
        contents,
        re.MULTILINE | re.IGNORECASE,
    ):
        with cabal.open("a", encoding="utf-8") as f:
            f.write("\n\n" + EXECUTABLE.format(name=name))
        print(f"Registered {name} in {cabal.name}")

    print(f"Ready: cabal run {name}")


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, KeyError, requests.RequestException) as e:
        raise SystemExit(f"Setup failed: {e}") from None
