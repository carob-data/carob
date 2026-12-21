#!/usr/bin/env python3
"""Mark datasets in misc/todo/to-do.csv that have an open PR (or completed script).

Adds/updates a boolean PR column (TRUE/FALSE) without removing rows:
- TRUE  when the dataset id matches a script in any currently open pull request,
        or a completed script under scripts/ outside holding folders (awaiting
        removal on the next local carobiner::update_todo / build_carob run).
- FALSE otherwise (including when an unmerged PR is closed/rejected, so the
        dataset automatically becomes visible on the to-do list again).

Existing column text on every row is preserved unchanged; only the PR column
is added or updated.
"""

from __future__ import annotations

import argparse
import csv
import json
import os
import re
import urllib.request

CSV_PATH = "misc/todo/to-do.csv"
HOLDING = re.compile(r"(^|/)_(draft|todo|pending|AI)(/|$)")
SCRIPT_FILE = re.compile(r"(?i)^scripts/.+\.R$")
FUNCTIONS = re.compile(r"(?i)_functions\.R$")
DONE_NAME = re.compile(r"(?i)^(doi|hdl).*\.R$")


def simple_id(uri: str) -> str:
	"""Match yuri::simpleURI after the same doi/hdl cleanup update_todo uses."""
	u = (uri or "").strip().lower()
	u = u.replace("https://doi.org/", "doi:")
	u = u.replace("https://hdl.handle.net/", "hdl:")
	u = re.sub(r"^https?://", "", u)
	u = re.sub(r"^www\.", "", u)
	if "dx.doi.org/" in u:
		s = "doi_" + u.split("dx.doi.org/", 1)[1]
	elif "doi.org/" in u:
		s = "doi_" + u.split("doi.org/", 1)[1]
	elif "persistentid=doi:" in u:
		s = "doi_" + u.split("persistentid=doi:", 1)[1]
	elif u.startswith("doi:"):
		s = "doi_" + u[4:]
	elif "persistentid=hdl:" in u:
		s = "hdl_" + u.split("persistentid=hdl:", 1)[1]
	elif u.startswith("hdl:"):
		s = "hdl_" + u[4:]
	elif "hdl.handle.net/" in u:
		s = "hdl_" + u.split("hdl.handle.net/", 1)[1]
	else:
		return ""
	return s.replace("/", "_").replace(" ", "")


def file_id(path: str) -> str:
	name = os.path.basename(path.replace("\\", "/"))
	name = re.sub(r"(?i)\.r$", "", name)
	return name.lower().replace(" ", "")


def _gh_get_json(url: str, token: str):
	headers = {
		"Accept": "application/vnd.github+json",
		"X-GitHub-Api-Version": "2022-11-28",
		"User-Agent": "carob-todo-list",
	}
	if token:
		headers["Authorization"] = f"Bearer {token}"
	req = urllib.request.Request(url, headers=headers)
	with urllib.request.urlopen(req) as resp:
		return json.load(resp)


def pr_script_ids(repo: str, number: int, token: str) -> set[str]:
	ids: set[str] = set()
	page = 1
	while True:
		url = (
			f"https://api.github.com/repos/{repo}/pulls/{number}/files"
			f"?per_page=100&page={page}"
		)
		batch = _gh_get_json(url, token)
		if not batch:
			break
		for item in batch:
			path = item.get("filename") or ""
			if SCRIPT_FILE.search(path) and not FUNCTIONS.search(path):
				ids.add(file_id(path))
		if len(batch) < 100:
			break
		page += 1
	return ids


def open_pr_script_ids(repo: str, token: str) -> tuple[int, set[str]]:
	"""Return (n_open_prs, set_of_script_ids) across all currently open PRs."""
	pr_numbers: list[int] = []
	page = 1
	while True:
		url = f"https://api.github.com/repos/{repo}/pulls?state=open&per_page=100&page={page}"
		batch = _gh_get_json(url, token)
		if not batch:
			break
		for pr in batch:
			num = pr.get("number")
			if isinstance(num, int):
				pr_numbers.append(num)
		if len(batch) < 100:
			break
		page += 1

	ids: set[str] = set()
	for num in pr_numbers:
		ids.update(pr_script_ids(repo, num, token))
	return len(pr_numbers), ids


def done_ids(scripts_root: str) -> set[str]:
	ids: set[str] = set()
	if not os.path.isdir(scripts_root):
		return ids
	for dirpath, dirnames, filenames in os.walk(scripts_root):
		rel = os.path.relpath(dirpath, scripts_root).replace("\\", "/")
		if rel == ".":
			rel = ""
		dirnames[:] = [
			d for d in dirnames if not HOLDING.search(f"{rel}/{d}" if rel else d)
		]
		if rel and HOLDING.search(rel):
			continue
		for name in filenames:
			if DONE_NAME.search(name):
				ids.add(file_id(name))
	return ids


def _set_last_field(line: str, value: str, has_col: bool) -> str:
	if not has_col:
		return f"{line},{value}"
	return re.sub(r",[^,]*$", f",{value}", line)


def mark_rows(text: str, claimed: set[str]) -> tuple[str, list[tuple[str, str]]]:
	ends_nl = text.endswith("\n")
	lines = text.splitlines()
	if not lines:
		return text, []
	rows = list(csv.reader(lines))
	header = [h.strip() for h in rows[0]]
	try:
		uri_col = header.index("uri")
	except ValueError as e:
		raise SystemExit(f"{CSV_PATH} has no uri column") from e

	pr_col = header.index("PR") if "PR" in header else -1
	pr_at_end = pr_col == len(header) - 1

	changes: list[tuple[str, str]] = []
	if pr_col < 0:
		out_lines = [f'{lines[0]},"PR"']
		for line, row in zip(lines[1:], rows[1:]):
			uri = row[uri_col] if uri_col < len(row) else ""
			did = simple_id(uri)
			val = "TRUE" if (did and did in claimed) else "FALSE"
			if val == "TRUE":
				changes.append((uri.strip(), val))
			out_lines.append(_set_last_field(line, val, has_col=False))
	elif pr_at_end:
		out_lines = [lines[0]]
		for line, row in zip(lines[1:], rows[1:]):
			uri = row[uri_col] if uri_col < len(row) else ""
			old = (row[pr_col] if pr_col < len(row) else "").strip().upper()
			did = simple_id(uri)
			val = "TRUE" if (did and did in claimed) else "FALSE"
			if old != val:
				changes.append((uri.strip(), val))
				out_lines.append(_set_last_field(line, val, has_col=True))
			else:
				out_lines.append(line)
	else:
		# Fallback if PR column is not the last column: rewrite via csv.writer
		import io
		buf = io.StringIO()
		writer = csv.writer(buf, lineterminator="\n")
		writer.writerow(rows[0])
		for row in rows[1:]:
			while len(row) < len(header):
				row.append("")
			uri = row[uri_col]
			old = row[pr_col].strip().upper()
			did = simple_id(uri)
			val = "TRUE" if (did and did in claimed) else "FALSE"
			if old != val:
				changes.append((uri.strip(), val))
				row[pr_col] = val
			writer.writerow(row)
		out = buf.getvalue()
		if not ends_nl and out.endswith("\n"):
			out = out[:-1]
		return out, changes

	out = "\n".join(out_lines)
	if ends_nl:
		out += "\n"
	return out, changes


def main() -> None:
	parser = argparse.ArgumentParser(description=__doc__)
	parser.add_argument("--csv", default=CSV_PATH)
	parser.add_argument("--scripts", default="scripts")
	parser.add_argument("--repo", default=os.environ.get("REPO", ""))
	parser.add_argument("--id", action="append", default=[], help="extra dataset id, for a dry run")
	parser.add_argument("--dry-run", action="store_true")
	args = parser.parse_args()

	claimed = done_ids(args.scripts)
	claimed.update(simple_id(i) or i.strip().lower().replace(" ", "") for i in args.id)

	repo = args.repo
	if repo:
		token = os.environ.get("GH_TOKEN") or os.environ.get("GITHUB_TOKEN") or ""
		n_prs, pr_ids = open_pr_script_ids(repo, token)
		print(f"{n_prs} open pull request(s): {len(pr_ids)} script file(s)")
		claimed.update(pr_ids)

	with open(args.csv, encoding="utf-8") as f:
		text = f.read()
	updated, changes = mark_rows(text, claimed)
	if updated == text:
		print("to-do list unchanged")
		return
	for uri, val in changes:
		print(f"PR={val} {uri}")
	if args.dry_run:
		print(f"dry run: {len(changes)} change(s)")
		return
	with open(args.csv, "w", encoding="utf-8", newline="\n") as f:
		f.write(updated)
	print(f"updated PR column ({len(changes)} change(s))")


if __name__ == "__main__":
	main()
