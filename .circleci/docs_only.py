import json
import os
import re
import sys
from urllib.error import URLError
from urllib.request import Request, urlopen


API = "https://api.github.com/repos/GEOS-ESM/MAPL"


def get_json(path):
    request = Request(f"{API}{path}", headers={"User-Agent": "MAPL-CircleCI"})
    with urlopen(request, timeout=15) as response:
        return json.load(response)


def is_docs_only(sha, branch, pr_url):
    match = re.fullmatch(r"https://github\.com/GEOS-ESM/MAPL/pull/([0-9]+)", pr_url)
    if not match or not re.fullmatch(r"[0-9a-f]{40}", sha):
        return False
    # Stale PR metadata must not skip builds on protected branches.
    if branch in ("main", "release/v2", "develop"):
        return False

    prs = get_json(f"/commits/{sha}/pulls?per_page=100")
    if len(prs) >= 100:
        return False
    # A commit associated with multiple open PRs can have different diffs.
    open_prs = [pr for pr in prs if pr["state"] == "open" and pr["head"]["sha"] == sha]
    if len(open_prs) != 1 or open_prs[0]["number"] != int(match.group(1)):
        return False

    number = open_prs[0]["number"]
    pr = get_json(f"/pulls/{number}")
    count = pr["changed_files"]
    if pr["state"] != "open" or pr["head"]["sha"] != sha or pr["head"]["ref"] != branch:
        return False
    # GitHub's PR files endpoint returns at most 3000 files.
    if not isinstance(count, int) or count < 1 or count > 3000:
        return False

    files = []
    for page in range(1, (count + 99) // 100 + 1):
        files.extend(get_json(f"/pulls/{number}/files?per_page=100&page={page}"))
    if len(files) != count:
        return False
    # The base or head can change while the file list is being fetched.
    latest = get_json(f"/pulls/{number}")
    if (
        latest["state"] != "open"
        or latest["head"]["sha"] != sha
        or latest["base"]["sha"] != pr["base"]["sha"]
        or latest["changed_files"] != count
    ):
        return False
    return all(
        file["filename"].endswith(".md")
        # A renamed source file must not disappear behind a Markdown extension.
        and (file["status"] != "renamed" or file["previous_filename"].endswith(".md"))
        for file in files
    )


def main():
    if os.environ.get("GHA_EVENT"):
        print("Non-PR event: running all CircleCI workflows.")
        return 1
    try:
        docs_only = is_docs_only(
            os.environ.get("CIRCLE_SHA1", ""),
            os.environ.get("CIRCLE_BRANCH", ""),
            os.environ.get("CIRCLE_PULL_REQUEST", ""),
        )
    except (URLError, TimeoutError, ValueError, KeyError, TypeError) as error:
        print(f"Cannot determine PR changes ({error}); running all CircleCI workflows.", file=sys.stderr)
        return 1
    if docs_only:
        print("Only Markdown files changed; skipping CircleCI build workflows.")
        return 0
    print("PR changes are not confirmed Markdown-only; running all CircleCI workflows.")
    return 1


if __name__ == "__main__":
    sys.exit(main())
