#!/usr/bin/env python3
"""Use ATIMA from a script, through its MCP endpoint.

The script lists the projects you can open, reads the settings of an
analysis page, runs it on one project and saves the figure, with its
tables, a Methods paragraph for a manuscript and the R code that
reproduces it.
It needs Python 3.8 or later and nothing outside Python's standard library.

    python atima_mcp.py
    python atima_mcp.py --url http://127.0.0.1:8080/mcp --project hmp50 --page ordination --metric jaccard

ATIMA must be running on this computer: start it in R with `atima::run()`,
which prints the endpoint's address ("AI apps can connect to ..."). An ATIMA
on your own computer has no accounts, so nothing has to be signed in to. A
shared server lets in only apps that a person has signed in and approved,
which this script does not do; use an AI app there (see the article
"Connecting an AI app": https://cmmr.github.io/atima/articles/ai-apps.html).

ATIMA's endpoint speaks the Model Context Protocol (MCP), revision
2026-07-28: every request is one JSON-RPC message in a POST, which says in
its `_meta` and in three headers which revision it speaks, what it asks for
and, for a tool call, which tool. `tools/list` gives every tool with a
description of its arguments; `list_pages` lists the analysis pages and
`describe_page` gives one page's settings. The order is describe_project,
describe_page, run_page, and keep_result to keep a result for the
project's Report. Change the calls in `main()` to ask other questions.
"""

import argparse
import base64
import json
import sys
import urllib.error
import urllib.request

PROTOCOL = "2026-07-28"
META = "io.modelcontextprotocol/"


class AtimaError(Exception):
    """A request that failed, or a tool that could not do what was asked."""


class Atima:
    """A connection to ATIMA's MCP endpoint. Nothing is kept between requests."""

    def __init__(self, url, timeout=600):
        self.url = url
        self.timeout = timeout
        self.last_id = 0

    def request(self, method, params=None, tool=None):
        """Send one JSON-RPC request and return its result."""
        self.last_id += 1
        params = dict(params or {})
        params["_meta"] = {
            META + "protocolVersion": PROTOCOL,
            META + "clientCapabilities": {},
            META + "clientInfo": {"name": "atima-example-script", "version": "1.0"},
        }
        body = json.dumps({"jsonrpc": "2.0", "id": self.last_id, "method": method, "params": params})
        headers = {
            "Content-Type": "application/json",
            "Accept": "application/json",
            "MCP-Protocol-Version": PROTOCOL,
            "Mcp-Method": method,
        }
        if tool is not None:
            headers["Mcp-Name"] = tool
        req = urllib.request.Request(self.url, data=body.encode("utf-8"), headers=headers, method="POST")

        try:
            with urllib.request.urlopen(req, timeout=self.timeout) as resp:
                reply = json.load(resp)
        except urllib.error.HTTPError as e:
            # A request the server refused still has a JSON-RPC error in its body.
            try:
                reply = json.load(e)
            except ValueError:
                reply = {}
            if "error" not in reply:
                if e.code == 401:
                    raise AtimaError("This server needs a sign-in, which this script does not do. Use it with an ATIMA on your own computer.") from None
                raise AtimaError("The server answered HTTP {}.".format(e.code)) from None
        except urllib.error.URLError as e:
            raise AtimaError("Could not reach {} ({}). Is ATIMA running?".format(self.url, e.reason)) from None

        if "error" in reply:
            raise AtimaError("{}: {}".format(method, reply["error"].get("message")))
        return reply["result"]

    def call(self, tool, **arguments):
        """Call a tool. Returns its result: `structuredContent` and `content`."""
        result = self.request("tools/call", {"name": tool, "arguments": arguments}, tool=tool)
        if result.get("isError"):
            text = " ".join(c.get("text", "") for c in result.get("content", []) if c.get("type") == "text")
            raise AtimaError("{}: {}".format(tool, text))
        return result


def print_table(data, max_rows=10):
    """Print a table from run_page: `columns` and `rows`."""
    columns, rows = data["columns"], data["rows"][:max_rows]
    cells = [[("" if v is None else str(v)) for v in row] for row in rows]
    widths = [max([len(c)] + [len(r[i]) for r in cells]) for i, c in enumerate(columns)]
    print("  " + "  ".join(c.ljust(w) for c, w in zip(columns, widths)))
    for r in cells:
        print("  " + "  ".join(v.ljust(w) for v, w in zip(r, widths)))
    if data.get("note"):
        print("  " + data["note"])


def main():
    parser = argparse.ArgumentParser(description="List projects, read an analysis page's settings and run it, through ATIMA's MCP endpoint.")
    parser.add_argument("--url", default="http://127.0.0.1:8080/mcp", help="the endpoint (default: %(default)s)")
    parser.add_argument("--project", help="a project's key (default: the first one listed)")
    parser.add_argument("--page", default="ordination", help="an analysis page, by its id (default: %(default)s)")
    parser.add_argument("--metric", help="for a page with a distance step: the distance metric, by its id (default: the page's)")
    parser.add_argument("--out", default="figure.png", help="where to save the figure (default: %(default)s)")
    opts = parser.parse_args()

    if hasattr(sys.stdout, "reconfigure"):
        sys.stdout.reconfigure(errors="replace")

    atima = Atima(opts.url)

    # Which server this is, and which tools it offers.
    found = atima.request("server/discover")
    server = found.get("_meta", {}).get(META + "serverInfo", {})
    print("Connected to {} {}.".format(server.get("title", "ATIMA"), server.get("version", "")))
    tools = [t["name"] for t in atima.request("tools/list")["tools"]]
    print("Tools: " + ", ".join(tools) + "\n")

    # 1. The projects.
    projects = atima.call("list_projects")["structuredContent"]["projects"]
    if not projects:
        sys.exit("No project to open. Upload one in the browser first.")
    print("Projects:")
    for p in projects:
        print("  {:<12} {} ({} samples, {} taxa)".format(p["project"], p["title"], p["samples"], p["taxa"]))

    # 2. One project: what it holds, and what every page starts from.
    project = opts.project or projects[0]["project"]
    about = atima.call("describe_project", project=project)["structuredContent"]
    print("\nUsing '{}': {}.".format(about["title"], about["preparation"]["text"]))
    roles = about.get("roles") or {}
    if roles:
        print("Roles: " + "; ".join("{}: {}".format(k, v) for k, v in roles.items()))
    else:
        print("No column has a role yet (the confirmation screen in the browser sets them).")

    # 3. The page's settings for this project: its steps and their controls.
    page = atima.call("describe_page", project=project, page=opts.page)["structuredContent"]["page"]
    if page.get("unmet"):
        sys.exit("This project cannot use the page: " + page["unmet"])
    print("\nThe page '{}' runs these steps:".format(page.get("label", opts.page)))
    for step in page["steps"]:
        print("  {} ({})".format(step["name"], ", ".join(step.get("fns", []))))

    # 4. Run it. Anything left out of `request` takes the page's default.
    request = {"steps": {"dist": {"metric": opts.metric}}} if opts.metric else {}
    run = atima.call("run_page", project=project, page=opts.page, request=request)
    result = run["structuredContent"]
    if result.get("needs"):
        print("\nThe page needs more settings first:")
        for need in result["needs"]:
            print("  " + need.get("message", json.dumps(need)))
        return

    images = [c for c in run["content"] if c.get("type") == "image"]
    with open(opts.out, "wb") as f:
        f.write(base64.b64decode(images[0]["data"]))
    print("\nSaved the figure as {}.".format(opts.out))
    print("Prepared: " + result["preparation"])
    for table in result.get("tables", []):
        print("\nTable {}: {}".format(table["table"], table["title"]))
        print_table(table)
    for warning in result.get("warnings", []):
        print("Warning: " + warning)
    # A paragraph for a manuscript's Methods section, and its references.
    print("\nMethods:\n" + result["methods"]["text"])
    if result["methods"]["references"]:
        print("\nReferences:\n" + "\n".join(result["methods"]["references"]))
    print("\nThe R code that reproduces it:\n" + result["code"])


if __name__ == "__main__":
    try:
        main()
    except AtimaError as e:
        sys.exit("Error: {}".format(e))
