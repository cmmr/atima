#!/usr/bin/env python3
"""Use ATIMA from a script, through its MCP endpoint.

The script lists the projects you can open, reads the settings of an
analysis page, runs it on one project and saves the figure, with its
tables, a Methods paragraph for a manuscript and the R code that
reproduces it. With --keep it also keeps the result for the project's
Report, in its working copy of the project, and with --save-as it saves
that working copy as a new project. With --upload it first uploads a
dataset as a new project, and uses that.
It needs Python 3.8 or later and nothing outside Python's standard library.

    python atima_mcp.py
    python atima_mcp.py --url http://127.0.0.1:8080/mcp --project hmp50 --page ordination --metric jaccard
    python atima_mcp.py --project hmp50 --page ordination --keep --save-as "My ordination"
    python atima_mcp.py --upload my_study.biom --page alpha

Start ATIMA in R with `atima::run()`, which prints the endpoint's address
("AI apps can connect to ..."). An ATIMA on your own computer has no
accounts: the script acts as you. On a shared server the script does not
sign in, so it is a guest, as a browser is before it signs in: it sees the
public projects, and what it keeps, saves or uploads is its own. A browser
is told apart by its cookie; the script by a guest id the server gives it:

  * With the newest revision of MCP, 2026-07-28 (the default), the first
    result that makes the script a guest gives it a `guest_id`, which it
    sends as an argument of every later tool call. The script prints it at
    the end; pass it with --guest-id to go on in a later run. A guest that
    is not used for a while (30 days, unless the server says otherwise) is
    deleted with its work.
  * With --protocol 2025-11-25, the guest is the script's MCP session: an
    id the server gives in the `Mcp-Session-Id` header when the script
    connects, sent with every request. The script ends the session when it
    is done, and the server deletes the guest's work with it. Pass
    --keep-session to leave it open (the script prints its id), and
    --session to use it again in a later run.

To keep the work for good, sign in: give an access token with --token (and
--guest-id or --session) and the guest's work becomes that account's. To
use your own projects on a shared server, use an AI app, which can sign in
(see the article "Connecting an AI app":
https://cmmr.github.io/atima/articles/ai-apps.html).

ATIMA's endpoint speaks the Model Context Protocol (MCP): every request is
one JSON-RPC message in a POST, which says in headers which revision it
speaks, what it asks for and, for a tool call, which tool. `tools/list`
gives every tool with a description of its arguments; `list_pages` lists
the analysis pages and `describe_page` gives one page's settings. The order
is describe_project, describe_page, run_page, and keep_result to keep a
result for the project's Report. Change the calls in `main()` to ask other
questions.
"""

import argparse
import base64
import json
import os
import re
import sys
import time
import urllib.error
import urllib.request
import uuid

LATEST = "2026-07-28"
WITH_SESSIONS = ("2025-11-25", "2025-06-18", "2025-03-26")
SESSION = "Mcp-Session-Id"
CLIENT = {"name": "atima-example-script", "version": "1.2"}

# A table this small (in characters) is sent in the tool call itself; a
# larger file is sent to the address upload_project gives.
INLINE_MAX = 100000


class AtimaError(Exception):
    """A request that failed, or a tool that could not do what was asked."""


class SessionEnded(AtimaError):
    """The server no longer knows the session or the guest id (it ended or ran out)."""


class Atima:
    """A connection to ATIMA's MCP endpoint, with its guest id or session."""

    def __init__(self, url, timeout=600, protocol=LATEST, session=None, guest_id=None, token=None):
        self.url = url
        self.timeout = timeout
        self.protocol = protocol
        self.token = token
        self.last_id = 0
        # Revisions of 2025: given by a shared server in its answer to
        # `initialize`, and sent with every request after. A server without
        # accounts gives none.
        self.session = session
        # Revision 2026-07-28: given by a shared server in the result of the
        # first call that makes this script a guest, and sent as the
        # `guest_id` argument of every later call.
        self.guest_id = guest_id
        self.server = {}

    @property
    def stateless(self):
        return self.protocol not in WITH_SESSIONS

    def headers(self, method=None, tool=None):
        headers = {
            "Content-Type": "application/json",
            "Accept": "application/json, text/event-stream",
            "MCP-Protocol-Version": self.protocol,
        }
        if method is not None:
            headers["Mcp-Method"] = method
        if tool is not None:
            headers["Mcp-Name"] = tool
        if self.session and not self.stateless:
            headers[SESSION] = self.session
        if self.token:
            headers["Authorization"] = "Bearer " + self.token
        return headers

    def post(self, message, method, tool=None):
        """Send one JSON-RPC message; returns the reply and its headers."""
        req = urllib.request.Request(self.url, data=json.dumps(message).encode("utf-8"),
                                     headers=self.headers(method, tool), method="POST")
        try:
            with urllib.request.urlopen(req, timeout=self.timeout) as resp:
                raw = resp.read()
                return (json.loads(raw) if raw else {}), resp.headers
        except urllib.error.HTTPError as e:
            # A request the server refused still has a JSON-RPC error in its body.
            try:
                reply = json.load(e)
            except ValueError:
                reply = {}
            if e.code == 404 and self.session and not self.stateless:
                raise SessionEnded("The server no longer knows this session: it was ended, or not used for too long.") from None
            if "error" not in reply or "code" not in reply.get("error", {}):
                if e.code == 401:
                    why = (reply.get("error") or {}).get("message") or "a sign-in is needed"
                    raise AtimaError("{}: {} This script does not sign in by itself; pass --token, or use an AI app.".format(tool or method, why)) from None
                raise AtimaError("The server answered HTTP {}.".format(e.code)) from None
            return reply, e.headers
        except urllib.error.URLError as e:
            raise AtimaError("Could not reach {} ({}). Is ATIMA running?".format(self.url, e.reason)) from None

    def open(self):
        """Revision 2026-07-28 has no handshake: ask what the server is. The
        revisions of 2025 open with one, which starts a session, unless one
        was given."""
        if self.stateless:
            result = self.request("server/discover")
            self.server = (result.get("_meta") or {}).get("io.modelcontextprotocol/serverInfo", {})
            return
        if self.session:
            return
        reply, headers = self.post({"jsonrpc": "2.0", "id": 0, "method": "initialize", "params": {
            "protocolVersion": self.protocol,
            "capabilities": {},
            "clientInfo": CLIENT,
        }}, "initialize")
        if "error" in reply:
            raise AtimaError("initialize: {}".format(reply["error"].get("message")))
        self.server = reply["result"].get("serverInfo", {})
        self.session = headers.get(SESSION)
        self.post({"jsonrpc": "2.0", "method": "notifications/initialized"}, "notifications/initialized")

    def close(self):
        """End the session. On a shared server, a guest's work goes with it.
        Revision 2026-07-28 has no session to end."""
        if not self.session or self.stateless:
            return
        req = urllib.request.Request(self.url, headers=self.headers(), method="DELETE")
        try:
            urllib.request.urlopen(req, timeout=self.timeout).close()
        except urllib.error.HTTPError as e:
            # 404: it had ended already.
            if e.code != 404:
                print("Could not end the session: the server answered HTTP {}.".format(e.code), file=sys.stderr)
        self.session = None

    def request(self, method, params=None, tool=None):
        """Send one JSON-RPC request and return its result."""
        self.last_id += 1
        params = dict(params or {})
        if self.stateless:
            # Every request of revision 2026-07-28 says which revision it speaks.
            params["_meta"] = {
                "io.modelcontextprotocol/protocolVersion": self.protocol,
                "io.modelcontextprotocol/clientInfo": CLIENT,
                "io.modelcontextprotocol/clientCapabilities": {},
            }
        message = {"jsonrpc": "2.0", "id": self.last_id, "method": method, "params": params}
        reply, _ = self.post(message, method, tool)
        if "error" in reply:
            raise AtimaError("{}: {}".format(method, reply["error"].get("message")))
        return reply["result"]

    def call(self, tool, **arguments):
        """Call a tool. Returns its result: `structuredContent` and `content`."""
        # A guest's id goes with every call, as each result asks.
        if self.guest_id:
            arguments["guest_id"] = self.guest_id
        result = self.request("tools/call", {"name": tool, "arguments": arguments}, tool=tool)
        data = result.get("structuredContent") or {}
        if result.get("isError"):
            text = " ".join(c.get("text", "") for c in result.get("content", []) if c.get("type") == "text")
            if text.startswith("Unknown guest_id"):
                self.guest_id = None
                raise SessionEnded(text)
            found = re.search(r'Send "guest_id": "([A-Za-z0-9]+)"', text)
            if found:
                self.guest_id = found.group(1)
            raise AtimaError("{}: {}".format(tool, text))
        if data.get("guest_id"):
            self.guest_id = data["guest_id"]
        # The first result after signing in says what a guest brought along.
        signed_in = data.get("signed_in")
        if signed_in:
            # Signed in: the access token says who this is from now on.
            self.guest_id = None
            print("\n" + signed_in["note"])
            for p in signed_in.get("projects", []):
                print("  project {:<12} {}".format(p["project"], p["title"]))
            for c in signed_in.get("working_copies", []):
                print("  working copy of {:<12} {}".format(c["project"], ", ".join(c.get("unsaved", [])) or "nothing unsaved"))
            for c in signed_in.get("replaced", []):
                print("  the account's own copy of {:<12} gave way".format(c["project"]))
        return result

    def upload(self, path, title=None):
        """Upload a dataset as a new project. Returns its key."""
        name = os.path.basename(path)
        with open(path, "rb") as f:
            data = f.read()

        # A small text file goes in the call itself.
        if len(data) <= INLINE_MAX:
            try:
                text = data.decode("utf-8")
            except UnicodeDecodeError:
                text = None
            if text is not None and len(text) <= INLINE_MAX:
                args = {"content": text, "filename": name}
                if title:
                    args["title"] = title
                made = self.call("upload_project", **args)["structuredContent"]
                print("Uploaded in the call: " + made["message"])
                return made["project"]

        # Otherwise: a ticket, and the file sent to the address it names.
        args = {"title": title} if title else {}
        started = self.call("upload_project", **args)["structuredContent"]
        boundary = uuid.uuid4().hex
        body = b"".join([
            "--{}\r\nContent-Disposition: form-data; name=\"ticket\"\r\n\r\n{}\r\n".format(boundary, started["fields"]["ticket"]).encode("utf-8"),
            "--{}\r\nContent-Disposition: form-data; name=\"file\"; filename=\"{}\"\r\n".format(boundary, name.replace('"', "")).encode("utf-8"),
            b"Content-Type: application/octet-stream\r\n\r\n", data, b"\r\n",
            "--{}--\r\n".format(boundary).encode("utf-8"),
        ])
        req = urllib.request.Request(started["url"], data=body, method="POST",
                                     headers={"Content-Type": "multipart/form-data; boundary=" + boundary})
        try:
            urllib.request.urlopen(req, timeout=self.timeout).close()
        except urllib.error.HTTPError as e:
            try:
                why = json.load(e).get("error", {}).get("message", "")
            except ValueError:
                why = ""
            raise AtimaError("The upload was refused (HTTP {}). {}".format(e.code, why)) from None

        for _ in range(60):
            status = self.call("upload_status", upload=started["upload"])["structuredContent"]
            if status["state"] == "done":
                print("Uploaded: " + status.get("message", status["project"]))
                return status["project"]
            if status["state"] not in ("waiting", "processing"):
                raise AtimaError("The upload failed: " + status.get("message", status["state"]))
            time.sleep(1)
        raise AtimaError("The upload has not finished; ask upload_status later.")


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
    parser.add_argument("--project", help="a project's key (default: the uploaded one, or the first one listed)")
    parser.add_argument("--page", default="ordination", help="an analysis page, by its id (default: %(default)s)")
    parser.add_argument("--metric", help="for a page with a distance step: the distance metric, by its id (default: the page's)")
    parser.add_argument("--out", default="figure.png", help="where to save the figure (default: %(default)s)")
    parser.add_argument("--keep", action="store_true", help="keep the result for the project's Report, in the working copy")
    parser.add_argument("--save-as", metavar="TITLE", help="save the working copy as a new project of yours, with this title")
    parser.add_argument("--protocol", default=LATEST, choices=(LATEST,) + WITH_SESSIONS,
                        help="the revision of MCP to speak (default: %(default)s, which has no sessions)")
    parser.add_argument("--guest-id", help="on a shared server, with revision 2026-07-28: the guest id an earlier run printed")
    parser.add_argument("--upload", metavar="FILE", help="upload a dataset (BIOM, or a table of counts) as a new project, and use it")
    parser.add_argument("--session", help="on a shared server, with a revision of 2025: the session id an earlier run printed with --keep-session")
    parser.add_argument("--keep-session", action="store_true", help="on a shared server, with a revision of 2025: leave the session open, and print its id")
    parser.add_argument("--token", default=os.environ.get("ATIMA_TOKEN"),
                        help="on a shared server: an access token, to act as its account (default: $ATIMA_TOKEN). "
                             "With --guest-id or --session, a guest's work becomes the account's.")
    opts = parser.parse_args()

    if hasattr(sys.stdout, "reconfigure"):
        sys.stdout.reconfigure(errors="replace")

    atima = Atima(opts.url, protocol=opts.protocol, session=opts.session, guest_id=opts.guest_id, token=opts.token)
    atima.open()
    try:
        run(atima, opts)
    except SessionEnded:
        if opts.guest_id:
            sys.exit("Error: the server no longer knows the guest id given with --guest-id, and what that guest had is gone. Run again without it.")
        if opts.session:
            sys.exit("Error: the session given with --session has ended, and what a guest kept in it is gone. Run again without --session.")
        raise
    finally:
        if atima.stateless and atima.guest_id:
            print("\nThis script is a guest. To go on with what it has, run again with")
            print("  --guest-id " + atima.guest_id)
        elif opts.keep_session and atima.session:
            print("\nThe session is still open. To use it again, run with")
            print("  --session " + atima.session)
        else:
            atima.close()


def run(atima, opts):
    if atima.server:
        print("Connected to {} {}.".format(atima.server.get("title", "ATIMA"), atima.server.get("version", "")))
    tools = [t["name"] for t in atima.request("tools/list")["tools"]]
    print("Tools: " + ", ".join(tools) + "\n")

    # 0. A dataset of one's own, as a new project.
    uploaded = atima.upload(opts.upload) if opts.upload else None

    # 1. The projects.
    projects = atima.call("list_projects")["structuredContent"]["projects"]
    if not projects:
        sys.exit("No project to open. Upload one first (--upload).")
    print("Projects:")
    for p in projects:
        print("  {:<12} {} ({} samples, {} taxa)".format(p["project"], p["title"], p["samples"], p["taxa"]))

    # 2. One project: what it holds, and what every page starts from.
    project = opts.project or uploaded or projects[0]["project"]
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
    ran = atima.call("run_page", project=project, page=opts.page, request=request)
    result = ran["structuredContent"]
    if result.get("needs"):
        print("\nThe page needs more settings first:")
        for need in result["needs"]:
            print("  " + need.get("message", json.dumps(need)))
        return

    images = [c for c in ran["content"] if c.get("type") == "image"]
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

    # 5. Keep it for the Report. It goes into this caller's working copy of
    # the project, which says whether it has changes that are not saved.
    # save_project saves them into the project (for someone who can edit it,
    # and an app that may change data); save_project_as as a new project.
    if opts.keep:
        extra = {"visit_id": result["visit_id"]} if result.get("visit_id") else {}
        kept = atima.call("keep_result", project=project, page=opts.page, request=request,
                          caption="Kept by the example script", **extra)["structuredContent"]
        print("\nKept for the Report: {} result(s) in it now.".format(kept["n_items"]))
        print(kept["working_copy"]["note"])

    # 6. Save the working copy as a new project of this caller's.
    if opts.save_as:
        saved = atima.call("save_project_as", project=project, title=opts.save_as)["structuredContent"]
        print("\nSaved the working copy as the project '{}' ({}).".format(opts.save_as, saved["project"]))

    # A guest is told how long its work lasts.
    note = (result.get("working_copy") or {}).get("guest_note")
    if note:
        print("\n" + note)


if __name__ == "__main__":
    try:
        main()
    except AtimaError as e:
        sys.exit("Error: {}".format(e))
