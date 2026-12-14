#!/usr/bin/env python3
"""A small Language Server Protocol server on stdio for tests/test-lsp-client.lisp.

It speaks strict `Content-Length: N\\r\\n\\r\\n<UTF-8 body>` framing: a header line
without CRLF, a body that is not N octets of valid UTF-8 JSON, or anything sent
before `initialize` ends the process with status 2 or is recorded as a
violation that the test reads back with the `mock/stats` request.

Answers depend on the word under the cursor, so one document exercises every
shape a real server may return:

  hover        marked* -> MarkedString[]   plain -> string   nothing -> null
               anything else -> MarkupContent (plaintext) with a range
  definition   one -> Location   many -> Location[]   link -> LocationLink[]
               anything else -> null
  completion   list -> CompletionList   array -> CompletionItem[]   else null
  documentSymbol   URI containing "flat" -> SymbolInformation[]
                   otherwise hierarchical DocumentSymbol[]

Diagnostics are published for every line holding TODO (warning), ERROR
(error), INFO, HINT, or BARE (range and message only).

Options:
  --init-delay-ms N   wait before answering `initialize`
  --ignore-exit       ignore the `exit` notification and SIGTERM
  --utf16             do not offer UTF-32 positions; columns are UTF-16 units
"""
import argparse
import json
import os
import signal
import sys
import time

parser = argparse.ArgumentParser()
parser.add_argument("--init-delay-ms", type=int, default=0)
parser.add_argument("--ignore-exit", action="store_true")
parser.add_argument("--utf16", action="store_true")
options = parser.parse_args()

if options.ignore_exit:
    signal.signal(signal.SIGTERM, signal.SIG_IGN)

stdin = sys.stdin.buffer
stdout = sys.stdout.buffer

documents = {}          # uri -> (version, text)
stats = {
    "cwd": os.getcwd(),
    "frames": 0,
    "octets": 0,
    "violations": [],
    "initialize": None,
    "initialized": False,
    "didOpen": 0,
    "didChange": 0,
    "didSave": 0,
    "didClose": 0,
    "lastChangeVersion": None,
    "savedWithText": None,
    "cancelled": [],
    "clientReplies": {},
}
state = {"initialize_seen": False, "shutdown": False, "utf32": False}


def fail(reason):
    sys.stderr.write("mock-lsp-server: %s\n" % reason)
    sys.stderr.flush()
    sys.exit(2)


def read_message():
    """One framed message, or None at a clean end of input."""
    length = None
    first = True
    while True:
        line = stdin.readline()
        if not line:
            if first:
                return None
            fail("end of input inside the headers")
        first = False
        if not line.endswith(b"\r\n"):
            fail("header line without CRLF: %r" % line)
        text = line[:-2].decode("ascii")
        if text == "":
            break
        name, colon, value = text.partition(":")
        if not colon:
            fail("header without a colon: %r" % text)
        if name.strip().lower() == "content-length":
            length = int(value.strip())
    if length is None:
        fail("no Content-Length header")
    body = stdin.read(length)
    if len(body) != length:
        fail("body shorter than Content-Length")
    stats["frames"] += 1
    stats["octets"] += length
    try:
        return json.loads(body.decode("utf-8"))
    except (UnicodeDecodeError, ValueError) as problem:
        fail("body is not UTF-8 JSON (%s): %r" % (problem, body[:80]))


def frame(message, ascii_only=False):
    body = json.dumps(message, ensure_ascii=ascii_only).encode("utf-8")
    return b"Content-Length: %d\r\n\r\n" % len(body) + body


def send(message, ascii_only=False):
    stdout.write(frame(message, ascii_only))
    stdout.flush()


def reply(request, result):
    send({"jsonrpc": "2.0", "id": request["id"], "result": result})


def notify(method, params):
    send({"jsonrpc": "2.0", "method": method, "params": params})


# --- Positions ---------------------------------------------------------------

def units(character):
    """How many column units one character takes in the negotiated encoding."""
    return 1 if state["utf32"] or ord(character) <= 0xFFFF else 2


def column_of(line, index):
    return sum(units(c) for c in line[:index])


def index_of(line, column):
    total = 0
    for index, character in enumerate(line):
        if total >= column:
            return index
        total += units(character)
    return len(line)


def lines_of(uri):
    return documents.get(uri, (0, ""))[1].split("\n")


def word_at(uri, position):
    """The word under POSITION and its start and end indices, or ("", 0, 0)."""
    lines = lines_of(uri)
    number = position["line"]
    if number >= len(lines):
        return "", 0, 0
    line = lines[number]
    index = index_of(line, position["character"])
    if index >= len(line) or line[index].isspace():
        return "", index, index
    start = index
    while start > 0 and not line[start - 1].isspace():
        start -= 1
    end = index
    while end < len(line) and not line[end].isspace():
        end += 1
    return line[start:end], start, end


def span(line_number, line, start, end):
    return {"start": {"line": line_number, "character": column_of(line, start)},
            "end": {"line": line_number, "character": column_of(line, end)}}


# --- Features ----------------------------------------------------------------

def publish(uri):
    version, text = documents.get(uri, (None, ""))
    diagnostics = []
    for number, line in enumerate(text.split("\n")):
        for marker, severity, code in (("TODO", 2, "M002"), ("ERROR", 1, 17),
                                       ("INFO", 3, "M003"), ("HINT", 4, "M004")):
            at = line.find(marker)
            if at >= 0:
                diagnostics.append({
                    "range": span(number, line, at, at + len(marker)),
                    "severity": severity,
                    "code": code,
                    "source": "mock",
                    "message": "%s λ→ line %d" % (marker.lower(), number),
                })
        at = line.find("BARE")
        if at >= 0:
            diagnostics.append({"range": span(number, line, at, at + 4), "message": "bare"})
    # The same URI spelled differently: lower-case percent escapes.
    head, *rest = uri.split("%")
    spelled = "%".join([head] + [part[:2].lower() + part[2:] for part in rest])
    params = {"uri": spelled, "diagnostics": diagnostics}
    if version is not None:
        params["version"] = version
    notify("textDocument/publishDiagnostics", params)


def hover(params):
    uri = params["textDocument"]["uri"]
    position = params["position"]
    word, start, end = word_at(uri, position)
    if word == "" or word == "nothing":
        return None
    if word.startswith("marked"):
        return {"contents": [{"language": "c", "value": "int " + word + ";"}, "plain *marked* λ"]}
    if word == "plain":
        return {"contents": "just a string →"}
    line = lines_of(uri)[position["line"]]
    return {"contents": {"kind": "plaintext", "value": "hover: %s @%d:%d" % (word, position["line"], start)},
            "range": span(position["line"], line, start, end)}


def location(uri, line, start, end):
    return {"uri": uri, "range": {"start": {"line": line, "character": start},
                                  "end": {"line": line, "character": end}}}


def definition(params):
    uri = params["textDocument"]["uri"]
    word, _, _ = word_at(uri, params["position"])
    if word == "one":
        return location(uri, 0, 2, 3)
    if word == "many":
        return [location(uri, 0, 0, 1), location("file:///other/λ.c", 7, 4, 9)]
    if word == "link":
        target = location(uri, 3, 0, 4)["range"]
        whole = location(uri, 3, 0, 10)["range"]
        return [{"targetUri": uri, "targetRange": whole, "targetSelectionRange": target,
                 "originSelectionRange": whole}]
    return None


def completion(params):
    uri = params["textDocument"]["uri"]
    word, _, _ = word_at(uri, params["position"])
    items = [
        {"label": "zeta", "kind": 6, "detail": "int zeta", "sortText": "b"},
        {"label": "alpha()", "kind": 3, "detail": "void alpha(void)", "sortText": "c",
         "insertText": "alpha", "documentation": {"kind": "markdown", "value": "Calls **alpha** λ"}},
        {"label": "arrow →", "kind": 14, "sortText": "a", "filterText": "arrow",
         "textEdit": {"range": location(uri, 3, 0, 4)["range"], "newText": "->"},
         "documentation": "plain doc"},
        {"label": "snip", "kind": 15, "insertTextFormat": 2, "insertText": "for (${1:i})"},
    ]
    if word == "list":
        return {"isIncomplete": True, "items": items}
    if word == "array":
        return items[:2]
    return None


def document_symbols(params):
    uri = params["textDocument"]["uri"]
    if "flat" in uri:
        return [
            {"name": "main", "kind": 12, "containerName": "mod", "location": location(uri, 2, 0, 12)},
            {"name": "limit λ", "kind": 14, "location": location(uri, 0, 4, 9)},
        ]
    def node(name, kind, line, end_line, children=None, detail=None):
        symbol = {"name": name, "kind": kind,
                  "range": location(uri, line, 0, 1)["range"],
                  "selectionRange": location(uri, line, 6, 6 + len(name))["range"]}
        symbol["range"]["end"] = {"line": end_line, "character": 1}
        if detail:
            symbol["detail"] = detail
        if children:
            symbol["children"] = children
        return symbol
    return [
        node("Widget λ", 5, 0, 4, detail="class", children=[
            node("draw", 6, 1, 2, detail="void draw()", children=[node("local", 13, 2, 2)]),
            node("size", 8, 3, 3),
        ]),
        node("main", 12, 5, 6),
    ]


def after_initialized():
    """Ask the client three things and tell it one."""
    send({"jsonrpc": "2.0", "id": "cfg-1", "method": "workspace/configuration",
          "params": {"items": [{"section": "a"}, {"section": "b"}]}})
    send({"jsonrpc": "2.0", "id": 9001, "method": "window/workDoneProgress/create",
          "params": {"token": "t"}})
    send({"jsonrpc": "2.0", "id": 9002, "method": "mock/unknownRequest", "params": {}})
    notify("window/logMessage", {"type": 3, "message": "mock ready λ→"})


def handle(message):
    method = message.get("method")
    params = message.get("params") or {}
    has_id = "id" in message

    if method is None:
        # A reply to one of our own requests.
        if "error" in message:
            stats["clientReplies"][str(message.get("id"))] = {"error": message["error"].get("code")}
        else:
            stats["clientReplies"][str(message.get("id"))] = {"result": message.get("result")}
        return

    if not state["initialize_seen"] and method != "initialize":
        stats["violations"].append("%s before initialize" % method)
    elif state["initialize_seen"] and not stats["initialized"] and method not in ("initialized", "shutdown", "exit"):
        stats["violations"].append("%s before initialized" % method)

    if method == "initialize":
        if state["initialize_seen"]:
            stats["violations"].append("second initialize")
        state["initialize_seen"] = True
        stats["initialize"] = params
        if options.init_delay_ms:
            time.sleep(options.init_delay_ms / 1000.0)
        offered = (((params.get("capabilities") or {}).get("general") or {}).get("positionEncodings")) or []
        capabilities = {"textDocumentSync": {"openClose": True, "change": 1, "save": {"includeText": True}},
                        "hoverProvider": True, "definitionProvider": True,
                        "completionProvider": {"triggerCharacters": [".", ">"]},
                        "documentSymbolProvider": True}
        if "utf-32" in offered and not options.utf16:
            state["utf32"] = True
            capabilities["positionEncoding"] = "utf-32"
        reply(message, {"capabilities": capabilities, "serverInfo": {"name": "mock-lsp λ→", "version": "1"}})
    elif method == "initialized":
        stats["initialized"] = True
        after_initialized()
    elif method == "shutdown":
        state["shutdown"] = True
        reply(message, None)
    elif method == "exit":
        if not options.ignore_exit:
            sys.exit(0 if state["shutdown"] else 1)
    elif method == "textDocument/didOpen":
        document = params["textDocument"]
        stats["didOpen"] += 1
        stats["lastLanguageId"] = document.get("languageId")
        documents[document["uri"]] = (document.get("version"), document["text"])
        publish(document["uri"])
    elif method == "textDocument/didChange":
        document = params["textDocument"]
        stats["didChange"] += 1
        stats["lastChangeVersion"] = document.get("version")
        documents[document["uri"]] = (document.get("version"), params["contentChanges"][-1]["text"])
        publish(document["uri"])
    elif method == "textDocument/didSave":
        stats["didSave"] += 1
        stats["savedWithText"] = "text" in params
        notify("window/logMessage", {"type": 3, "message": "saved " + params["textDocument"]["uri"]})
    elif method == "textDocument/didClose":
        stats["didClose"] += 1
        uri = params["textDocument"]["uri"]
        documents.pop(uri, None)
        notify("textDocument/publishDiagnostics", {"uri": uri, "diagnostics": []})
    elif method == "textDocument/hover":
        reply(message, hover(params))
    elif method == "textDocument/definition":
        reply(message, definition(params))
    elif method == "textDocument/completion":
        stats["lastCompletionContext"] = params.get("context")
        reply(message, completion(params))
    elif method == "textDocument/documentSymbol":
        reply(message, document_symbols(params))
    elif method == "$/cancelRequest":
        stats["cancelled"].append(params.get("id"))
    elif method == "mock/echo":
        send({"jsonrpc": "2.0", "id": message["id"], "result": params.get("value")},
             ascii_only=bool(params.get("ascii")))
    elif method == "mock/stats":
        reply(message, stats)
    elif method == "mock/never":
        pass
    elif method == "mock/sleep":
        # Read nothing for a while, so that what the client writes backs up.
        time.sleep(int(params.get("ms", 0)) / 1000.0)
        reply(message, "slept")
    elif method == "mock/error":
        send({"jsonrpc": "2.0", "id": message["id"],
              "error": {"code": -32000, "message": "boom λ", "data": {"why": "asked"}}})
    elif method == "mock/big":
        reply(message, "λ" * int(params.get("count", 1)))
    elif method == "mock/split":
        # One reply written a few octets at a time, cutting the header and the
        # multi-byte characters apart.
        data = frame({"jsonrpc": "2.0", "id": message["id"], "result": "split λ→ λ→ done"})
        for start in range(0, len(data), 3):
            stdout.write(data[start:start + 3])
            stdout.flush()
            time.sleep(0.002)
    elif method == "mock/two":
        # A notification and the reply in a single write.
        stdout.write(frame({"jsonrpc": "2.0", "method": "mock/tick", "params": {"n": 1}})
                     + frame({"jsonrpc": "2.0", "id": message["id"], "result": "two"}))
        stdout.flush()
    elif method == "mock/notify":
        for number in range(int(params.get("count", 1))):
            notify("mock/tick", {"n": number})
        reply(message, int(params.get("count", 1)))
    elif method == "mock/crash":
        sys.stdout.flush()
        sys.exit(3)
    elif method == "mock/garbage":
        stdout.write(b"Content-Length: nope\r\n\r\n{}")
        stdout.flush()
    elif method == "mock/headers":
        # Legal but unusual headers: another header first, lower-case name.
        body = json.dumps({"jsonrpc": "2.0", "id": message["id"], "result": "headers"}).encode("utf-8")
        stdout.write(b"Content-Type: application/vscode-jsonrpc; charset=utf-8\r\n"
                     + b"content-length: %d\r\n\r\n" % len(body) + body)
        stdout.flush()
    elif has_id:
        send({"jsonrpc": "2.0", "id": message["id"],
              "error": {"code": -32601, "message": "unknown method " + method}})


def main():
    while True:
        message = read_message()
        if message is None:
            sys.exit(0 if state["shutdown"] else 1)
        handle(message)


if __name__ == "__main__":
    main()
