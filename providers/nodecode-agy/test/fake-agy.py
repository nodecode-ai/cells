#!/usr/bin/env python3
"""Minimal offline ACP server mimicking `agy acp` for nodecode-agy unit tests.

Reads JSON-RPC lines on stdin, writes JSON-RPC lines on stdout, and calls back
to the session's loopback MCP server when prompted with `tool ...` or `image ...`.
Records protocol calls into the JSONL file named by FAKE_AGY_LOG (or --log).
"""
import json
import os
import sys
import threading
import urllib.request


def log_path():
    for i, arg in enumerate(sys.argv[1:]):
        if arg == "--log" and i + 2 < len(sys.argv):
            return sys.argv[i + 2]
    return os.environ.get("FAKE_AGY_LOG", "")


LOG = log_path()
OUT_LOCK = threading.Lock()
STATE_LOCK = threading.Lock()
SESSIONS = {}
COUNTER = 0


def eager_servers(params, servers):
    """The names of SERVERS that params' _meta.antigravity.eagerMcpServers names, as agy 1.5.27 reads it."""
    named = ((params.get("_meta") or {}).get("antigravity") or {}).get("eagerMcpServers") or []
    if isinstance(named, str):
        named = [named]
    return [s.get("name") for s in servers if s.get("name") in named]


def record(entry):
    if not LOG:
        return
    with OUT_LOCK:
        with open(LOG, "a", encoding="utf-8") as f:
            f.write(json.dumps(entry) + "\n")


def send(obj):
    with OUT_LOCK:
        sys.stdout.write(json.dumps(obj) + "\n")
        sys.stdout.flush()


def update(sid, payload):
    send({"jsonrpc": "2.0", "method": "session/update",
          "params": {"sessionId": sid, "update": payload}})


def mcp_rpc(url, req_id, method, params=None):
    body = json.dumps({"jsonrpc": "2.0", "id": req_id, "method": method, "params": params or {}}).encode("utf-8")
    req = urllib.request.Request(
        url, data=body,
        headers={"Content-Type": "application/json", "Accept": "application/json"},
        method="POST",
    )
    with urllib.request.urlopen(req, timeout=30) as resp:
        raw = resp.read().decode("utf-8")
        return json.loads(raw) if raw.strip() else {}


def handle_prompt(req_id, params):
    sid = params.get("sessionId", "")
    blocks = params.get("prompt") or []
    texts = [b.get("text", "") for b in blocks if b.get("type") == "text"]
    images = [b for b in blocks if b.get("type") == "image"]
    joined = "\n".join(texts)
    record({"method": "session/prompt", "sessionId": sid, "textBytes": len(joined.encode("utf-8")),
            "imageCount": len(images), "firstLine": joined.splitlines()[0] if joined.splitlines() else "",
            "lastLine": joined.splitlines()[-1] if joined.splitlines() else ""})

    with STATE_LOCK:
        sess = SESSIONS.get(sid, {})
    mcp_url = sess.get("mcp_url")

    update(sid, {"sessionUpdate": "usage_update", "used": 4200, "size": 1048576})

    if images:
        update(sid, {"sessionUpdate": "agent_message_chunk",
                     "content": {"type": "text", "text": f"saw {len(images)} image(s) with mime {images[0].get('mimeType')}"}})
        send({"jsonrpc": "2.0", "id": req_id,
              "result": {"stopReason": "end_turn",
                         "usage": {"inputTokens": 999999, "cachedReadTokens": 888888, "outputTokens": 24, "thoughtTokens": 5}}})
        return

    if joined.startswith("tool ") and mcp_url:
        mcp_rpc(mcp_url, 1, "initialize", {"protocolVersion": "2025-03-26", "capabilities": {}})
        listed = mcp_rpc(mcp_url, 2, "tools/list", {})
        tools = listed.get("result", {}).get("tools", [])
        tool_names = [t["name"] for t in tools]
        # agy 1.5.27 declares a client's MCP tool to the model only when its server is named eager
        # or the tool asks alwaysLoad; any other sits behind call_mcp_tool, which the lane's gate denies.
        eager = [t["name"] for t in tools
                 if SESSIONS.get(sid, {}).get("eager") or (t.get("_meta") or {}).get("antigravity/alwaysLoad")]
        record({"mcp": "tools/list", "tools": tool_names, "eager": eager})
        if "eval" not in eager:
            update(sid, {"sessionUpdate": "agent_message_chunk",
                         "content": {"type": "text", "text": "eval is lazy: only call_mcp_tool, which the gate denies"}})
            send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
            return
        update(sid, {"sessionUpdate": "agent_thought_chunk",
                     "content": {"type": "text", "text": "calling nodecode tool"}})
        res = mcp_rpc(mcp_url, 3, "tools/call", {"name": "eval", "arguments": {"form": "(+ 20 22)"}})
        content = res.get("result", {}).get("content") or []
        got = content[0].get("text", "") if content else ""
        record({"mcp": "tools/call", "got": got})
        update(sid, {"sessionUpdate": "agent_message_chunk",
                     "content": {"type": "text", "text": f"tool returned: {got}"}})
        send({"jsonrpc": "2.0", "id": req_id,
              "result": {"stopReason": "end_turn",
                         "usage": {"inputTokens": 500000, "cachedReadTokens": 400000, "outputTokens": 31, "thoughtTokens": 7}}})
        return

    if joined.startswith("image ") and mcp_url:
        mcp_rpc(mcp_url, 1, "initialize", {"protocolVersion": "2025-03-26", "capabilities": {}})
        res = mcp_rpc(mcp_url, 2, "tools/call", {"name": "eval", "arguments": {"form": "(look \"shot.png\")"}})
        content = res.get("result", {}).get("content") or []
        got = content[0].get("text", "") if content else ""
        record({"mcp": "image-handoff", "got": got})
        update(sid, {"sessionUpdate": "agent_message_chunk",
                     "content": {"type": "text", "text": "waiting for image prompt"}})
        send({"jsonrpc": "2.0", "id": req_id,
              "result": {"stopReason": "end_turn", "usage": {"outputTokens": 9}}})
        return

    if "HISTORY-MARKER-END" in joined:
        update(sid, {"sessionUpdate": "agent_message_chunk",
                     "content": {"type": "text",
                                 "text": f"bytes={len(joined.encode('utf-8'))} tail={joined.splitlines()[-1]}"}})
        send({"jsonrpc": "2.0", "id": req_id,
              "result": {"stopReason": "end_turn", "usage": {"outputTokens": 12}}})
        return

    update(sid, {"sessionUpdate": "agent_thought_chunk",
                 "content": {"type": "text", "text": f"thinking on {sess.get('model', 'default')}"}})
    update(sid, {"sessionUpdate": "agent_message_chunk",
                 "content": {"type": "text", "text": f"reply({sid}): {joined.strip()}"}})
    send({"jsonrpc": "2.0", "id": req_id,
          "result": {"stopReason": "end_turn",
                     "usage": {"inputTokens": 300000, "cachedReadTokens": 250000,
                               "outputTokens": 19, "thoughtTokens": 6, "totalTokens": 550025}}})


def main():
    global COUNTER
    record({"argv": sys.argv[1:]})
    for raw in sys.stdin:
        raw = raw.strip()
        if not raw:
            continue
        msg = json.loads(raw)
        method = msg.get("method")
        req_id = msg.get("id")
        params = msg.get("params") or {}

        if method == "initialize":
            send({"jsonrpc": "2.0", "id": req_id,
                  "result": {"protocolVersion": 1,
                             "agentInfo": {"name": "Fake Antigravity ACP", "version": "1.5.24-test"},
                             "agentCapabilities": {"loadSession": True,
                                                   "_meta": {"antigravity": {"tier": True, "systemPrompt": {"append": True}}}}}})
        elif method == "session/new":
            with STATE_LOCK:
                COUNTER += 1
                sid = f"fake-agy-{COUNTER}"
                servers = params.get("mcpServers") or []
                mcp_url = servers[0].get("url") if servers else None
                SESSIONS[sid] = {"mcp_url": mcp_url, "model": "gemini-4-neon", "level": "high",
                                 "eager": bool(eager_servers(params, servers))}
            append = (((params.get("_meta") or {}).get("antigravity") or {}).get("systemPrompt") or {}).get("append", "")
            record({"method": "session/new", "sessionId": sid, "hasMcp": bool(mcp_url),
                    "systemAppendLen": len(append), "cwd": params.get("cwd"),
                    "eagerMcpServers": eager_servers(params, servers)})
            send({"jsonrpc": "2.0", "id": req_id,
                  "result": {
                      "sessionId": sid,
                      "_meta": {"antigravity": {"tier": "Test"}},
                      "configOptions": [{
                          "id": "model",
                          "options": [
                              {"value": "gemini-4-neon", "name": "Gemini 4 Neon"},
                              {"value": "gemini-4-carbon", "name": "Gemini 4 Carbon"},
                              {"value": "fake-custom-model", "name": "Fake Custom"},
                          ],
                      }],
                      "models": {
                          "availableModels": [
                              {"modelId": "gemini-4-neon-low"},
                              {"modelId": "gemini-4-neon-medium"},
                              {"modelId": "gemini-4-neon-high"},
                              {"modelId": "gemini-4-neon-xhigh"},
                              {"modelId": "gemini-4-carbon-low"},
                              {"modelId": "gemini-4-carbon-high"},
                              {"modelId": "fake-custom-model-low"},
                              {"modelId": "fake-custom-model-high"},
                          ]
                      },
                  }})
        elif method == "session/resume":
            sid = params.get("sessionId", "")
            servers = params.get("mcpServers") or []
            mcp_url = servers[0].get("url") if servers else None
            with STATE_LOCK:
                SESSIONS[sid] = {"mcp_url": mcp_url, "model": "gemini-4-neon", "level": "high",
                                 "eager": bool(eager_servers(params, servers))}
            record({"method": "session/resume", "sessionId": sid, "hasMcp": bool(mcp_url),
                    "eagerMcpServers": eager_servers(params, servers)})
            send({"jsonrpc": "2.0", "id": req_id, "result": {"sessionId": sid}})
        elif method == "session/set_config_option":
            sid = params.get("sessionId", "")
            cid = params.get("configId")
            val = params.get("value")
            with STATE_LOCK:
                if sid in SESSIONS:
                    SESSIONS[sid]["model" if cid == "model" else "level"] = val
            record({"method": "session/set_config_option", "sessionId": sid, "configId": cid, "value": val})
            send({"jsonrpc": "2.0", "id": req_id, "result": {}})
        elif method == "session/close":
            sid = params.get("sessionId", "")
            with STATE_LOCK:
                SESSIONS.pop(sid, None)
            record({"method": "session/close", "sessionId": sid})
            send({"jsonrpc": "2.0", "id": req_id, "result": {}})
        elif method == "session/prompt":
            t = threading.Thread(target=handle_prompt, args=(req_id, params), daemon=True)
            t.start()
        elif method == "session/cancel":
            record({"method": "session/cancel", "sessionId": params.get("sessionId")})


if __name__ == "__main__":
    main()
