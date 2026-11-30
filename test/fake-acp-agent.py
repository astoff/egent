#!/usr/bin/env python3
"""A scripted ACP agent for testing Egent.

The behavior of a prompt turn depends on the first word of the prompt:

  hello        stream a thought and an agent message
  tool         update the plan, make a tool call that needs permission
  read PATH    ask the client to read PATH and echo its contents
  write PATH   ask the client to write "written" to PATH
  touch PATH   write "touched" to PATH directly, reporting a tool call
  slow         stream a message, then wait for session/cancel
  fail         answer the prompt with an error
  die          exit immediately
  anything     echo the prompt
"""

import json
import sys

SESSION = "fake-session-1"
next_id = 0
cancelled = False
mode = "ask"
model = "fast"


def send(msg):
    sys.stdout.write(json.dumps(msg) + "\n")
    sys.stdout.flush()


def respond(id, result=None, error=None):
    msg = {"jsonrpc": "2.0", "id": id}
    if error:
        msg["error"] = error
    else:
        msg["result"] = result
    send(msg)


def update(**u):
    send({"jsonrpc": "2.0", "method": "session/update",
          "params": {"sessionId": SESSION, "update": u}})


def text(t):
    return {"type": "text", "text": t}


def read_message():
    line = sys.stdin.readline()
    if not line:
        sys.exit(0)
    return json.loads(line)


def handle_notification(msg):
    global cancelled
    if msg.get("method") == "session/cancel":
        cancelled = True


def request(method, params):
    """Send a request to the client and wait for its response."""
    global next_id
    next_id += 1
    id = next_id
    send({"jsonrpc": "2.0", "id": id, "method": method, "params": params})
    while True:
        msg = read_message()
        if msg.get("id") == id and "method" not in msg:
            return msg
        if "method" in msg and "id" not in msg:
            handle_notification(msg)


def config_options():
    return [{"id": "model", "name": "Model", "category": "model",
             "type": "select", "currentValue": model,
             "options": [{"value": "fast", "name": "Fast"},
                         {"value": "smart", "name": "Smart"}]}]


def modes():
    return {"currentModeId": mode,
            "availableModes": [{"id": "ask", "name": "Ask"},
                               {"id": "code", "name": "Code"}]}


def prompt(id, params):
    global cancelled
    cancelled = False
    words = params["prompt"][0]["text"].split()
    command = words[0] if words else ""
    arg = words[1] if len(words) > 1 else None
    if command == "hello":
        update(sessionUpdate="agent_thought_chunk", content=text("Let me "))
        update(sessionUpdate="agent_thought_chunk", content=text("think."))
        update(sessionUpdate="agent_message_chunk", content=text("Hello"))
        update(sessionUpdate="agent_message_chunk", content=text(" *world*"))
    elif command == "tool":
        update(sessionUpdate="plan", entries=[
            {"content": "Inspect", "priority": "high", "status": "in_progress"},
            {"content": "Edit", "priority": "high", "status": "pending"}])
        update(sessionUpdate="tool_call", toolCallId="call-1",
               title="Edit file.txt", kind="edit", status="pending",
               content=[{"type": "diff", "path": "/tmp/file.txt",
                         "oldText": "one\n", "newText": "two\n"}])
        reply = request("session/request_permission", {
            "sessionId": SESSION,
            "toolCall": {"toolCallId": "call-1"},
            "options": [
                {"optionId": "yes", "name": "Allow", "kind": "allow_once"},
                {"optionId": "no", "name": "Reject", "kind": "reject_once"}]})
        outcome = reply["result"]["outcome"]
        choice = outcome.get("optionId", outcome["outcome"])
        update(sessionUpdate="tool_call_update", toolCallId="call-1",
               status="completed" if choice == "yes" else "failed")
        update(sessionUpdate="plan", entries=[
            {"content": "Inspect", "priority": "high", "status": "completed"},
            {"content": "Edit", "priority": "high", "status": "completed"}])
        update(sessionUpdate="agent_message_chunk", content=text("Choice: " + choice))
        if cancelled:
            return respond(id, {"stopReason": "cancelled"})
    elif command == "read":
        reply = request("fs/read_text_file", {"sessionId": SESSION, "path": arg})
        if "error" in reply:
            content = "error: " + reply["error"]["message"]
        else:
            content = reply["result"]["content"]
        update(sessionUpdate="agent_message_chunk", content=text("Read: " + content))
    elif command == "touch":
        # Edit the file behind the client's back, as some agents do.
        update(sessionUpdate="tool_call", toolCallId="call-2", title="Touch",
               kind="edit", status="in_progress", locations=[{"path": arg}])
        with open(arg, "w") as f:
            f.write("touched\n")
        update(sessionUpdate="tool_call_update", toolCallId="call-2",
               status="completed")
    elif command == "write":
        reply = request("fs/write_text_file", {"sessionId": SESSION, "path": arg,
                                               "content": "written\n"})
        status = "error" if "error" in reply else "ok"
        update(sessionUpdate="agent_message_chunk", content=text("Write: " + status))
    elif command == "slow":
        update(sessionUpdate="agent_message_chunk", content=text("Working..."))
        while not cancelled:
            msg = read_message()
            if "method" in msg and "id" not in msg:
                handle_notification(msg)
        return respond(id, {"stopReason": "cancelled"})
    elif command == "fail":
        return respond(id, error={"code": -32603, "message": "Something broke"})
    elif command == "die":
        sys.exit(3)
    else:
        update(sessionUpdate="agent_message_chunk",
               content=text("Echo: " + params["prompt"][0]["text"]))
    update(sessionUpdate="usage_update", used=1234, size=100000,
           cost={"amount": 0.5, "currency": "USD"})
    respond(id, {"stopReason": "end_turn"})


def main():
    global mode, model, SESSION
    while True:
        msg = read_message()
        method = msg.get("method")
        id = msg.get("id")
        params = msg.get("params", {})
        if method is None:
            continue
        if id is None:
            handle_notification(msg)
        elif method == "initialize":
            respond(id, {"protocolVersion": 1,
                         "agentCapabilities": {"loadSession": True,
                                               "sessionCapabilities": {"list": {}}},
                         "authMethods": []})
            send({"jsonrpc": "2.0", "method": "auth/status_update",
                  "params": {"state": "authenticated",
                             "accounts": [{"label": "Fake account",
                                           "active": True}]}})
        elif method == "session/list":
            respond(id, {"sessions": [
                {"sessionId": "stored-1", "cwd": params.get("cwd", "/tmp"),
                 "title": "Old session", "updatedAt": "2026-11-27T10:00:00Z"}]})
        elif method == "session/load":
            SESSION = params["sessionId"]
            update(sessionUpdate="user_message_chunk", content=text("old prompt"))
            update(sessionUpdate="agent_message_chunk", content=text("old answer"))
            respond(id, {"modes": modes(), "configOptions": config_options()})
        elif method == "session/new":
            update(sessionUpdate="agent_message_chunk", content=text("Banner"))
            update(sessionUpdate="available_commands_update", availableCommands=[
                {"name": "compact", "description": "Compact the context",
                 "input": {"hint": "focus"}},
                {"name": "clear", "description": "Start over", "input": None}])
            respond(id, {"sessionId": SESSION, "modes": modes(),
                         "configOptions": config_options()})
        elif method == "session/set_mode":
            mode = params["modeId"]
            update(sessionUpdate="current_mode_update", currentModeId=mode)
            respond(id, {})
        elif method == "session/set_config_option":
            model = params["value"]
            respond(id, {"configOptions": config_options()})
        elif method == "session/prompt":
            prompt(id, params)
        else:
            respond(id, error={"code": -32601, "message": "Method not found"})


if __name__ == "__main__":
    main()
