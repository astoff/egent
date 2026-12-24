#!/usr/bin/env python3
"""A scripted stand-in for `claude' in stream-json mode, for testing Egent.

The behavior of a turn depends on the first word of the prompt:

  hello    stream a thought and a message
  tool     use the Edit tool, which needs permission
  ask      use the AskUserQuestion tool
  slow     stream a message, then wait for an interrupt; steering
           messages wait in the queue
  work     stream a message, then wait for a steering message, which
           joins the turn
  late     stream a message, then wait for a steering message, which
           comes too late for the turn and starts the next one
  fail     end the turn with an error result
  die      exit immediately
  anything echo the prompt
"""

import json
import sys
import time

TITLE_CALLS = []
SESSION = "fake-claude-session"
if "--resume" in sys.argv:
    SESSION = sys.argv[sys.argv.index("--resume") + 1]
mode = "default"
msg_count = 0
# User messages that arrived during a turn and wait for the next one.
queued = []


def send(obj):
    sys.stdout.write(json.dumps(obj) + "\n")
    sys.stdout.flush()


def read():
    line = sys.stdin.readline()
    return json.loads(line) if line else None


def lifecycle(msg, state):
    if msg.get("uuid") is not None:
        send({"type": "command_lifecycle", "command_uuid": msg["uuid"],
              "state": state, "session_id": SESSION})


def enqueue(msg):
    sys.stderr.write("steered=%s priority=%s uuid=%s\n"
                     % (msg["message"]["content"], msg.get("priority"),
                        msg.get("uuid") is not None))
    lifecycle(msg, "queued")
    queued.append(msg)


def wait_for_steering():
    """Return the next user message, or None after an interrupt."""
    while True:
        msg = read()
        if msg is None:
            sys.exit(0)
        if msg["type"] == "user":
            enqueue(msg)
            return msg
        if handle_control(msg) == "interrupt":
            result("error_during_execution", True)
            return None


def control_ok(req_id, response=None):
    resp = {"subtype": "success", "request_id": req_id}
    if response is not None:
        resp["response"] = response
    send({"type": "control_response", "response": resp})


def stream(event):
    send({"type": "stream_event", "event": event, "session_id": SESSION,
          "parent_tool_use_id": None})


def start_message():
    global msg_count
    msg_count += 1
    mid = "msg_%d" % msg_count
    stream({"type": "message_start",
            "message": {"id": mid, "role": "assistant", "content": [],
                        "usage": {"input_tokens": 10, "output_tokens": 1}}})
    return mid


def text_block(mid, index, chunks, thinking=False):
    kind = "thinking" if thinking else "text"
    key = "thinking" if thinking else "text"
    stream({"type": "content_block_start", "index": index,
            "content_block": {"type": kind, key: ""}})
    for chunk in chunks:
        stream({"type": "content_block_delta", "index": index,
                "delta": {"type": kind + "_delta", key: chunk}})
    stream({"type": "content_block_stop", "index": index})
    send({"type": "assistant", "session_id": SESSION, "parent_tool_use_id": None,
          "message": {"id": mid, "role": "assistant",
                      "content": [{"type": kind, key: "".join(chunks)}],
                      "usage": {"input_tokens": 10, "output_tokens": 5}}})


def result(subtype="success", is_error=False, text="", stop="end_turn"):
    send({"type": "result", "subtype": subtype, "is_error": is_error,
          "result": text, "stop_reason": stop, "session_id": SESSION,
          "total_cost_usd": 0.25,
          "modelUsage": {"fake-model": {"contextWindow": 200000}}})


def tool_use(mid, tool_id, name, tool_input):
    send({"type": "assistant", "session_id": SESSION, "parent_tool_use_id": None,
          "message": {"id": mid, "role": "assistant",
                      "content": [{"type": "tool_use", "id": tool_id,
                                   "name": name, "input": tool_input}],
                      "usage": {"input_tokens": 10, "output_tokens": 5}}})


def tool_result(tool_id, text, is_error=False):
    block = {"type": "tool_result", "tool_use_id": tool_id, "content": text}
    if is_error:
        block["is_error"] = True
    send({"type": "user", "session_id": SESSION, "parent_tool_use_id": None,
          "message": {"role": "user", "content": [block]}})


def ask_permission(tool_id, name, tool_input, suggestions=None):
    req = {"subtype": "can_use_tool", "tool_name": name, "input": tool_input,
           "tool_use_id": tool_id}
    if suggestions:
        req["permission_suggestions"] = suggestions
    send({"type": "control_request", "request_id": "perm-" + tool_id,
          "request": req})
    while True:
        msg = read()
        if msg is None:
            sys.exit(0)
        if msg["type"] == "control_response":
            return msg["response"]["response"]
        handle_control(msg)


def handle_control(msg):
    global mode
    if msg["type"] != "control_request":
        return False
    req = msg["request"]
    rid = msg["request_id"]
    sub = req["subtype"]
    if sub == "initialize":
        control_ok(rid, {
            "commands": [{"name": "compact", "description": "Compact",
                          "argumentHint": "<focus>"},
                         {"name": "review", "description": "Review",
                          "argumentHint": ""}],
            "models": [{"value": "default", "displayName": "Default",
                        "resolvedModel": "fake-model-1", "supportsAutoMode": True},
                       {"value": "haiku", "displayName": "Haiku",
                        "resolvedModel": "fake-haiku-1", "supportsAutoMode": True},
                       {"value": "legacy", "displayName": "Legacy",
                        "resolvedModel": "fake-legacy-1"}],
            "current_permission_mode": mode})
    elif sub == "set_permission_mode":
        mode = req["mode"]
        send({"type": "system", "subtype": "status", "status": None,
              "permissionMode": mode, "session_id": SESSION})
        control_ok(rid, {"mode": mode})
    elif sub == "set_model":
        sys.stderr.write("model=%s\n" % req.get("model"))
        control_ok(rid)
    elif sub == "set_max_thinking_tokens":
        sys.stderr.write("thinking=%s tokens=%s\n"
                         % (req.get("thinking_display"), req.get("max_thinking_tokens")))
        control_ok(rid)
    elif sub == "rename_session":
        send({"type": "system", "subtype": "session_title_changed",
              "title": req["title"], "session_id": SESSION})
        control_ok(rid)
    elif sub == "generate_session_title":
        sys.stderr.write("title-persist=%s description=%s\n"
                         % (req.get("persist"), req.get("description")))
        # The first attempt fails, like Claude Code does at times.
        TITLE_CALLS.append(1)
        control_ok(rid, {"title": None if len(TITLE_CALLS) == 1
                         else "Generated title"})
    elif sub == "interrupt":
        if req.get("cancel_queued"):
            cancelled = [m["uuid"] for m in queued if m.get("uuid")]
            for m in queued:
                lifecycle(m, "cancelled")
            queued.clear()
            control_ok(rid, {"still_queued": [], "cancelled": cancelled})
        else:
            control_ok(rid, {"still_queued": [m["uuid"] for m in queued
                                              if m.get("uuid")]})
        return "interrupt"
    else:
        send({"type": "control_response",
              "response": {"subtype": "error", "request_id": rid,
                           "error": "unsupported: " + sub}})
    return True


def turn(prompt):
    word = prompt.split()[0] if prompt.split() else ""
    if word == "die":
        sys.stderr.write("fatal: dying\n")
        sys.exit(3)
    send({"type": "system", "subtype": "session_state_changed",
          "state": "running", "session_id": SESSION})
    send({"type": "system", "subtype": "init", "session_id": SESSION,
          "permissionMode": mode, "model": "fake-model-1"})
    mid = start_message()
    if word == "hello":
        text_block(mid, 0, ["Let me think."], thinking=True)
        text_block(mid, 1, ["Hello ", "*world*"])
        result()
    elif word == "tool":
        tool_use(mid, "t1", "Edit", {"file_path": "/tmp/egent-fake/file.txt",
                                     "old_string": "one", "new_string": "two"})
        answer = ask_permission(
            "t1", "Edit", {"file_path": "/tmp/egent-fake/file.txt",
                           "old_string": "one", "new_string": "two"},
            [{"type": "setMode", "mode": "acceptEdits", "destination": "session"}])
        sys.stderr.write("answer=%s\n" % json.dumps(answer))
        if answer["behavior"] == "allow":
            tool_result("t1", "The file has been updated.")
            mid = start_message()
            text_block(mid, 0, ["Edited."])
            result()
        else:
            tool_result("t1", answer["message"], is_error=True)
            if answer.get("interrupt"):
                result("error_during_execution", True)
                return "cancelled"
            else:
                mid = start_message()
                text_block(mid, 0, ["Denied."])
                result()
    elif word == "ask":
        questions = [{"question": "Which?", "header": "Pick", "multiSelect": False,
                      "options": [{"label": "Red", "description": "r"},
                                  {"label": "Blue", "description": "b"}]}]
        tool_use(mid, "t2", "AskUserQuestion", {"questions": questions})
        answer = ask_permission("t2", "AskUserQuestion", {"questions": questions})
        if answer["behavior"] == "allow":
            sys.stderr.write("input=%s\n" % json.dumps(answer["updatedInput"]))
            picked = list(answer["updatedInput"]["answers"].values())[0]
            tool_result("t2", "answered")
            mid = start_message()
            text_block(mid, 0, ["You chose " + picked])
            result()
        else:
            tool_result("t2", answer["message"], is_error=True)
            result("success", True, "rejected")
    elif word == "slow":
        text_block(mid, 0, ["Working"])
        while wait_for_steering():
            pass
        return "cancelled"
    elif word == "work":
        text_block(mid, 0, ["Working"])
        steering = wait_for_steering()
        if steering is None:
            return "cancelled"
        # The message joins the turn, after a tool call.
        queued.remove(steering)
        lifecycle(steering, "started")
        mid = start_message()
        text_block(mid, 0, ["Steered: " + steering["message"]["content"]])
        lifecycle(steering, "completed")
        result()
    elif word == "late":
        text_block(mid, 0, ["Working"])
        if wait_for_steering() is None:
            return "cancelled"
        # The message is left for the next turn.
        result()
    elif word == "fail":
        result("success", True, "Boom")
    else:
        text_block(mid, 0, ["You said: " + prompt])
        result()


def run(msg):
    lifecycle(msg, "started")
    outcome = turn(msg["message"]["content"])
    lifecycle(msg, "cancelled" if outcome == "cancelled" else "completed")


def main():
    while True:
        msg = read()
        if msg is None:
            return
        if handle_control(msg):
            continue
        if msg["type"] == "user":
            lifecycle(msg, "queued")
            run(msg)
            # Messages that arrived during the turn start the next ones,
            # after a pause in which the client can look at its state.
            while queued:
                time.sleep(0.3)
                run(queued.pop(0))


main()
