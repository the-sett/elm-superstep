#!/usr/bin/env python3
"""Mock LLM endpoints for Example.Host and the provider conformance tests.

One behaviour, many wire formats. The scripted assistant behaviour (route on
the system prompt; first draft reviews at 55 -> revision loop, second at
72 -> approval interrupt) is served through an emulation endpoint per
wire-format family, each speaking that family's *real* request, response and
error schemas:

  POST /v1/chat                                     Superstep.Llm.Mock (neutral)
  POST /openai/v1/chat/completions                  OpenAI Chat Completions (Family A)
  POST /anthropic/v1/messages                       Anthropic Messages (Family B)
  POST /gemini/v1beta/models/{m}:generateContent    Gemini generateContent (Family C)
  POST /bedrock/model/{m}/converse                  AWS Bedrock Converse (Family D)
  POST /cohere/v2/chat                              Cohere v2 chat (Family E)
  POST /watsonx/ml/v1/text/chat?version=...         IBM watsonx.ai chat (Family E)
  POST /interpret                                   the older effect->event format
                                                    (bespoke publish effect)

Environment:
    PORT        listen port                 (default 9000)
    LATENCY     seconds per request         (default 0.4)
    FAIL_RATE   probability of a 500 answer (default 0)
    FAIL_FIRST  "1" -> deterministically fail the FIRST delivery of every
                effect (keyed on the Idempotency-Key minus its superstep and
                attempt components); the engine's retry then succeeds.

Failure injections answer in the endpoint's own error schema, so the Elm
codecs' error parsers are exercised too. Repeated deliveries with the same
Idempotency-Key replay the stored response instead of re-executing, so a
retried delivery cannot double-execute (e.g. mint a second draft).
"""

import json
import os
import random
import re
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

PORT = int(os.environ.get("PORT", "9000"))
LATENCY = float(os.environ.get("LATENCY", "0.4"))
FAIL_RATE = float(os.environ.get("FAIL_RATE", "0"))
FAIL_FIRST = os.environ.get("FAIL_FIRST", "") == "1"

OUTAGE = "simulated LLM outage"

_lock = threading.Lock()
_replies = {}  # idempotency key -> stored response (idempotent replay)
_drafts = {}  # execution id -> number of drafts minted
_seen_first = set()  # normalised keys that already failed once (FAIL_FIRST)


# --- The one scripted behaviour ---------------------------------------------


def _next_draft(exec_id):
    with _lock:
        n = _drafts.get(exec_id, 0) + 1
        _drafts[exec_id] = n
    return "Draft v%d: a synthesis of the findings." % n


def _review_score(text):
    # v1 lands below the revision threshold, later drafts in the
    # human-approval band -- exercising the loop and the interrupt.
    return 55 if "v1" in text else 72


def behave(system, user, exec_id):
    """Route on the system prompt; return the completion text (or None)."""
    system = (system or "").lower()
    if "planner" in system:
        return "1. gather sources on '%s'  2. draft  3. review" % user
    if "web search" in system:
        return "web: primary source\nweb: recent survey"
    if "document search" in system:
        return "docs: internal design note"
    if "writer" in system:
        return _next_draft(exec_id)
    if "reviewer" in system:
        return str(_review_score(user))
    # Anything else (e.g. the ask-openai.js smoke test) gets a canned answer.
    # Workflow drift is still caught: a mis-prompted reviewer/writer produces
    # unparseable content and the e2e assertions fail downstream.
    return "The mock LLM, answering: %s" % user


def _tokens(*texts):
    return sum(len((t or "").split()) for t in texts)


# --- Per-family request parsing / response + error building ------------------
# parse(path, body) -> (system, user, model) or None; respond(model, content,
# tokens_in, tokens_out) -> payload; error() -> payload. Content is always the
# behaviour text; the schemas are each provider's real ones.


def parse_neutral(path, body):
    user = " ".join(
        m.get("content", "") for m in body.get("messages", []) if m.get("role") == "user"
    )
    return body.get("system", ""), user, body.get("model", "mock-llm-1")


def respond_neutral(model, content, tin, tout):
    return {
        "content": content,
        "model": model,
        "usage": {"input_tokens": tin, "output_tokens": tout},
    }


def parse_openai(path, body):
    system = " ".join(
        m.get("content", "") for m in body.get("messages", []) if m.get("role") == "system"
    )
    user = " ".join(
        m.get("content", "") for m in body.get("messages", []) if m.get("role") == "user"
    )
    return system, user, body.get("model", "mock-model")


def respond_openai(model, content, tin, tout):
    return {
        "id": "chatcmpl-mock",
        "object": "chat.completion",
        "model": model,
        "choices": [
            {
                "index": 0,
                "message": {"role": "assistant", "content": content},
                "finish_reason": "stop",
            }
        ],
        "usage": {
            "prompt_tokens": tin,
            "completion_tokens": tout,
            "total_tokens": tin + tout,
        },
    }


def error_openai():
    return {"error": {"message": OUTAGE, "type": "server_error", "code": None}}


def parse_anthropic(path, body):
    user = " ".join(
        m.get("content", "") for m in body.get("messages", []) if m.get("role") == "user"
    )
    return body.get("system", ""), user, body.get("model", "claude-mock")


def respond_anthropic(model, content, tin, tout):
    return {
        "id": "msg-mock",
        "type": "message",
        "role": "assistant",
        "model": model,
        "content": [{"type": "text", "text": content}],
        "stop_reason": "end_turn",
        "usage": {"input_tokens": tin, "output_tokens": tout},
    }


def error_anthropic():
    return {"type": "error", "error": {"type": "api_error", "message": OUTAGE}}


def parse_gemini(path, body):
    match = re.search(r"/models/([^:]+):generateContent", path)
    model = match.group(1) if match else "gemini-mock"
    system = " ".join(
        part.get("text", "")
        for part in body.get("system_instruction", {}).get("parts", [])
    )
    user = " ".join(
        part.get("text", "")
        for content in body.get("contents", [])
        if content.get("role") == "user"
        for part in content.get("parts", [])
    )
    return system, user, model


def respond_gemini(model, content, tin, tout):
    return {
        "candidates": [
            {
                "content": {"parts": [{"text": content}], "role": "model"},
                "finishReason": "STOP",
                "index": 0,
            }
        ],
        "usageMetadata": {
            "promptTokenCount": tin,
            "candidatesTokenCount": tout,
            "totalTokenCount": tin + tout,
        },
        "modelVersion": model,
    }


def error_gemini():
    return {"error": {"code": 500, "message": OUTAGE, "status": "INTERNAL"}}


def parse_bedrock(path, body):
    match = re.search(r"/model/([^/]+)/converse", path)
    model = match.group(1) if match else "bedrock-mock"
    system = " ".join(block.get("text", "") for block in body.get("system", []))
    user = " ".join(
        block.get("text", "")
        for message in body.get("messages", [])
        if message.get("role") == "user"
        for block in message.get("content", [])
    )
    return system, user, model


def respond_bedrock(model, content, tin, tout):
    return {
        "output": {
            "message": {"role": "assistant", "content": [{"text": content}]}
        },
        "stopReason": "end_turn",
        "usage": {"inputTokens": tin, "outputTokens": tout, "totalTokens": tin + tout},
        "metrics": {"latencyMs": 1},
    }


def error_bedrock():
    return {"message": OUTAGE}


def parse_cohere(path, body):
    return parse_openai(path, body)  # same messages shape, system as a message


def respond_cohere(model, content, tin, tout):
    return {
        "id": "chat-mock",
        "message": {"role": "assistant", "content": [{"type": "text", "text": content}]},
        "finish_reason": "COMPLETE",
        "usage": {
            "billed_units": {"input_tokens": tin, "output_tokens": tout},
            "tokens": {"input_tokens": tin, "output_tokens": tout},
        },
    }


def error_cohere():
    return {"message": OUTAGE}


def parse_watsonx(path, body):
    system, user, _ = parse_openai(path, body)
    return system, user, body.get("model_id", "watsonx-mock")


def respond_watsonx(model, content, tin, tout):
    return {
        "id": "chat-mock",
        "model_id": model,
        "choices": [
            {
                "index": 0,
                "message": {"role": "assistant", "content": content},
                "finish_reason": "stop",
            }
        ],
        "usage": {
            "prompt_tokens": tin,
            "completion_tokens": tout,
            "total_tokens": tin + tout,
        },
        "created": 0,
    }


def error_watsonx():
    return {"errors": [{"code": "server_error", "message": OUTAGE}], "trace": "mock"}


def error_neutral():
    return {"error": OUTAGE}


# (path predicate, parse, respond, error) per chat endpoint.
CHAT_ROUTES = [
    (lambda p: p == "/v1/chat", parse_neutral, respond_neutral, error_neutral),
    (lambda p: p == "/openai/v1/chat/completions", parse_openai, respond_openai, error_openai),
    (lambda p: p == "/anthropic/v1/messages", parse_anthropic, respond_anthropic, error_anthropic),
    (lambda p: p.startswith("/gemini/") and p.endswith(":generateContent"), parse_gemini, respond_gemini, error_gemini),
    (lambda p: p.startswith("/bedrock/model/") and p.endswith("/converse"), parse_bedrock, respond_bedrock, error_bedrock),
    (lambda p: p == "/cohere/v2/chat", parse_cohere, respond_cohere, error_cohere),
    (lambda p: p == "/watsonx/ml/v1/text/chat", parse_watsonx, respond_watsonx, error_watsonx),
]


# --- The older effect->event endpoint (bespoke publish effect) ---------------


def interpret(effect, exec_id):
    tag = effect.get("tag")
    if tag == "requestPlan":
        request = effect.get("request", "")
        return {
            "tag": "planReturned",
            "plan": "1. gather sources on '%s'  2. draft  3. review" % request,
        }
    if tag == "searchWeb":
        return {
            "tag": "webSearchReturned",
            "findings": ["web: primary source", "web: recent survey"],
        }
    if tag == "searchDocs":
        return {
            "tag": "docSearchReturned",
            "findings": ["docs: internal design note"],
        }
    if tag == "requestDraft":
        return {"tag": "draftReturned", "draft": _next_draft(exec_id)}
    if tag == "requestReview":
        return {"tag": "reviewReturned", "score": _review_score(effect.get("draft", ""))}
    if tag == "publishDraft":
        return {
            "tag": "publishReturned",
            "url": "http://localhost:%d/publications/1" % PORT,
        }
    return None


class Handler(BaseHTTPRequestHandler):
    def _send(self, status, payload):
        body = json.dumps(payload).encode()
        self.send_response(status)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(body)))
        self.send_header("Access-Control-Allow-Origin", "*")
        self.end_headers()
        self.wfile.write(body)

    def do_OPTIONS(self):
        # CORS preflight (the Elm app runs on another port and each provider
        # codec sends its own auth headers).
        self.send_response(204)
        self.send_header("Access-Control-Allow-Origin", "*")
        self.send_header("Access-Control-Allow-Methods", "POST, OPTIONS")
        self.send_header(
            "Access-Control-Allow-Headers",
            "Content-Type, Idempotency-Key, X-Api-Key, Api-Key, Authorization, "
            "Anthropic-Version, Anthropic-Dangerous-Direct-Browser-Access, X-Goog-Api-Key",
        )
        self.end_headers()

    def do_GET(self):
        if self.path == "/health":
            self._send(200, {"ok": True})
        else:
            self._send(404, {"error": "not found"})

    def _inject_failure(self, key):
        """Return True if this delivery should fail with a 500."""
        if FAIL_FIRST and key:
            # A retried effect carries a new attempt number AND a new
            # superstep in its key; normalise both away so the retry of a
            # failed effect is recognised (and allowed to succeed).
            stripped = re.sub(r":a\d+$", "", re.sub(r":s\d+:", ":", key))
            with _lock:
                if stripped not in _seen_first:
                    _seen_first.add(stripped)
                    return True
        return random.random() < FAIL_RATE

    def do_POST(self):
        path, _, query = self.path.partition("?")

        length = int(self.headers.get("Content-Length", "0"))
        try:
            body = json.loads(self.rfile.read(length) or b"{}")
        except ValueError:
            self._send(400, {"error": "invalid JSON"})
            return

        key = self.headers.get("Idempotency-Key", "")
        exec_id = key.split(":s", 1)[0] if key else "default"

        with _lock:
            stored = _replies.get(key)
        if stored is not None:
            self._send(200, stored)  # idempotent replay
            return

        for matches, parse, respond, error in CHAT_ROUTES:
            if matches(path):
                time.sleep(LATENCY)
                if self._inject_failure(key):
                    self._send(500, error())
                    return
                system, user, model = parse(path, body)
                content = behave(system, user, exec_id)
                if content is None:
                    self._send(400, error() | {"detail": "unroutable system prompt"})
                    return
                payload = respond(model, content, _tokens(system, user), _tokens(content))
                if key:
                    with _lock:
                        _replies[key] = payload
                self._send(200, payload)
                return

        if path == "/interpret":
            time.sleep(LATENCY)
            if self._inject_failure(key):
                self._send(500, error_neutral())
                return
            response = interpret(body, exec_id)
            if response is None:
                self._send(400, {"error": "unknown effect tag: %r" % body.get("tag")})
                return
            if key:
                with _lock:
                    _replies[key] = response
            self._send(200, response)
            return

        self._send(404, {"error": "not found"})

    def log_message(self, fmt, *args):
        print("mock-llm: %s" % (fmt % args))


if __name__ == "__main__":
    print(
        "mock-llm: listening on http://localhost:%d (latency %.1fs, fail rate %.0f%%%s)"
        % (PORT, LATENCY, FAIL_RATE * 100, ", fail-first" if FAIL_FIRST else "")
    )
    ThreadingHTTPServer(("127.0.0.1", PORT), Handler).serve_forever()
