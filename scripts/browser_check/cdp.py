from urllib.parse import urlparse
import base64
import json
import os
import socket
import struct
import time


class BrowserSession:
    def __init__(self, websocket_url):
        self.ws = WebSocket(websocket_url)
        self.next_id = 1

    def close(self):
        self.ws.close()

    def enable(self):
        self.call("Page.enable")
        self.call("Runtime.enable")
        self.call("Network.enable")
        self.call("Emulation.setEmulatedMedia", {"media": "screen"})

    def clear_cookies(self):
        self.call("Network.clearBrowserCookies")

    def set_script_execution_enabled(self, enabled):
        self.call("Emulation.setScriptExecutionDisabled", {"value": not enabled})

    def set_viewport(self, width, height):
        self.call(
            "Emulation.setDeviceMetricsOverride",
            {
                "width": width,
                "height": height,
                "deviceScaleFactor": 1,
                "mobile": width <= 640,
            },
        )

    def navigate(self, url):
        self.evaluate('document.documentElement.setAttribute("data-browser-check-navigation", "pending")')
        navigation = self.call("Page.navigate", {"url": url})
        if navigation.get("errorText"):
            raise RuntimeError("navigation failed: " + navigation["errorText"])
        if "loaderId" in navigation:
            self.wait_until('document.readyState === "complete" && !document.documentElement.hasAttribute("data-browser-check-navigation")', "new document")
        else:
            # A fragment navigation keeps its document and has no new loader.
            self.wait_until('document.readyState === "complete" && location.href === ' + json.dumps(url), "same-document navigation")
            self.evaluate('document.documentElement.removeAttribute("data-browser-check-navigation")')

    def location(self):
        return self.evaluate("window.location.href")

    def exists(self, selector):
        return self.evaluate(f"document.querySelector({json.dumps(selector)}) !== null")

    def count(self, selector):
        return self.evaluate(f"document.querySelectorAll({json.dumps(selector)}).length")

    def visible_text(self, selector):
        return self.evaluate(
            f"document.querySelector({json.dumps(selector)})?.innerText.trim() || ''"
        )

    def enabled_button_values(self, selector):
        return self.evaluate(
            f"Array.from(document.querySelectorAll({json.dumps(selector)}), button => button.disabled ? null : button.value).filter(value => value !== null)"
        )

    def active_element_matches(self, selector):
        return self.evaluate(
            f"document.activeElement instanceof Element && document.activeElement.matches({json.dumps(selector)})"
        )

    def mark_exercise(self):
        self.evaluate(
            """
            (() => {
              const exercise = document.querySelector("#exercise");
              if (!exercise) throw new Error("missing exercise");
              exercise.setAttribute("data-browser-check-pending", "true");
            })()
            """
        )

    def click(self, selector, value=None):
        self.evaluate(
            f"""
            (() => {{
              const candidates = Array.from(document.querySelectorAll({json.dumps(selector)}));
              const expectedValue = {json.dumps(value)};
              const element = candidates.find(candidate =>
                !candidate.disabled && (expectedValue === null || candidate.value === expectedValue)
              );
              if (!element) throw new Error("missing element " + {json.dumps(selector)} + " at " + location.pathname);
              element.click();
            }})()
            """
        )

    def click_and_wait(self, selector, value=None):
        # An earlier form submission can still emit its load event after its
        # replacement exercise becomes visible. Wait for a new document itself.
        self.evaluate('document.documentElement.setAttribute("data-browser-check-navigation", "pending")')
        self.click(selector, value)
        self.wait_until('document.readyState === "complete" && !document.documentElement.hasAttribute("data-browser-check-navigation")', "new document")

    def wait_until(self, expression, description, timeout=15):
        deadline = time.time() + timeout
        last_error = None
        while time.time() < deadline:
            try:
                if self.evaluate(expression):
                    return
            except RuntimeError as exc:
                last_error = exc
            time.sleep(0.05)
        suffix = f": {last_error}" if last_error else ""
        raise TimeoutError(f"timed out waiting for {description}{suffix}")

    def evaluate(self, expression):
        result = self.call(
            "Runtime.evaluate",
            {
                "expression": expression,
                "returnByValue": True,
                "awaitPromise": True,
            },
        )
        if "exceptionDetails" in result:
            raise RuntimeError("browser JS failed: " + json.dumps(result["exceptionDetails"]))
        value = result["result"]
        if value.get("type") == "undefined":
            return None
        return value.get("value")

    def capture_screenshot(self, path):
        result = self.call("Page.captureScreenshot", {"format": "png", "fromSurface": True})
        data = base64.b64decode(result["data"])
        if len(data) < 1024:
            raise RuntimeError(f"screenshot too small for {path}")
        path.write_bytes(data)

    def call(self, method, params=None):
        call_id = self.next_id
        self.next_id += 1
        self.ws.send_json({"id": call_id, "method": method, "params": params or {}})
        deadline = time.time() + 15
        while time.time() < deadline:
            try:
                message = self.ws.recv_json(deadline - time.time())
            except socket.timeout:
                continue
            if message.get("id") == call_id:
                if "error" in message:
                    raise RuntimeError(f"CDP {method} failed: {message['error']}")
                return message.get("result", {})
            # Navigation waits inspect the document. No caller consumes protocol
            # notifications; retaining every network event grows without bound.
        raise TimeoutError(f"timed out waiting for CDP response to {method}")


class WebSocket:
    def __init__(self, url):
        parsed = urlparse(url)
        self.sock = socket.create_connection((parsed.hostname, parsed.port), timeout=10)
        key = base64.b64encode(os.urandom(16)).decode("ascii")
        path = parsed.path + (("?" + parsed.query) if parsed.query else "")
        request = (
            f"GET {path} HTTP/1.1\r\n"
            f"Host: {parsed.hostname}:{parsed.port}\r\n"
            "Upgrade: websocket\r\n"
            "Connection: Upgrade\r\n"
            f"Sec-WebSocket-Key: {key}\r\n"
            "Sec-WebSocket-Version: 13\r\n"
            "\r\n"
        )
        self.sock.sendall(request.encode("ascii"))
        response = read_until(self.sock, b"\r\n\r\n")
        if b" 101 " not in response.split(b"\r\n", 1)[0]:
            raise RuntimeError("websocket handshake failed: " + response.decode("utf-8", "replace"))

    def close(self):
        try:
            self.sock.close()
        except OSError:
            pass

    def send_json(self, payload):
        data = json.dumps(payload, separators=(",", ":")).encode("utf-8")
        self.send_frame(0x1, data)

    def recv_json(self, timeout):
        self.sock.settimeout(max(timeout, 0.1))
        while True:
            opcode, payload = self.recv_frame()
            if opcode == 0x1:
                return json.loads(payload.decode("utf-8"))
            if opcode == 0x8:
                raise RuntimeError("websocket closed by browser")
            if opcode == 0x9:
                self.send_frame(0xA, payload)

    def send_frame(self, opcode, payload):
        first = 0x80 | opcode
        length = len(payload)
        if length < 126:
            header = struct.pack("!BB", first, 0x80 | length)
        elif length < 65536:
            header = struct.pack("!BBH", first, 0x80 | 126, length)
        else:
            header = struct.pack("!BBQ", first, 0x80 | 127, length)
        mask = os.urandom(4)
        masked = bytes(byte ^ mask[index % 4] for index, byte in enumerate(payload))
        self.sock.sendall(header + mask + masked)

    def recv_frame(self):
        first, second = read_exact(self.sock, 2)
        opcode = first & 0x0F
        masked = second & 0x80
        length = second & 0x7F
        if length == 126:
            length = struct.unpack("!H", read_exact(self.sock, 2))[0]
        elif length == 127:
            length = struct.unpack("!Q", read_exact(self.sock, 8))[0]
        mask = read_exact(self.sock, 4) if masked else b""
        payload = read_exact(self.sock, length)
        if masked:
            payload = bytes(byte ^ mask[index % 4] for index, byte in enumerate(payload))
        return opcode, payload


def read_exact(sock, size):
    chunks = []
    remaining = size
    while remaining:
        chunk = sock.recv(remaining)
        if not chunk:
            raise RuntimeError("socket closed unexpectedly")
        chunks.append(chunk)
        remaining -= len(chunk)
    return b"".join(chunks)


def read_until(sock, delimiter):
    data = b""
    while delimiter not in data:
        chunk = sock.recv(4096)
        if not chunk:
            raise RuntimeError("socket closed unexpectedly")
        data += chunk
    return data
