"""Genflow transport for user-owned Modal compute. Only the SDK handles credentials."""
import json
from pathlib import Path
import sys


def request():
    import modal
    action, arg, *rest = sys.argv[1:]
    if action == "submit":
        wan = modal.Cls.from_name("genflow-wan-720p-v1", "Wan")()
        call = wan.generate.spawn(Path(arg).read_bytes(), Path(rest[0]).read_text(encoding="utf-8"))
        return {"id": call.object_id}

    call = modal.FunctionCall.from_id(arg)
    if action == "poll":
        graph = call.get_call_graph()
        if not graph:
            return {"state": "pending"}
        node, = graph
        if node.function_call_id != arg:
            raise ValueError("Inconsistent Modal call")
        return {"state": {"PENDING": "pending", "SUCCESS": "ready"}.get(node.status.name, "failed")}
    if action == "collect":
        result = call.get(timeout=0)
        from hashlib import sha256
        checksum = sha256()
        outputs = modal.Volume.from_name("genflow-wan-results-v1")
        with open(rest[0], "xb") as stream:
            for chunk in outputs.read_file(arg + ".mp4"):
                if stream.tell() + len(chunk) > 512 * 1024**2:
                    raise ValueError("Invalid Modal video")
                checksum.update(chunk)
                stream.write(chunk)
        if checksum.hexdigest() != result["sha256"]:
            raise ValueError("Modal video checksum mismatch")
        return {"stats": result["stats"]}
    raise ValueError("Unknown action")


if __name__ == "__main__":
    try:
        print(json.dumps(request()))
    except Exception as exc:
        # Do not leak credentials, local paths, URLs or prompts through SDK errors.
        print(json.dumps({"error": type(exc).__name__}))
        sys.exit(1)
