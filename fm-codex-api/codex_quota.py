import json
import math
import os
import subprocess
from datetime import datetime, timedelta, timezone


def quota():
    env = {key: value for key, value in os.environ.items()
           if key not in {"FM_CODEX_TOKEN", "OPENAI_API_KEY", "CODEX_API_KEY"}}
    messages = [
        {"id": 1, "method": "initialize", "params": {"clientInfo": {"name": "fm_codex_quota", "version": "1.0.0"}}},
        {"method": "initialized"},
        {"id": 2, "method": "account/rateLimits/read"},
    ]
    with subprocess.Popen(
        ["/usr/bin/timeout", "14", "/usr/local/bin/codex", "app-server", "--listen", "stdio://"],
        stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
        encoding="utf-8", env=env
    ) as child:
        try:
            child.stdin.write(json.dumps(messages[0]) + "\n")
            child.stdin.flush()
            for line in child.stdout:
                event = json.loads(line)
                if event.get("id") == 1 and "result" in event:
                    break
            else:
                raise ValueError("Codex initialization failed")
            for message in messages[1:]:
                child.stdin.write(json.dumps(message) + "\n")
            child.stdin.flush()
            for line in child.stdout:
                event = json.loads(line)
                if event.get("id") == 2:
                    data = event["result"]
                    break
            else:
                raise ValueError("Codex quota request failed")
        finally:
            child.terminate()
            child.wait()
    bucket = (data.get("rateLimitsByLimitId") or {}).get("codex") or data.get("rateLimits")
    if not isinstance(bucket, dict):
        raise ValueError("No Codex quota bucket")
    fields = []
    available = True
    for key, label in (("primary", "短周期"), ("secondary", "长周期")):
        window = bucket.get(key)
        if not isinstance(window, dict):
            continue
        used = window.get("usedPercent")
        if not isinstance(used, (float, int)) or not math.isfinite(used) or not 0 <= used <= 100:
            continue
        available &= used < 100
        duration = window.get("windowDurationMins")
        if isinstance(duration, int) and duration > 0:
            if duration % 1440 == 0:
                label = f"{duration // 1440} 天"
            elif duration % 60 == 0:
                label = f"{duration // 60} 小时"
            else:
                label = f"{duration} 分钟"
        text = f"剩余 {100-used:g}%"
        resets = window.get("resetsAt")
        if isinstance(resets, int) and resets > 0:
            reset = datetime.fromtimestamp(resets, timezone(timedelta(hours=8)))
            text += f"，{reset:%m-%d %H:%M} 重置（北京时间）"
        fields.append([label, text])
    if not fields:
        raise ValueError("Quota windows have no usable data")
    return {"available": available, "fields": fields}
