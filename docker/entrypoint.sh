#!/bin/bash
set -e

if [ ! -z "$http_proxy" ]; then
    export HTTP_PROXY="$http_proxy"
    export HTTPS_PROXY="$http_proxy"
    export ftp_proxy="$http_proxy"
    export all_proxy="$http_proxy"
    echo "[Proxy] System proxy set to $http_proxy"
fi

if [ ! -z "$DEEPSEEK_API_KEY" ]; then
    export ANTHROPIC_BASE_URL="https://api.deepseek.com/anthropic"
    export ANTHROPIC_AUTH_TOKEN="$DEEPSEEK_API_KEY"
    export ANTHROPIC_MODEL="deepseek-v4-pro[1m]"
    export ANTHROPIC_DEFAULT_OPUS_MODEL="deepseek-v4-pro[1m]"
    export ANTHROPIC_DEFAULT_SONNET_MODEL="deepseek-v4-pro[1m]"
    export ANTHROPIC_DEFAULT_HAIKU_MODEL="deepseek-v4-flash"
    export CLAUDE_CODE_SUBAGENT_MODEL="deepseek-v4-flash"
    export CLAUDE_CODE_EFFORT_LEVEL=max

    export COPILOT_PROVIDER_TYPE=anthropic
    export COPILOT_PROVIDER_BASE_URL=https://api.deepseek.com/anthropic
    export COPILOT_PROVIDER_API_KEY="$DEEPSEEK_API_KEY"
    export COPILOT_MODEL=deepseek-v4-pro
    export COPILOT_PROVIDER_MAX_PROMPT_TOKENS=840000
    export COPILOT_PROVIDER_MAX_OUTPUT_TOKENS=128000
    export COPILOT_OFFLINE=true
fi

if [ "$1" = "codex" ]; then
    echo "[Docker-Bridge] Detecting Codex command, initializing Moon Bridge..."
    
    cat <<EOF > /tmp/moon_config.yml
mode: "Transform"
server:
  addr: "127.0.0.1:38440"
models:
  deepseek-v4-pro:
    context_window: 1000000
    max_output_tokens: 384000
    default_reasoning_level: "high"
EOF

    moonbridge --config /tmp/moon_config.yml > /tmp/moonbridge.log 2>&1 &
    sleep 1
    
    export OPENAI_BASE_URL="http://127.0.0.1:38440/v1"
fi

exec "$@"
