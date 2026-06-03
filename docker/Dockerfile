# 使用 Ubuntu 24.04
FROM ubuntu:24.04

# 定义构建参数：宿主机 UID 和 GID
ARG USER_ID=1000
ARG GROUP_ID=1000
ARG USER_NAME=ai_dev

# 设置环境变量，确保安装过程无交互
ENV DEBIAN_FRONTEND=noninteractive

# 1. 安装基础系统依赖
RUN apt update && apt install -y \
    curl git build-essential ca-certificates \
    python3 python3-pip python3-venv pipx \
    sudo vim \
    && rm -rf /var/lib/apt/lists/*

# 2. 创建与宿主机一致的用户（先强行清理镜像自带的 1000 用户/组）
RUN (id -u ${USER_ID} >/dev/null 2>&1 && userdel -f $(id -un ${USER_ID}) || true) \
    && (getent group ${GROUP_ID} >/dev/null 2>&1 && groupdel $(getent group ${GROUP_ID} | cut -d: -f1) || true) \
    && groupadd -g ${GROUP_ID} ${USER_NAME} \
    && useradd -l -m -u ${USER_ID} -g ${GROUP_ID} -s /bin/bash ${USER_NAME} \
    && echo "${USER_NAME} ALL=(ALL) NOPASSWD:ALL" >> /etc/sudoers

# 3. 安装 Node.js (以 root 安装，全局可用)
RUN curl -fsSL https://deb.nodesource.com/setup_20.x | bash - \
    && apt-get install -y nodejs

# 4. 安装 Go (用于编译 Moon Bridge)
RUN curl -fsSL https://golang.org/dl/go1.22.2.linux-amd64.tar.gz -o go.tar.gz \
    && tar -C /usr/local -xzf go.tar.gz \
    && rm go.tar.gz
ENV PATH=$PATH:/usr/local/go/bin

# 5. 安装全局 Node 工具 (Claude Code, OpenCode, Codex)
RUN npm install -g @anthropic-ai/claude-code opencode-ai @github/copilot
RUN npm install -g @openai/codex 

# 6. 编译 Moon Bridge
WORKDIR /opt/moon-bridge
RUN git clone https://github.com/ZhiYi-R/moon-bridge.git . \
    && go build -o /usr/local/bin/moonbridge ./cmd/moonbridge \
    && chown -R ${USER_ID}:${GROUP_ID} /opt/moon-bridge

# 切换到非 root 用户进行后续操作
USER ${USER_NAME}
WORKDIR /home/${USER_NAME}

# 7. 安装 Python 工具：Aider (安装在用户目录下)
RUN pipx install aider-chat==0.86.2
ENV PATH=$PATH:/home/${USER_NAME}/.local/bin

# 8. 引入启动脚本
COPY --chown=${USER_NAME}:${USER_NAME} entrypoint.sh /usr/local/bin/entrypoint.sh
RUN sudo chmod +x /usr/local/bin/entrypoint.sh

WORKDIR /workspace
ENTRYPOINT ["/usr/local/bin/entrypoint.sh"]
CMD ["bash"]
