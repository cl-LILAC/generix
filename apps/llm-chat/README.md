# LLM Studio

**Sidebar** or **Ctrl+Shift+B** hides and restores conversations and attachments.
The draft, search filter and divider position survive the toggle. **Ctrl+B**
still attaches a Workbench buffer. Text and code wrap visually. Copy, Workbench
and Eval use the original code.

## System prompts

Cycle **Preset** to apply a different preset to the current chat. Click
**Prompt...** to see and edit the selected preset. Enter inserts a newline.
**Save preset** or **Ctrl+Enter** updates this chat and future chats using that
preset. An empty prompt omits the system message. Other saved chats keep their
own prompt snapshots. **Reset** puts the original registered text in the editor
for review. Save to keep it, or use **Cancel** or **Esc** to discard edits.

Studio stores prompt overrides in `presets.sexp` alongside the conversation
index, normally in `~/.local/share/generix/chats/`. The registered presets
still supply temperature, token limits and descriptions.

## Models

Use **Host** to select the endpoint. **Refresh** or **Ctrl+R** reads its catalog.
Click **Model** to cycle forward, or right-click to go back. Selection sets the
model ID for the next message. **Load** requests a preload without sending a
chat message when the endpoint supports it. Refresh to check whether a router
has finished starting a model.

| Endpoint | Discovery and switching |
| --- | --- |
| Avalon on chungus2, port 18190 | The deployed service starts one model with `-m`. Both `/v1/models` and `/models` list only the active alias. Its `/props` reports a single model and the server has no `/models/load` route. |
| [llama.cpp router](https://github.com/ggml-org/llama.cpp/blob/master/tools/server/README.md) | When `/props` reports `role=router`, Studio reads model status from `/v1/models` and can POST the selected ID to `/models/load`. An accepted request can precede readiness. |
| [Ollama](https://docs.ollama.com/faq#how-can-i-preload-a-model-into-ollama-to-get-faster-response-times) | `/api/tags` lists installed models. `/api/ps` reports loaded models. Load uses an empty, non-streaming `/api/generate` request. Sending a chat can also load a model. |
| Open WebUI | `/api/models` lists model and profile IDs available to the configured key (by default, `~/.openwebui-api-key`). Studio sends the chosen ID to `/api/chat/completions`. This catalog does not establish GPU residency or grant control over Avalon. |

The two Avalon launch profiles, `qwen4` and `muse-glimmer`, use different
server builds. Changing profiles through the host's `llm-switch` helper restarts
the shared service and coordinates with Switchyard-managed Ollama. Ollama can
be offline while Avalon owns the GPU. Studio leaves these host operations to
the operator. Use **Refresh** after a host switch to discover the new alias.
