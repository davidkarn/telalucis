// OpenRouter chat completions (for process-ocred-books and
// consolidate-footnote-insights, see cli/), or a local server's (see
// LOCAL_MODEL_PREFIX). Needs OPENROUTER_KEY for OpenRouter's.
import type { JSONSchema7 } from 'json-schema';
import type { LlmUsage } from '../core/llm_requests.ts';

export type ORMessage = {
  role: 'system' | 'user' | 'assistant',
  content: string
};

// A tool call the model made, as OpenAI's form gives it: its arguments are JSON text
export type ORToolCall = { id: string, type: 'function', function: { name: string, arguments: string } };

// A conversation's messages with tools: the model's tool calls, and each
// call's result (a "tool" message, naming the call)
export type ORChatMessage =
  | ORMessage
  | { role: 'assistant', content: string | null, tool_calls: ORToolCall[] }
  | { role: 'tool', tool_call_id: string, content: string };

export type ORResponseFormat = {
  type: 'json_schema',
  json_schema: { name: string, strict: boolean, schema: JSONSchema7 }
};

// The parts of an OpenRouter chat completion response this code reads. id:
// OpenRouter's generation id. usage: completion_tokens includes the reasoning
// tokens; cost, in US dollars, is there when asked for (USAGE_ACCOUNTING).
export type ORResponse = {
  id?: string,
  error?: { message?: string },
  // finish_reason "length": the answer was cut off at its token limit
  choices?: { message?: { content?: unknown }, finish_reason?: string | null }[],
  usage?: LlmUsage,
};

// Asks OpenRouter to report the request's cost (and cached and reasoning tokens) in its usage
export const USAGE_ACCOUNTING = { usage: { include: true } };

// How much a reasoning model thinks (OpenRouter's reasoning parameter): not at all, at most
// max_tokens (1024 at least), or at an effort. For Claude on chat completions an effort is
// a share of the request's max_tokens, not Claude's own effort, so a budget is the surer.
// Left out, the model's default.
export type ORReasoning = { enabled: false } | { max_tokens: number } | { effort: ReasoningEffort };

export const REASONING_EFFORTS = ['minimal', 'low', 'medium', 'high', 'xhigh', 'max'] as const;
type ReasoningEffort = typeof REASONING_EFFORTS[number];

// --reasoning's value: "off", a budget of tokens ("2000"), or an effort ("low")
export const parseReasoning = (value: string): ORReasoning => {
  if (value === 'off') {
    return { enabled: false };
  }
  else if (/^\d+$/.test(value)) {
    return { max_tokens: Math.max(1024, Number(value)) };
  }
  else if ((REASONING_EFFORTS as readonly string[]).includes(value)) {
    return { effort: value as ReasoningEffort };
  }
  else {
    throw new Error(`--reasoning: "off", a number of tokens, or one of ${ REASONING_EFFORTS.join(', ') }`);
  }
};

// A reasoning setting as named in a file name ("off", "2000", "low")
export const reasoningName = (reasoning: ORReasoning): string => (
  'enabled' in reasoning ? 'off' : 'max_tokens' in reasoning ? String(reasoning.max_tokens) : reasoning.effort
);

// A model on a local server with an OpenAI-style API (llama-server, LM
// Studio, Ollama) is named "local/<its name>": asked at LOCAL_LLM_URL
// (http://localhost:8080/v1 when not set), without a key
export const LOCAL_MODEL_PREFIX = 'local/';

export const isLocalModel = (model: string): boolean => model.startsWith(LOCAL_MODEL_PREFIX);

const endpoint = (model: string) => (
  isLocalModel(model)
    ? {
        url:     `${ process.env.LOCAL_LLM_URL ?? 'http://localhost:8080/v1' }/chat/completions`,
        model:   model.slice(LOCAL_MODEL_PREFIX.length),
        headers: {},
      }
    : {
        url:     'https://openrouter.ai/api/v1/chat/completions',
        model,
        headers: {
          Authorization:  'Bearer ' + process.env.OPENROUTER_KEY,
          'HTTP-Referer': 'https://webdever.net',
          'X-Title':      'Webdever',
        },
      }
);

// A chat completion request's body, as sent alone (makeOpenRouterRequest) or in a batch (see
// lib/open_router_batches.ts). maxTokens: the answer's limit, thinking included; the
// provider's when not given.
export const chatRequestBody = (
  msgs: ORChatMessage[], responseFormat: ORResponseFormat | undefined, model: string,
  reasoning?: ORReasoning, maxTokens?: number,
) => ({
  model:    endpoint(model).model,
  messages: msgs,
  ...(responseFormat ? { response_format: responseFormat } : {}),
  ...(reasoning ? { reasoning } : {}),
  ...(maxTokens === undefined ? {} : { max_tokens: maxTokens }),
  // only OpenRouter's providers that follow the response format
  ...(responseFormat && !isLocalModel(model) ? { provider: { require_parameters: true } } : {}),
});

// How many times a request whose connection fails (the server closing it, a
// dropped network) is tried again, and how long before each try, longer each
// time
const NETWORK_RETRIES = 3;
const RETRY_DELAY_MS  = 5000;

// A fetch tried again when its connection fails: fetch rejects with a
// TypeError ("fetch failed") then, and answers any reply the server makes
const fetchRetrying = async(url: string, init: RequestInit, attempt = 1): Promise<Response> => {
  try {
    return await fetch(url, init);
  }
  catch (e) {
    if (!(e instanceof TypeError) || attempt > NETWORK_RETRIES) {
      throw e;
    }
    else {
      const cause = (e.cause as Error | undefined)?.message ?? e.message;
      console.warn(`request to ${ url } failed (${ cause }); trying again (${ attempt }/${ NETWORK_RETRIES })`);
      await new Promise((resolve) => setTimeout(resolve, RETRY_DELAY_MS * attempt));
      return fetchRetrying(url, init, attempt + 1);
    }
  }
};

// extra: more of the request's body (USAGE_ACCOUNTING). A request whose
// connection fails is tried again (see fetchRetrying).
export const makeOpenRouterRequest = (
  msgs: ORMessage[], responseFormat?: ORResponseFormat, model: string = 'openai/gpt-4o',
  reasoning?: ORReasoning, maxTokens?: number, extra: Record<string, unknown> = {},
) => {
  const to = endpoint(model);

  return fetchRetrying(to.url, {
    method:  'POST',
    headers: { ...to.headers, 'Content-Type': 'application/json' },
    body:    JSON.stringify({ ...chatRequestBody(msgs, responseFormat, model, reasoning, maxTokens), ...extra }),
  })
    .then((result) => result.json() as Promise<ORResponse>);
};

// The message content of a structured-output response, parsed; throws on an error response
export const parseJsonResponse = <T>(response: ORResponse): T => {
  if (response.error) {
    throw new Error(response.error.message ?? JSON.stringify(response.error));
  }
  else {
    const content = response.choices?.[0]?.message?.content;
    const cutOff  = response.choices?.[0]?.finish_reason === 'length';

    if (typeof content !== 'string') {
      throw new Error('no content in response: ' + JSON.stringify(response));
    }
    else {
      try {
        return JSON.parse(content);
      }
      catch (e) {
        // a SyntaxError still, for callers telling answers that won't parse from failed requests
        throw cutOff ? new SyntaxError(`the answer was cut off at its token limit: ${ (e as Error).message }`) : e;
      }
    }
  }
};

// What a streamed answer came to: its text, the tools it called (none when
// it answered), its usage when the stream says (in its last chunk),
// OpenRouter's generation id, and why it ended ("length": cut off at its limit)
export type StreamedAnswer = {
  content: string, toolCalls: ORToolCall[], usage: LlmUsage | null, generationId: string | null,
  finishReason: string | null,
};

// A piece of a tool call as it streams: the first of a call's pieces (by its
// index) has its id and name, and its arguments come in pieces of their text
type ToolCallDelta = {
  index?: number, id?: string, function?: { name?: string, arguments?: string },
};

// A streamed chunk of a chat completion (server-sent events, "data: {...}")
type StreamChunk = {
  id?: string,
  error?: { message?: string },
  choices?: {
    delta?: { content?: string | null, tool_calls?: ToolCallDelta[] },
    finish_reason?: string | null,
  }[],
  usage?: LlmUsage,
};

// The tool calls with a streamed piece of one added to them
const withToolCallDelta = (calls: ORToolCall[], delta: ToolCallDelta): ORToolCall[] => {
  const index = delta.index ?? Math.max(0, calls.length - 1);
  const known = calls[index];

  if (known === undefined) {
    return [...calls, {
      id:       delta.id ?? `call_${ index }`,
      type:     'function',
      function: { name: delta.function?.name ?? '', arguments: delta.function?.arguments ?? '' },
    }];
  }
  else {
    return calls.map((c, i) => (i === index
      ? {
        ...c,
        function: {
          name:      c.function.name + (delta.function?.name ?? ''),
          arguments: c.function.arguments + (delta.function?.arguments ?? ''),
        },
      }
      : c));
  }
};

// The lines of server-sent events' data, as they come
async function* eventData(body: ReadableStream<Uint8Array>): AsyncGenerator<string> {
  const decoder = new TextDecoder();
  let buffered  = '';

  for await (const bytes of body) {
    buffered   += decoder.decode(bytes, { stream: true });
    const lines = buffered.split('\n');
    buffered    = lines.pop() ?? '';
    for (const line of lines) {
      // comments (": OPENROUTER PROCESSING") and other fields are passed over
      if (line.startsWith('data:')) {
        yield line.slice(5).trim();
      }
    }
  }
}

// Ask for a chat completion streamed, calling onText with each piece of its
// text as it comes, and onChunk with what the stream says of the request (its
// generation id, its usage) as it says it; the whole answer once it's done,
// with the tools it called. Throws when the request is refused, or the stream
// reports an error. extra: more of the request's body (USAGE_ACCOUNTING;
// tools and tool_choice).
export const streamChat = async(
  msgs: ORChatMessage[], model: string, onText: (text: string) => void,
  options: {
    reasoning?: ORReasoning, maxTokens?: number, signal?: AbortSignal, extra?: Record<string, unknown>,
    onChunk?: (about: { generationId?: string, usage?: LlmUsage }) => void,
  } = {},
): Promise<StreamedAnswer> => {
  const to       = endpoint(model);
  const response = await fetch(to.url, {
    method:  'POST',
    headers: { ...to.headers, 'Content-Type': 'application/json' },
    body:    JSON.stringify({
      ...chatRequestBody(msgs, undefined, model, options.reasoning, options.maxTokens),
      ...options.extra,
      stream: true,
    }),
    ...(options.signal ? { signal: options.signal } : {}),
  });

  if (!response.ok || response.body === null) {
    const message = await response.json().then((b: ORResponse) => b.error?.message, () => undefined);
    throw new Error(message ?? `the model's server answered ${ response.status } ${ response.statusText }`);
  }
  else {
    const answer: StreamedAnswer = {
      content: '', toolCalls: [], usage: null, generationId: null, finishReason: null,
    };

    for await (const data of eventData(response.body)) {
      if (data === '[DONE]') {
        break;
      }
      else if (data.length > 0) {
        const chunk = JSON.parse(data) as StreamChunk;
        const text  = chunk.choices?.[0]?.delta?.content ?? '';
        const calls = chunk.choices?.[0]?.delta?.tool_calls ?? [];

        answer.toolCalls    = calls.reduce(withToolCallDelta, answer.toolCalls);
        answer.finishReason = chunk.choices?.[0]?.finish_reason ?? answer.finishReason;

        if (chunk.id !== undefined || chunk.usage !== undefined) {
          answer.generationId = chunk.id ?? answer.generationId;
          answer.usage        = chunk.usage ?? answer.usage;
          options.onChunk?.({
            ...(chunk.id === undefined ? {} : { generationId: chunk.id }),
            ...(chunk.usage === undefined ? {} : { usage: chunk.usage }),
          });
        }
        if (chunk.error) {
          throw new Error(chunk.error.message ?? 'the model stopped with an error');
        }
        else if (text.length > 0) {
          answer.content += text;
          onText(text);
        }
      }
    }

    return answer;
  }
};
