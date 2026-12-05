// Readers' chats with an LLM about the collection (see core/chats.ts): their
// conversations, and answering a message. An answer is streamed as it's
// written, as events (ChatEvent): the conversation the message is in, the
// passages found for it, the answer's text a piece at a time, and the answer
// as saved. The model may search again before answering (see
// core/chat_tools.ts): each search is told the reader (searching), its
// passages added to those of the answer (passages, all of them), and what the
// model wrote before it is dropped. A message whose first search fails, or
// that the model refuses outright, is taken back, so it doesn't count toward
// the day's limits; once the model has started answering it counts, and an
// answer cut short is saved with why. Every request of the model is recorded
// in llm_requests, with what it cost.
import { Inject, Injectable } from '@nestjs/common';
import type { Kysely } from 'kysely';
import {
  CHAT_SYSTEM_PROMPT, chatLimits, suspendedMessage, chatReasoning, chatRequestMessages, CITATION_REMINDER, conversationTitle,
  DEFAULT_CHAT_MODEL, numberedPassages, searchQuery, type ChatPassage, type ChatTurn, type ChatUsage,
} from '../core/chats.ts';
import {
  isLimited, MAX_SEARCHES, SEARCH_TOOL, SEARCH_TOOL_NAME, searchingDescription, TOOL_LIMIT_REACHED,
  TOOL_SEARCH_LIMIT, toolError, toolResult, toolSearch, type ToolSearch,
} from '../core/chat_tools.ts';
import type { LlmRequestRecord, LlmUsage } from '../core/llm_requests.ts';
import { DEFAULT_LIMITS } from '../core/passage_search.ts';
import {
  checkedAnswer, OUTSIDE_COLLECTION_MODEL, OUTSIDE_COLLECTION_REPLY, outsideCollection, topicMargin,
} from '../core/chat_guardrails.ts';
import { topicExamples } from '../lib/topic_examples.ts';
import { ChatFlagActions, ChatFlagQueries } from '../model/chat_flags.ts';
import type { ChatFlagKind } from './database.ts';
import { recordLlmRequest } from '../lib/llm_request_log.ts';
import {
  isLocalModel, streamChat, USAGE_ACCOUNTING, type ORChatMessage, type ORToolCall,
} from '../lib/open_router.ts';
import { DEFAULT_SEARCH, searchPassages } from '../lib/passage_search.ts';
import { ChatActions, ChatQueries, type ConversationRow, type MessageRow } from '../model/chats.ts';
import { PassageFilterQueries } from '../model/passage_filters.ts';
import { DB } from './database.module.ts';
import type { Database } from './database.ts';

// The ConversationSummary and ChatMessage schemas in api.yaml
export type ConversationSummary = { id: string, title: string, createdAt: string, updatedAt: string };

export type ChatMessage = {
  id: string,
  role: 'user' | 'assistant',
  content: string,
  passages: ChatPassage[],
  error: string | null,
  createdAt: string,
};

// The events of an answer (the ChatEvent schema in api.yaml)
export type ChatEvent =
  | { type: 'conversation', conversation: ConversationSummary, message: ChatMessage, usage: ChatUsage }
  | { type: 'passages', passages: ChatPassage[], searchedByMeaning: boolean }
  | { type: 'searching', description: string }
  | { type: 'text', text: string }
  | { type: 'done', message: ChatMessage }
  | { type: 'error', message: string };

const summaryOf = (row: ConversationRow): ConversationSummary => ({
  id:        row.id,
  title:     row.title,
  createdAt: row.created_at.toISOString(),
  updatedAt: row.updated_at.toISOString(),
});

const messageOf = (row: MessageRow): ChatMessage => ({
  id:        row.id,
  role:      row.role,
  content:   row.content,
  passages:  row.passages,
  error:     row.error,
  createdAt: row.created_at.toISOString(),
});

const messageText = (e: unknown) => (e instanceof Error ? e.message : String(e));

// Why a message couldn't be sent: a limit reached (429), or the model not set up (503)
export class ChatRefused extends Error {
  constructor(message: string, readonly status: 403 | 429 | 503, readonly usage?: ChatUsage) {
    super(message);
  }
}

@Injectable()
export class ChatsService {
  constructor(@Inject(DB) private readonly db: Kysely<Database>) {}

  private model() {
    return process.env.CHAT_MODEL ?? DEFAULT_CHAT_MODEL;
  }

  usage(userId: string): Promise<ChatUsage> {
    return ChatQueries.findUsage(this.db, userId, chatLimits(process.env), new Date());
  }

  async conversations(userId: string) {
    const [rows, usage] = await Promise.all([ChatQueries.findConversations(this.db, userId), this.usage(userId)]);
    return { items: rows.map(summaryOf), usage };
  }

  // One of the reader's conversations and its messages; undefined when it isn't theirs
  async conversation(userId: string, id: string) {
    const row = await ChatQueries.findConversation(this.db, userId, id);

    if (row === undefined) {
      return undefined;
    }
    else {
      return { conversation: summaryOf(row), messages: (await ChatQueries.findMessages(this.db, id)).map(messageOf) };
    }
  }

  deleteConversation(userId: string, id: string): Promise<boolean> {
    return ChatActions.deleteConversation(this.db, userId, id);
  }

  // The messages before this one in the conversation; null when there's no
  // such conversation of the reader's
  async earlierMessages(userId: string, conversationId: string | null): Promise<MessageRow[] | null> {
    if (conversationId === null) {
      return [];
    }
    else if (await ChatQueries.findConversation(this.db, userId, conversationId) === undefined) {
      return null;
    }
    else {
      return ChatQueries.findMessages(this.db, conversationId);
    }
  }

  // Flag what a reader's message or its answer was stopped or marked for (see
  // model/chat_flags.ts); a flag that can't be kept is only logged, the
  // chat going on
  private async flag(userId: string, conversationId: string | null, kind: ChatFlagKind, content: string) {
    await ChatFlagActions.flag(this.db, { userId, conversationId, kind, content }).catch((e: unknown) => {
      console.error(`couldn't flag chat message (${ kind }, user ${ userId }): ${ messageText(e) }`);
    });
  }

  // Save the reader's message, unless their chat is suspended (403), or it's
  // over the day's or the minute's limits (429, the minute's flagged); what's
  // needed to answer it
  async send(userId: string, conversationId: string | null, content: string) {
    const model = this.model();

    if (!isLocalModel(model) && (process.env.OPENROUTER_KEY ?? '').length === 0) {
      throw new ChatRefused('Chat is unavailable: no OPENROUTER_KEY is set', 503);
    }

    const suspension = await ChatFlagQueries.findSuspension(this.db, userId);
    if (suspension) {
      throw new ChatRefused(suspendedMessage(suspension.reason), 403);
    }

    const sent = await ChatActions.sendMessage(this.db, {
      userId,
      conversationId,
      title:  conversationTitle(content),
      content,
      limits: chatLimits(process.env),
      now:    new Date(),
    });

    if (!sent.sent) {
      if (sent.tooFast) {
        await this.flag(userId, conversationId, 'too_fast', content);
      }
      throw new ChatRefused(sent.refused, 429, sent.usage);
    }
    else {
      return sent;
    }
  }

  // Answer a reader's message just sent (see send), emitting its events;
  // `started`: whether it started the conversation, which is taken back with it
  async answer(
    userId: string,
    sent: { conversation: ConversationRow, messageId: string, usage: ChatUsage },
    earlier: MessageRow[], content: string, started: boolean,
    emit: (event: ChatEvent) => void, signal: AbortSignal,
  ): Promise<void> {
    const model  = this.model();
    const turns  = earlier.map((m): ChatTurn => ({ role: m.role, content: m.content }));
    const given  = earlier.flatMap((m) => m.passages);
    const unsend = () => ChatActions.unsendMessage(this.db, sent.messageId, started ? sent.conversation.id : null);

    emit({
      type:         'conversation',
      conversation: summaryOf(sent.conversation),
      message:      {
        id: sent.messageId, role: 'user', content, passages: [], error: null, createdAt: new Date().toISOString(),
      },
      usage:        sent.usage,
    });

    let passages: ChatPassage[];
    let byMeaning: boolean;
    let outside: boolean;
    try {
      const report = await searchPassages(this.db, searchQuery(content, turns), { ...DEFAULT_SEARCH, meaningOptional: true });
      const topics = report.embedding === undefined ? null : await topicExamples();
      const margin = topics === null || report.embedding === undefined
        ? null
        : topicMargin(report.embedding, topics.onTopic, topics.offTopic);
      outside      = outsideCollection(report, margin);
      passages     = outside ? [] : numberedPassages(report.results, given);
      byMeaning    = report.meaningUnavailable === undefined;
      emit({ type: 'passages', passages, searchedByMeaning: byMeaning });
    }
    catch (e) {
      await unsend();
      emit({ type: 'error', message: `Couldn't search the collection: ${ messageText(e) }` });
      return;
    }

    // nothing in the collection near it: our own reply, the model not asked
    // (the message still counts against the day's limit)
    if (outside) {
      await this.flag(userId, sent.conversation.id, 'outside', content);
      emit({ type: 'text', text: OUTSIDE_COLLECTION_REPLY });
      const saved = await ChatActions.saveAnswer(this.db, {
        conversationId:   sent.conversation.id,
        content:          OUTSIDE_COLLECTION_REPLY,
        passages:         [],
        model:            OUTSIDE_COLLECTION_MODEL,
        error:            null,
        promptTokens:     null,
        completionTokens: null,
      });
      emit({ type: 'done', message: messageOf(saved) });
      return;
    }

    // a search the model asked for, its passages added to the answer's; what
    // the model is told it found
    const search = async(asked: ToolSearch): Promise<string> => {
      emit({ type: 'searching', description: searchingDescription(asked) });

      const limits = await PassageFilterQueries.findSearchBooks(this.db, asked);
      if (limits !== null && limits.bookIds.length === 0) {
        return toolResult(asked, limits.limits, [], new Set());
      }

      const report = await searchPassages(this.db, asked.query, {
        ...DEFAULT_SEARCH,
        meaning:         asked.mode !== 'words',
        words:           asked.mode !== 'meaning',
        cites:           !isLimited(asked),
        meaningOptional: asked.mode !== 'meaning',
        limits:          { ...DEFAULT_LIMITS, limit: TOOL_SEARCH_LIMIT },
        ...(limits === null ? {} : { bookIds: limits.bookIds }),
      });
      const before = new Set([...given, ...passages].map((p) => p.n));
      const found  = numberedPassages(report.results, [...given, ...passages]);

      passages  = [...passages, ...found.filter((p) => !passages.some((q) => q.passageId === p.passageId))];
      byMeaning = byMeaning && (asked.mode === 'words' || report.meaningUnavailable === undefined);
      emit({ type: 'passages', passages, searchedByMeaning: byMeaning });

      return toolResult(asked, limits?.limits ?? null, found, before);
    };

    // what the model is told of its call: the search's, unless it can't be made
    let searches = 0;
    const called = async(call: ORToolCall): Promise<string> => {
      const asked = call.function.name === SEARCH_TOOL_NAME
        ? toolSearch(call.function.arguments)
        : { error: `There's no tool named ${ call.function.name }.` };

      if ('error' in asked) {
        return toolError(asked.error);
      }
      else if (searches >= MAX_SEARCHES) {
        return TOOL_LIMIT_REACHED;
      }
      else {
        searches++;
        return search(asked).catch((e: unknown) => toolError(messageText(e)));
      }
    };

    const messages: ORChatMessage[] = chatRequestMessages(turns, passages, content);
    const thinking                  = chatReasoning(model);
    const parameters                = { reasoning: thinking.reasoning, max_tokens: thinking.maxTokens };
    const records: Omit<LlmRequestRecord, 'context'>[] = [];
    const totals                    = { prompt: 0, completion: 0, counted: false };
    let written                     = '';
    let error: string | null        = null;

    // the model's answer, a request at a time while it searches; on the last
    // search allowed it's asked to answer (tool_choice "none"), and one that
    // goes on calling it anyway is stopped
    for (let round = 0, done = false; !done && error === null; round++) {
      const startedAt                 = Date.now();
      const sentMessages              = [...messages];
      let usage: LlmUsage | null      = null;
      let generationId: string | null = null;
      let toolCalls: ORToolCall[]     = [];
      written                         = '';

      try {
        const answer = await streamChat(sentMessages, model, (text) => {
          written += text;
          emit({ type: 'text', text });
        }, {
          reasoning: thinking.reasoning,
          maxTokens: thinking.maxTokens,
          signal,
          extra:     {
            ...USAGE_ACCOUNTING,
            tools:       [SEARCH_TOOL],
            tool_choice: searches < MAX_SEARCHES ? 'auto' : 'none',
          },
          onChunk: (about) => {
            usage        = about.usage ?? usage;
            generationId = about.generationId ?? generationId;
          },
        });
        toolCalls = answer.toolCalls;
        if (answer.finishReason === 'length' && toolCalls.length === 0) {
          error = 'The answer was cut off at its length limit';
        }
      }
      catch (e) {
        error = signal.aborted ? 'Stopped before the answer was finished' : messageText(e);
      }

      const tokens = usage as LlmUsage | null;
      totals.prompt     += tokens?.prompt_tokens ?? 0;
      totals.completion += tokens?.completion_tokens ?? 0;
      totals.counted     = totals.counted || tokens !== null;
      records.push({
        source:     'chat',
        userId,
        model,
        messages:   sentMessages,
        parameters: { ...parameters, tools: [SEARCH_TOOL_NAME] },
        response:   toolCalls.length > 0
          ? JSON.stringify({ content: written, tool_calls: toolCalls })
          : written.length > 0 ? written : null,
        status:     signal.aborted ? 'stopped' : error === null ? 'ok' : 'error',
        error,
        usage,
        generationId,
        durationMs: Date.now() - startedAt,
      });

      if (error === null && toolCalls.length > 0 && round > MAX_SEARCHES) {
        error = 'The model went on searching without answering';
      }
      else if (error === null && toolCalls.length > 0) {
        // what it wrote before searching isn't the answer
        if (written.length > 0) {
          emit({ type: 'searching', description: 'Searching the collection again' });
        }
        messages.push({
          role: 'assistant', content: written.length > 0 ? written : null, tool_calls: toolCalls,
        });
        for (const call of toolCalls) {
          messages.push({ role: 'tool', tool_call_id: call.id, content: await called(call) });
        }
      }
      else {
        done = true;
      }
    }

    // each request of the model, numbered by its round
    const record = (answerId: string | null) => Promise.all(records.map((r, round) => (
      recordLlmRequest(this.db, {
        ...r,
        context: { conversationId: sent.conversation.id, messageId: sent.messageId, answerId, round },
      })
    )));

    if (error !== null && written.length === 0 && !signal.aborted) {
      // refused before answering: nothing to keep, nor to count
      await record(null);
      await unsend();
      emit({ type: 'error', message: `The model couldn't answer: ${ error }` });
    }
    else {
      // a finished answer checked: one giving its instructions away replaced,
      // a long one citing no passage noted (see core/chat_guardrails.ts)
      const checked = error === null && !signal.aborted
        ? checkedAnswer(written, [...given, ...passages].map((p) => p.n), `${ CHAT_SYSTEM_PROMPT }\n${ CITATION_REMINDER }`)
        : { kept: written, problem: null };
      if (checked.problem !== null) {
        await this.flag(userId, sent.conversation.id, checked.problem, content);
      }
      const saved = await ChatActions.saveAnswer(this.db, {
        conversationId:   sent.conversation.id,
        content:          checked.kept,
        passages,
        model,
        error,
        promptTokens:     totals.counted ? totals.prompt : null,
        completionTokens: totals.counted ? totals.completion : null,
      });
      await record(saved.id);
      emit({ type: 'done', message: messageOf(saved) });
    }
  }
}
