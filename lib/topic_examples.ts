// The embeddings of the questions a chat message is compared with to tell
// whether it's about the collection (see core/chat_guardrails.ts): asked of
// the embeddings server once, and kept; asked again after a failure.
import { OFF_TOPIC_EXAMPLES, ON_TOPIC_EXAMPLES } from '../core/chat_guardrails.ts';
import { embed } from './embeddings.ts';

export type TopicExamples = { onTopic: number[][], offTopic: number[][] };

let examples: Promise<TopicExamples> | null = null;

// The examples' embeddings; null when the embeddings server can't give them
export const topicExamples = async(): Promise<TopicExamples | null> => {
  if (examples === null) {
    examples = embed([...ON_TOPIC_EXAMPLES, ...OFF_TOPIC_EXAMPLES]).then((all) => ({
      onTopic:  all.slice(0, ON_TOPIC_EXAMPLES.length),
      offTopic: all.slice(ON_TOPIC_EXAMPLES.length),
    }));
  }
  try {
    return await examples;
  }
  catch {
    examples = null;
    return null;
  }
};
