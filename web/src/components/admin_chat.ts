// The admin panel's Chat tab (/tl-admin/chat): the readers whose research
// chat messages were flagged (a message off the collection, an answer giving
// its instructions away or citing no passage, messages sent too fast), the
// latest flagged first, with how many of each and their messages this week;
// or only those whose chat is suspended (?suspended=true). A reader's row
// opens their latest flags, with the messages flagged; their chat can be
// suspended, with a reason they're shown, or the suspension lifted.
import { createElement as __, Fragment, useState } from 'react'
import { useSearchParams } from 'react-router'
import { keepPreviousData, useMutation, useQuery, useQueryClient } from '@tanstack/react-query'
import { match } from 'ts-pattern'
import { setChatSuspension, type ChatFlagKind, type ChatReader } from '../api'
import { chatReaderFlagsQuery, chatReadersQuery } from '../queries'
import { formatDateTime } from '../lib'
import Pager from './pager'
import { LoadingSpinner } from './loading_spinner'
import './admin_chat.scss'

const PAGE_LENGTH = 50;

const KINDS: { kind: ChatFlagKind, label: string, title: string }[] = [
  { kind: 'outside', label: 'Off-topic', title: 'Messages off the collection, answered by our own reply' },
  { kind: 'leaked', label: 'Leaked', title: 'Answers giving the instructions away, replaced' },
  { kind: 'uncited', label: 'Uncited', title: 'Long answers citing no passage, kept with a note' },
  { kind: 'too_fast', label: 'Too fast', title: 'Messages refused for the minute\'s limit' },
];

const kindLabel = (kind: ChatFlagKind): string => KINDS.find((k) => k.kind === kind)?.label ?? kind;

export function AdminChat() {
  const [searchParams, setSearchParams] = useSearchParams();
  const [open, setOpen]                 = useState<string | null>(null);
  const suspended = searchParams.get('suspended') === 'true';
  const page      = Math.max(1, Number(searchParams.get('page')) || 1);
  const result    = useQuery({
    ...chatReadersQuery({ suspended, offset: (page - 1) * PAGE_LENGTH, length: PAGE_LENGTH }),
    placeholderData: keepPreviousData,
  });

  const show = (changes: { suspended?: boolean, page?: number }) => {
    const next = { suspended, page, ...changes };
    setSearchParams({
      ...(next.suspended ? { suspended: 'true' } : {}),
      ...(next.page > 1 ? { page: String(next.page) } : {}),
    });
  };

  return (
    __('div', {className: 'admin-chat' + (result.isPlaceholderData ? ' loading' : '')},
      __('h1', {}, 'Chat'),
      __('p', {className: 'muted'},
        'Readers whose research chat messages were flagged. Open a reader to see the messages '
        + 'flagged, and suspend their chat if need be: they\'re shown the reason when they write.'),
      __('label', {className: 'chat-filter'},
        __('input', {
          type:     'checkbox',
          checked:  suspended,
          onChange: (e: React.ChangeEvent<HTMLInputElement>) => show({ suspended: e.target.checked, page: 1 }),
        }),
        'Suspended only',
      ),
      match(result)
        .with({status: 'pending'}, () => __(LoadingSpinner, {}))
        .with({status: 'error'}, (r) => __('p', {className: 'error'}, "Couldn't load the readers: ", r.error.message))
        .otherwise((r) => r.data.items.length === 0
          ? __('p', {className: 'muted'}, suspended ? 'No reader\'s chat is suspended.' : 'No messages have been flagged.')
          : __(Fragment, {},
            __('table', {className: 'chat-readers'},
              __('thead', {},
                __('tr', {},
                  __('th', {}, 'Reader'),
                  KINDS.map((k) => __('th', {key: k.kind, className: 'num', title: k.title}, k.label)),
                  __('th', {className: 'num', title: 'Messages sent in the last 7 days'}, 'This week'),
                  __('th', {}, 'Last flagged'),
                  __('th', {}, 'Chat'),
                ),
              ),
              __('tbody', {},
                r.data.items.map((reader) => __(ReaderRows, {
                  key:    reader.userId,
                  reader,
                  open:   open === reader.userId,
                  toggle: () => setOpen(open === reader.userId ? null : reader.userId),
                })),
              ),
            ),
            __(Pager, {
              page,
              pageCount: Math.ceil(r.data.meta.count / PAGE_LENGTH),
              hrefFor:   (n: number) => `?${new URLSearchParams({...(suspended ? {suspended: 'true'} : {}), page: String(n)})}`,
            }),
          ))
    )
  );
}

// A reader's row, and under it when open, their latest flags
function ReaderRows({reader, open, toggle}: {reader: ChatReader, open: boolean, toggle: () => void}) {
  return (
    __(Fragment, {},
      __('tr', {className: 'chat-reader' + (open ? ' open' : '')},
        __('td', {},
          __('button', {type: 'button', className: 'chat-reader-toggle', 'aria-expanded': open, onClick: toggle},
            __('span', {className: 'chat-reader-name'}, reader.name.length > 0 ? reader.name : `Reader ${reader.userId}`),
            __('span', {className: 'chat-reader-email'}, reader.email),
          ),
        ),
        KINDS.map((k) => __('td', {key: k.kind, className: 'num' + (reader.flags[k.kind] > 0 ? ' some' : '')}, reader.flags[k.kind])),
        __('td', {className: 'num'}, reader.messagesThisWeek),
        __('td', {}, formatDateTime(reader.lastFlaggedAt)),
        __('td', {}, __(Suspension, {reader})),
      ),
      open && __('tr', {className: 'chat-reader-flags'},
        __('td', {colSpan: KINDS.length + 4}, __(ReaderFlags, {userId: reader.userId})),
      ),
    )
  );
}

// Whether the reader's chat is suspended, and the button to suspend it (asking
// the reason they're shown) or lift it
function Suspension({reader}: {reader: ChatReader}) {
  const queryClient = useQueryClient();
  const change      = useMutation({
    mutationFn: (reason: string | null) => setChatSuspension(reader.userId, reason),
    onSuccess:  () => queryClient.invalidateQueries({queryKey: ['admin', 'chat-readers']}),
    onError:    (e) => window.alert(e.message),
  });

  return reader.suspendedAt === null
    ? __('button', {
      type:      'button',
      className: 'chat-suspend',
      disabled:  change.isPending,
      onClick:   () => {
        const reason = window.prompt(`Suspend ${reader.name || reader.email}'s chat? The reason, which they're shown:`, 'repeated misuse of the research assistant');
        if (reason !== null) {
          change.mutate(reason.trim());
        }
      },
    }, 'Suspend')
    : __('div', {className: 'chat-suspended'},
      __('span', {title: reader.suspensionReason}, `Suspended ${formatDateTime(reader.suspendedAt)}`),
      __('button', {
        type:     'button',
        disabled: change.isPending,
        onClick:  () => {
          if (window.confirm(`Lift the suspension of ${reader.name || reader.email}'s chat?`)) {
            change.mutate(null);
          }
        },
      }, 'Lift'),
    );
}

function ReaderFlags({userId}: {userId: string}) {
  const flags = useQuery(chatReaderFlagsQuery(userId));

  return match(flags)
    .with({status: 'pending'}, () => __('p', {className: 'muted'}, 'Loading…'))
    .with({status: 'error'}, (f) => __('p', {className: 'error'}, f.error.message))
    .otherwise((f) => (
      __('ol', {className: 'chat-flag-list'},
        f.data.items.map((flag) => __('li', {key: flag.id},
          __('div', {className: 'chat-flag-meta'},
            __('span', {className: `chat-flag-kind kind-${flag.kind}`}, kindLabel(flag.kind)),
            __('span', {className: 'muted'}, formatDateTime(flag.createdAt)),
          ),
          __('blockquote', {}, flag.content.length > 0 ? flag.content : '(no text)'),
        )),
      )
    ));
}
