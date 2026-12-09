// The reader's personal tokens, on their account page: for an app of theirs
// (the Obsidian plugin) to sync their notes with. Listed with when each was
// last used; made, named for where it's used, and shown that once, to copy;
// deleted, cutting off what uses it.
import { createElement as __, useState } from 'react'
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query'
import { Copy, KeyRound, Trash2 } from 'lucide-react'
import { match } from 'ts-pattern'
import { createApiToken, deleteApiToken, type ApiToken } from '../api'
import { apiTokensQuery } from '../queries'
import { formatDateTime } from '../lib'
import './api_tokens.scss'

const MAX_NAME_LENGTH = 100;  // MAX_TOKEN_NAME_LENGTH in the API's core/api_tokens.ts

export function ApiTokens() {
  const queryClient     = useQueryClient();
  const tokens          = useQuery(apiTokensQuery());
  const [name, setName] = useState('');
  const [made, setMade] = useState<{ name: string, token: string } | null>(null);
  const [copied, setCopied] = useState(false);
  const refresh         = () => queryClient.invalidateQueries({queryKey: apiTokensQuery().queryKey});

  const create = useMutation({
    mutationFn: () => createApiToken(name),
    onSuccess:  async(result) => {
      setMade({name: result.name, token: result.token});
      setCopied(false);
      setName('');
      await refresh();
    },
  });
  const remove = useMutation({mutationFn: deleteApiToken, onSuccess: refresh});

  const copy = async(token: string) => {
    await navigator.clipboard.writeText(token);
    setCopied(true);
  };

  return (
    __('section', {className: 'api-tokens'},
      __('h2', {}, __(KeyRound, {size: 16, 'aria-hidden': true}), 'Personal tokens'),
      __('p', {className: 'muted'},
        'For an app of yours to sync your notes with, such as the Obsidian plugin. ',
        'A token can reach your notes and their folders, nothing else.',
      ),
      made !== null && __('div', {className: 'api-token-made', role: 'status'},
        __('p', {}, `Your token for ${made.name}. Copy it now: it won't be shown again.`),
        __('div', {className: 'api-token-value'},
          __('code', {}, made.token),
          __('button', {type: 'button', onClick: () => copy(made.token)},
            __(Copy, {size: 14, 'aria-hidden': true}), copied ? 'Copied' : 'Copy',
          ),
        ),
        __('button', {type: 'button', className: 'link', onClick: () => setMade(null)}, 'Done'),
      ),
      match(tokens)
        .with({status: 'pending'}, () => null)
        .with({status: 'error'}, (t) => __('p', {className: 'error'}, t.error.message))
        .with({status: 'success'}, (t) => (
          t.data.items.length === 0
            ? null
            : __('ul', {className: 'api-token-list'}, t.data.items.map((token) => (
              __(TokenRow, {
                key:      token.id,
                token,
                deleting: remove.isPending && remove.variables === token.id,
                onDelete: () => {
                  if (window.confirm(`Delete the token for ${token.name}? What uses it will stop syncing.`)) {
                    remove.mutate(token.id);
                  }
                },
              })
            )))
        ))
        .exhaustive(),
      __('form', {
        className: 'api-token-form',
        onSubmit:  (e: React.FormEvent) => {
          e.preventDefault();
          create.mutate();
        },
      },
        __('input', {
          value:        name,
          maxLength:    MAX_NAME_LENGTH,
          placeholder:  'Where it\'s used, e.g. "Obsidian on my laptop"',
          'aria-label': 'Token name',
          onChange:     (e: React.ChangeEvent<HTMLInputElement>) => setName(e.target.value),
        }),
        __('button', {type: 'submit', disabled: name.trim().length === 0 || create.isPending},
          create.isPending ? 'Making' : 'Make a token'
        ),
      ),
      create.isError && __('p', {className: 'error'}, create.error.message),
      remove.isError && __('p', {className: 'error'}, remove.error.message),
    )
  );
}

function TokenRow({token, deleting, onDelete}: {token: ApiToken, deleting: boolean, onDelete: () => void}) {
  return (
    __('li', {},
      __('div', {},
        __('strong', {}, token.name),
        __('div', {className: 'muted'},
          `Made ${formatDateTime(token.createdAt)} · `,
          token.lastUsedAt === null ? 'never used' : `last used ${formatDateTime(token.lastUsedAt)}`,
        ),
      ),
      __('button', {
        type: 'button', className: 'api-token-delete', onClick: onDelete, disabled: deleting,
        title: 'Delete this token', 'aria-label': `Delete the token for ${token.name}`,
      }, __(Trash2, {size: 15})),
    )
  );
}
