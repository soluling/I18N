// Over-the-air translations from Soluling Cloud for React Intl (react-intl, FormatJS). The messages
// published in Soluling Cloud replace the application's own messages of the language, so a
// translation fix or a new language reaches the users without a new build:
//
//   import { IntlProvider } from 'react-intl';
//   import { useOtaMessages } from '@soluling/react-intl';
//
//   const { messages, ready } = useOtaMessages('<project GUID>', language, ownMessages[language]);
//
//   return ready && (
//     <IntlProvider locale={language} defaultLocale="en" messages={messages}>
//       <App />
//     </IntlProvider>
//   );
//
// The manifest, the browser cache, and the checks are in @soluling/ota, the over-the-air core of
// Soluling's JavaScript libraries.

import { useCallback, useEffect, useRef, useState } from 'react';
import { guardMessages, loadOtaFile, OtaOptions, parseJson, withParents } from '@soluling/ota';

// The published languages, for the application's language list, so that an application needs only
// this package
export { getOtaLanguages, SOLULING_API_URL, SOLULING_CDN_URL } from '@soluling/ota';
export type { OtaOptions } from '@soluling/ota';

// The messages of a language, by id, as React Intl's IntlProvider takes them
export type Messages = Record<string, string>;

// The options of loadOtaMessages and useOtaMessages: those of @soluling/ota, and the application's
// original messages. By default the published .json files are used.
export interface OtaMessagesOptions extends OtaOptions
{
  // The original messages of this version of the application, such as the en.json of formatjs
  // extract ({ "id": { "defaultMessage": "..." } }) or { "id": "text" }. With them, a published
  // translation is used only when its original text is the same, so that a text changed in a later
  // version but kept in the same id doesn't get the translation of the new text. Default none: the
  // published translations are used as they are
  original?: Record<string, unknown> | null;

  // Compare the original texts when original is given. Default true
  guard?: boolean;
}

// The messages of a published file. A runtime file is { "id": "text" }; a value that is an object,
// as in an extracted file, gives its defaultMessage or message.
function parseMessages(data: string): Messages | null
{
  let json: unknown;

  try
  {
    json = JSON.parse(data);
  }
  catch
  {
    return null;
  }

  if (!json || (typeof json !== 'object') || Array.isArray(json))
    return null;

  let messages: Messages = {};

  for (let [id, value] of Object.entries(json as Record<string, unknown>))
  {
    if (typeof value === 'string')
      messages[id] = value;
    else if (value && (typeof value === 'object'))
    {
      let item = value as Record<string, unknown>;
      let text = (typeof item.defaultMessage === 'string') ? item.defaultMessage : item.message;

      if (typeof text === 'string')
        messages[id] = text;
    }
  }

  return messages;
}

/**
 * The messages of the language: the ones published in Soluling Cloud, over the application's own
 * messages, which keep the ids that the published file doesn't have. After the first visit, the
 * published messages saved in the browser come at once, and a newer file is checked for in the
 * background once a day and used on the next load. Resolves to the application's own messages
 * when nothing is published for the language, the first download fails or takes longer than
 * timeout, or projectGuid is empty.
 *
 * @param projectGuid The GUID of the Soluling Cloud project, from its Manage page
 * @param language The language of the messages, such as fi. A language with a region, such as
 *   fi-FI, uses the file of fi when it has none of its own.
 * @param ownMessages The application's own messages of the language, if any
 */
export async function loadOtaMessages(
  projectGuid: string,
  language: string,
  ownMessages?: Messages | null,
  options?: OtaMessagesOptions | null): Promise<Messages | undefined>
{
  let own = ownMessages || undefined;
  let guid = (projectGuid || '').trim();

  if (!guid || !language)
    return own;

  let appOriginal = ((options?.guard !== false) && options?.original) || null;

  let file = await loadOtaFile(guid, withParents([language]), {
    fileFilter: fileName => fileName.toLowerCase().endsWith('.json'),
    ...(options || {}),
    originals: !!appOriginal,
  });

  let published = file ? parseMessages(file.data) : null;

  if (!published)
    return own;

  // The translations of this version's texts: an id whose original text changed keeps the
  // application's own message
  if (appOriginal)
    published = guardMessages(published, parseJson(file!.original), appOriginal);

  return { ...(own || {}), ...published };
}

export interface OtaMessages
{
  // The messages for IntlProvider: the published ones over the application's own
  messages: Messages | undefined;

  // False until the messages of the language are loaded. Render IntlProvider when it is true, so
  // the application doesn't show its own translations first and then the published ones.
  ready: boolean;

  // Checks Soluling Cloud for newer messages now and uses them, such as for a "Check for new
  // translations" command. Resolves when done.
  update: () => Promise<void>;
}

/**
 * The messages of the language for React Intl's IntlProvider, with the published ones over the
 * application's own: see loadOtaMessages. Loads them again when the language changes.
 */
export function useOtaMessages(
  projectGuid: string,
  language: string,
  ownMessages?: Messages | null,
  options?: OtaMessagesOptions | null): OtaMessages
{
  let [state, setState] = useState<{ language: string, messages: Messages | undefined } | null>(null);

  // The options are read when loading, so that an options object made on each render doesn't
  // load the messages again
  let optionsRef = useRef(options);
  optionsRef.current = options;

  useEffect(() =>
  {
    let active = true;

    loadOtaMessages(projectGuid, language, ownMessages, optionsRef.current).then(messages =>
    {
      if (active)
        setState({ language, messages });
    });

    return () => { active = false; };
  }, [projectGuid, language, ownMessages]);

  let update = useCallback(async () =>
  {
    let messages = await loadOtaMessages(projectGuid, language, ownMessages, { ...(optionsRef.current || {}), refresh: true });
    setState({ language, messages });
  }, [projectGuid, language, ownMessages]);

  let ready = (state !== null) && (state.language === language);

  return {
    messages: ready ? state!.messages : (ownMessages || undefined),
    ready,
    update,
  };
}
