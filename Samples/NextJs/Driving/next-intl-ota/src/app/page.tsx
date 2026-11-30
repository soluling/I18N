import { getLocale } from 'next-intl/server';
import { getOtaLanguages } from '@soluling/next-intl';
import Calculator from './Calculator';
import LanguageSelect from './LanguageSelect';
import CheckTranslations from './CheckTranslations';
import { BUILT_IN_LANGUAGES, OTA_OPTIONS, PROJECT_GUID } from '../ota';

// The name of a language in that language, such as suomi for fi
function getLanguageName(id: string): string {
  try {
    return new Intl.DisplayNames([id], { type: 'language' }).of(id) ?? id;
  } catch {
    return id;
  }
}

export default async function Home() {
  const locale = await getLocale();

  // The built-in languages and the languages published in Soluling Cloud, so that a language added
  // there is in the list without a new release
  const published = await getOtaLanguages(PROJECT_GUID, OTA_OPTIONS);
  const languages = [...BUILT_IN_LANGUAGES, ...published.filter(id => !BUILT_IN_LANGUAGES.includes(id))];

  return (
    <main>
      <Calculator />
      <LanguageSelect locale={locale} languages={languages.map(id => ({ id, name: getLanguageName(id) }))} />
      <CheckTranslations />
    </main>
  );
}
