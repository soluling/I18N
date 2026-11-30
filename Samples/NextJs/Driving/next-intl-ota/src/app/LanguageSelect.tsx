'use client';

import { useTransition } from 'react';
import { useRouter } from 'next/navigation';
import { useTranslations } from 'next-intl';
import { setLanguage } from './actions';

export default function LanguageSelect({ locale, languages }: { locale: string, languages: { id: string, name: string }[] }) {
  const t = useTranslations('Language');
  const router = useRouter();
  const [pending, startTransition] = useTransition();

  // The server renders the page again in the new language
  function change(value: string) {
    startTransition(async () => {
      await setLanguage(value);
      router.refresh();
    });
  }

  return (
    <label>
      {t('label')}
      <select value={locale} disabled={pending} onChange={event => change(event.target.value)}>
        {languages.map(language => <option key={language.id} value={language.id}>{language.name}</option>)}
      </select>
    </label>
  );
}
