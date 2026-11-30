'use client';

import { useState, useTransition } from 'react';
import { useRouter } from 'next/navigation';
import { useTranslations } from 'next-intl';
import { checkTranslations } from './actions';

// Checks Soluling Cloud at once, and shows newer translations without reloading the page
export default function CheckTranslations() {
  const t = useTranslations('Ota');
  const router = useRouter();
  const [pending, startTransition] = useTransition();
  const [status, setStatus] = useState<'checked' | 'notSet' | null>(null);

  function check() {
    startTransition(async () => {
      const checked = await checkTranslations();
      setStatus(checked ? 'checked' : 'notSet');
      router.refresh();
    });
  }

  return (
    <>
      <button type="button" disabled={pending} onClick={check}>{t('check')}</button>
      {(status === 'checked') && <p>{t('checked')}</p>}
      {(status === 'notSet') && <p>Set SOLULING_PROJECT_GUID in .env.local to get the translations over the air</p>}
    </>
  );
}
