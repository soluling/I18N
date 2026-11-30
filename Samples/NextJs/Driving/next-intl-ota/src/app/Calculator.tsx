'use client';

import { useState, type FormEvent } from 'react';
import { useTranslations } from 'next-intl';

export default function Calculator() {
  const t = useTranslations('Driving');
  const [distance, setDistance] = useState('220');
  const [speed, setSpeed] = useState('88');
  const [result, setResult] = useState<{ hours: number, minutes: number } | null>(null);

  const canCalculate = (Number(distance) > 0) && (Number(speed) > 0);

  function calculate(event: FormEvent) {
    event.preventDefault();

    const totalMinutes = Math.round(60*Number(distance)/Number(speed));

    setResult({ hours: Math.floor(totalMinutes/60), minutes: totalMinutes % 60 });
  }

  return (
    <form onSubmit={calculate}>
      <h1>{t('title')}</h1>

      <label>
        {t('distance')}
        <input type="number" title={t('distanceHint')} value={distance} onChange={event => setDistance(event.target.value)} />
      </label>

      <label>
        {t('speed')}
        <input type="number" title={t('speedHint')} value={speed} onChange={event => setSpeed(event.target.value)} />
      </label>

      <button type="submit" disabled={!canCalculate}>{t('calculate')}</button>

      {/* The plural forms of the language come from the ICU message */}
      {result && <p>{t('result', result)}</p>}
    </form>
  );
}
