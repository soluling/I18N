import { useEffect, useState } from 'react';
import { useTranslation } from 'react-i18next';
import { getOtaLanguages, updateOtaTranslations } from '@soluling/i18next';
import { BUILT_IN_LANGUAGES, PROJECT_GUID } from './i18n';

// The name of a language in that language, such as suomi for fi
function getLanguageName(id) {
  try {
    return new Intl.DisplayNames([id], { type: 'language' }).of(id);
  } catch {
    return id;
  }
}

export default function App() {
  const { t, i18n } = useTranslation();
  const [distance, setDistance] = useState('220');
  const [speed, setSpeed] = useState('88');
  const [result, setResult] = useState(null);
  const [languages, setLanguages] = useState(BUILT_IN_LANGUAGES);
  const [status, setStatus] = useState(null);

  const canCalculate = (Number(distance) > 0) && (Number(speed) > 0);
  const language = i18n.resolvedLanguage || 'en';

  useEffect(() => {
    document.title = t('pageTitle');
  }, [t]);

  // Add the languages published in Soluling Cloud, so that a language added there is in the list
  // without a new release
  useEffect(() => {
    if (!PROJECT_GUID)
      return;

    getOtaLanguages(PROJECT_GUID, { fileFilter: fileName => fileName.endsWith('.json') }).then(published => {
      setLanguages(current => [...current, ...published.filter(id => !current.includes(id))]);
    });
  }, []);

  function calculate(event) {
    event.preventDefault();

    const totalMinutes = Math.round(60*Number(distance)/Number(speed));

    setResult({ hours: Math.floor(totalMinutes/60), minutes: totalMinutes % 60 });
  }

  // Checks Soluling Cloud at once, and shows newer translations without reloading the page
  async function checkTranslations() {
    if (!PROJECT_GUID) {
      setStatus('Set VITE_SOLULING_PROJECT_GUID in .env.local to get the translations over the air');
      return;
    }

    await updateOtaTranslations(i18n);
    setStatus(t('translationsChecked'));
  }

  function renderResult() {
    // The plural forms of the language: one and other in English, Finnish, and German, only other
    // in Japanese - i18next chooses the key, such as hours_one, by count
    const minutes = t('minutes', { count: result.minutes });

    if (result.hours === 0)
      return t('resultMinutes', { minutes });

    return t('result', { hours: t('hours', { count: result.hours }), minutes });
  }

  return (
    <form onSubmit={calculate}>
      <h1>{t('drivingTime')}</h1>

      <label>
        {t('distance')}
        <input
          type="number"
          title={t('distanceHint')}
          value={distance}
          onChange={event => setDistance(event.target.value)}
        />
      </label>

      <label>
        {t('speed')}
        <input
          type="number"
          title={t('speedHint')}
          value={speed}
          onChange={event => setSpeed(event.target.value)}
        />
      </label>

      <button type="submit" disabled={!canCalculate}>
        {t('calculate')}
      </button>

      {result && <p>{renderResult()}</p>}

      <label>
        {t('language')}
        <select value={language} onChange={event => i18n.changeLanguage(event.target.value)}>
          {languages.map(id => <option key={id} value={id}>{getLanguageName(id)}</option>)}
        </select>
      </label>

      <button type="button" onClick={checkTranslations}>
        {t('checkTranslations')}
      </button>

      {status && <p>{status}</p>}
    </form>
  );
}
