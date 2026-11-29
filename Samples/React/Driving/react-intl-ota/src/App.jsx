import { useEffect, useState } from 'react';
import { FormattedMessage, useIntl } from 'react-intl';
import { getOtaLanguages } from '@soluling/react-intl';
import { BUILT_IN_LANGUAGES, OTA_OPTIONS, PROJECT_GUID } from './ota';

// The name of a language in that language, such as suomi for fi
function getLanguageName(id) {
  try {
    return new Intl.DisplayNames([id], { type: 'language' }).of(id);
  } catch {
    return id;
  }
}

export default function App({ language, onLanguageChange, onCheckTranslations }) {
  const intl = useIntl();
  const [distance, setDistance] = useState('220');
  const [speed, setSpeed] = useState('88');
  const [result, setResult] = useState(null);
  const [languages, setLanguages] = useState(BUILT_IN_LANGUAGES);
  const [status, setStatus] = useState(null);

  // Add the languages published in Soluling Cloud, so that a language added there is in the list
  // without a new release
  useEffect(() => {
    if (!PROJECT_GUID)
      return;

    getOtaLanguages(PROJECT_GUID, { ...OTA_OPTIONS, fileFilter: fileName => fileName.endsWith('.json') }).then(published => {
      setLanguages(current => [...current, ...published.filter(id => !current.includes(id))]);
    });
  }, []);

  // Checks Soluling Cloud at once, and shows newer translations without reloading the page
  async function checkTranslations() {
    if (!PROJECT_GUID) {
      setStatus('notSet');
      return;
    }

    await onCheckTranslations();
    setStatus('checked');
  }

  const canCalculate = (Number(distance) > 0) && (Number(speed) > 0);

  // A string in code
  const pageTitle = intl.formatMessage({ id: 'pageTitle', defaultMessage: 'Driving Time Calculator' });

  useEffect(() => {
    document.title = pageTitle;
  }, [pageTitle]);

  function calculate(event) {
    event.preventDefault();

    const totalMinutes = Math.round(60*Number(distance)/Number(speed));

    setResult({ hours: Math.floor(totalMinutes/60), minutes: totalMinutes % 60 });
  }

  return (
    <form onSubmit={calculate}>
      <h1><FormattedMessage id="drivingTime" defaultMessage="Driving Time" /></h1>

      <label>
        <FormattedMessage id="distance" defaultMessage="Driving distance" />
        <input
          type="number"
          title={intl.formatMessage({ id: 'distanceHint', defaultMessage: 'Distance in kilometers' })}
          value={distance}
          onChange={event => setDistance(event.target.value)}
        />
      </label>

      <label>
        <FormattedMessage id="speed" defaultMessage="Driving speed" />
        <input
          type="number"
          title={intl.formatMessage({ id: 'speedHint', defaultMessage: 'Speed in kilometers per hour' })}
          value={speed}
          onChange={event => setSpeed(event.target.value)}
        />
      </label>

      <button type="submit" disabled={!canCalculate}>
        <FormattedMessage id="calculate" defaultMessage="Calculate" />
      </button>

      {result && (
        <p>
          <FormattedMessage
            id="result"
            defaultMessage="Driving time is {hours, plural, =0 {} one {# hour} other {# hours}} {minutes, plural, one {# minute} other {# minutes}}"
            description="hours, minutes: The driving time"
            values={result}
          />
        </p>
      )}

      <label>
        <FormattedMessage id="language" defaultMessage="Language" />
        <select value={language} onChange={event => onLanguageChange(event.target.value)}>
          {languages.map(id => <option key={id} value={id}>{getLanguageName(id)}</option>)}
        </select>
      </label>

      <button type="button" onClick={checkTranslations}>
        <FormattedMessage id="checkTranslations" defaultMessage="Check for new translations" />
      </button>

      {(status === 'checked') && (
        <p><FormattedMessage id="translationsChecked" defaultMessage="The newest translations are in use" /></p>
      )}

      {(status === 'notSet') && (
        <p>Set VITE_SOLULING_PROJECT_GUID in .env.local to get the translations over the air</p>
      )}
    </form>
  );
}
