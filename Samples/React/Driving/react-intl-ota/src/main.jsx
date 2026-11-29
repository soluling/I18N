import { useState } from 'react';
import { createRoot } from 'react-dom/client';
import { IntlProvider } from 'react-intl';
import { useOtaMessages } from '@soluling/react-intl';
import App from './App';
import { OTA_OPTIONS, PROJECT_GUID } from './ota';
import './index.css';

// The application's own translations. The ones published in Soluling Cloud replace them.
import messages_de from './translations/de.json';
import messages_fi from './translations/fi.json';
import messages_ja from './translations/ja.json';

const messages = {
  de: messages_de,
  fi: messages_fi,
  ja: messages_ja,
};

const STORAGE_KEY = 'language';

// The language selected by the user, or the language of the browser without the region code
function getInitialLanguage() {
  return localStorage.getItem(STORAGE_KEY) || (navigator.language || 'en').split(/[-_]/)[0];
}

function Root() {
  const [language, setLanguage] = useState(getInitialLanguage);

  // The messages published in Soluling Cloud over the application's own ones. English is the
  // original language, so it has no messages of its own: React Intl uses the default messages.
  const { messages: languageMessages, ready, update } = useOtaMessages(PROJECT_GUID, language, messages[language], OTA_OPTIONS);

  function changeLanguage(value) {
    localStorage.setItem(STORAGE_KEY, value);
    setLanguage(value);
  }

  // Shown when the messages of the language are loaded, so that the application doesn't show its
  // own translations first and then the published ones
  if (!ready)
    return null;

  return (
    <IntlProvider locale={language} defaultLocale="en" messages={languageMessages}>
      <App language={language} onLanguageChange={changeLanguage} onCheckTranslations={update} />
    </IntlProvider>
  );
}

createRoot(document.getElementById('root')).render(<Root />);
