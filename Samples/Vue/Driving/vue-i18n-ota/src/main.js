import { createApp } from 'vue';
import { installOta } from '@soluling/vue-i18n';
import App from './App.vue';
import i18n from './i18n';
import { OTA_OPTIONS, PROJECT_GUID } from './ota';
import './index.css';

// The messages published in Soluling Cloud, merged over the application's own ones. Without a
// project GUID, only the application's own messages are used.
const ota = installOta(i18n, PROJECT_GUID, OTA_OPTIONS);

// Mount when the messages of the language are loaded, so that the application doesn't show its own
// translations first and then the published ones
ota.ready.finally(() => {
  createApp(App).use(i18n).provide('ota', ota).mount('#app');
});
