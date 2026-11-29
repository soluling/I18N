<script setup>
import { computed, inject, onMounted, ref, watchEffect } from 'vue';
import { useI18n } from 'vue-i18n';
import { getOtaLanguages } from '@soluling/vue-i18n';
import { STORAGE_KEY } from './i18n';
import { BUILT_IN_LANGUAGES, OTA_OPTIONS, PROJECT_GUID } from './ota';

const { t, locale } = useI18n();

// The controller of installOta (see main.js)
const ota = inject('ota');

const distance = ref(220);
const speed = ref(88);
const result = ref(null);
const languages = ref(BUILT_IN_LANGUAGES);
const status = ref(null);

const canCalculate = computed(() => (distance.value > 0) && (speed.value > 0));

// Strings in code: the page title and the language of the document follow the active language
watchEffect(() => {
  document.title = t('pageTitle');
  document.documentElement.lang = locale.value;
});

// Add the languages published in Soluling Cloud, so that a language added there is in the list
// without a new release
onMounted(async () => {
  if (!PROJECT_GUID)
    return;

  const published = await getOtaLanguages(PROJECT_GUID, { ...OTA_OPTIONS, fileFilter: fileName => fileName.endsWith('.json') });
  languages.value = [...languages.value, ...published.filter(id => !languages.value.includes(id))];
});

// The name of a language in that language, such as suomi for fi
function getLanguageName(id) {
  try {
    return new Intl.DisplayNames([id], { type: 'language' }).of(id);
  } catch {
    return id;
  }
}

function calculate() {
  const totalMinutes = Math.round(60*distance.value/speed.value);

  result.value = { hours: Math.floor(totalMinutes/60), minutes: totalMinutes % 60 };
}

// Plural forms: t(key, count) selects the form, and {n} is the count
const resultText = computed(() => {
  const minutes = t('duration.minutes', result.value.minutes);

  if (result.value.hours === 0)
    return t('resultMinutes', { minutes });
  else
    return t('result', { hours: t('duration.hours', result.value.hours), minutes });
});

// Load the published messages of the language before showing it, so that a language added only in
// Soluling Cloud has its messages at once
async function changeLanguage(value) {
  localStorage.setItem(STORAGE_KEY, value);
  await ota.load(value);
  locale.value = value;
}

// Checks Soluling Cloud at once, and shows newer translations without reloading the page
async function checkTranslations() {
  if (!PROJECT_GUID) {
    status.value = 'notSet';
    return;
  }

  await ota.update();
  status.value = 'checked';
}
</script>

<template>
  <form @submit.prevent="calculate">
    <h1>{{ t('drivingTime') }}</h1>

    <label>
      {{ t('distance') }}
      <input type="number" :title="t('distanceHint')" v-model.number="distance" />
    </label>

    <label>
      {{ t('speed') }}
      <input type="number" :title="t('speedHint')" v-model.number="speed" />
    </label>

    <button type="submit" :disabled="!canCalculate">{{ t('calculate') }}</button>

    <p v-if="result">{{ resultText }}</p>

    <label>
      {{ t('language') }}
      <select :value="locale" @change="changeLanguage($event.target.value)">
        <option v-for="id in languages" :key="id" :value="id">{{ getLanguageName(id) }}</option>
      </select>
    </label>

    <button type="button" @click="checkTranslations">{{ t('checkTranslations') }}</button>

    <p v-if="status === 'checked'">{{ t('translationsChecked') }}</p>
    <p v-if="status === 'notSet'">Set VITE_SOLULING_PROJECT_GUID in .env.local to get the translations over the air</p>
  </form>
</template>
