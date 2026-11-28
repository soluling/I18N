import { enableProdMode } from '@angular/core';
import { platformBrowserDynamic } from '@angular/platform-browser-dynamic';
import { loadTranslations } from '@angular/localize';
import { getTranslations } from '@soluling/angular';

import { environment } from './environments/environment';

if (environment.production) {
  enableProdMode();
}

// The localized files are in src/locale with the extracted messages.json; angular.json copies them
// to the locale folder of the application
getTranslations('locale').then(translations =>
{
  if (translations)
    loadTranslations(translations);

  import('./app/app.module').then(module => 
  {
    platformBrowserDynamic()
      .bootstrapModule(module.AppModule)
      .catch(err => console.error(err));
  });      
});