// ignore: unused_import
import 'package:intl/intl.dart' as intl;

import 'app_localizations.dart';

// ignore_for_file: type=lint

/// The translations for Finnish (`fi`).
class AppLocalizationsFi extends AppLocalizations {
  AppLocalizationsFi([String locale = 'fi']) : super(locale);

  @override
  String get appTitle => 'Ajoaikalaskin';

  @override
  String get drivingTime => 'Ajoaika';

  @override
  String get distance => 'Ajomatka';

  @override
  String get distanceHint => 'Etäisyys kilometreinä';

  @override
  String get speed => 'Ajonopeus';

  @override
  String get speedHint => 'Nopeus kilometreinä tunnissa';

  @override
  String get calculate => 'Laske';

  @override
  String result(int hours, int minutes) {
    String _temp0 = intl.Intl.pluralLogic(
      hours,
      locale: localeName,
      other: '$hours tuntia',
      one: '$hours tunti',
    );
    String _temp1 = intl.Intl.pluralLogic(
      minutes,
      locale: localeName,
      other: '$minutes minuuttia',
      one: '$minutes minuutti',
    );
    return 'Ajoaika on $_temp0 $_temp1';
  }

  @override
  String resultMinutes(int minutes) {
    String _temp0 = intl.Intl.pluralLogic(
      minutes,
      locale: localeName,
      other: '$minutes minuuttia',
      one: '$minutes minuutti',
    );
    return 'Ajoaika on $_temp0';
  }

  @override
  String get language => 'Kieli';

  @override
  String get checkTranslations => 'Tarkista uudet käännökset';

  @override
  String get translationsChecked => 'Uusimmat käännökset ovat käytössä';
}
