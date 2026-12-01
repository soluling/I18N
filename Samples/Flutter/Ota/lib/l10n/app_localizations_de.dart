// ignore: unused_import
import 'package:intl/intl.dart' as intl;

import 'app_localizations.dart';

// ignore_for_file: type=lint

/// The translations for German (`de`).
class AppLocalizationsDe extends AppLocalizations {
  AppLocalizationsDe([String locale = 'de']) : super(locale);

  @override
  String get appTitle => 'Fahrzeitrechner';

  @override
  String get drivingTime => 'Fahrzeit';

  @override
  String get distance => 'Fahrstrecke';

  @override
  String get distanceHint => 'Entfernung in Kilometern';

  @override
  String get speed => 'Geschwindigkeit';

  @override
  String get speedHint => 'Geschwindigkeit in Kilometern pro Stunde';

  @override
  String get calculate => 'Berechnen';

  @override
  String result(int hours, int minutes) {
    String _temp0 = intl.Intl.pluralLogic(
      hours,
      locale: localeName,
      other: '$hours Stunden',
      one: '$hours Stunde',
    );
    String _temp1 = intl.Intl.pluralLogic(
      minutes,
      locale: localeName,
      other: '$minutes Minuten',
      one: '$minutes Minute',
    );
    return 'Die Fahrzeit beträgt $_temp0 $_temp1';
  }

  @override
  String resultMinutes(int minutes) {
    String _temp0 = intl.Intl.pluralLogic(
      minutes,
      locale: localeName,
      other: '$minutes Minuten',
      one: '$minutes Minute',
    );
    return 'Die Fahrzeit beträgt $_temp0';
  }

  @override
  String get language => 'Sprache';

  @override
  String get checkTranslations => 'Nach neuen Übersetzungen suchen';

  @override
  String get translationsChecked =>
      'Die neuesten Übersetzungen werden verwendet';
}
