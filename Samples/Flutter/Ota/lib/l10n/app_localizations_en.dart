// ignore: unused_import
import 'package:intl/intl.dart' as intl;

import 'app_localizations.dart';

// ignore_for_file: type=lint

/// The translations for English (`en`).
class AppLocalizationsEn extends AppLocalizations {
  AppLocalizationsEn([String locale = 'en']) : super(locale);

  @override
  String get appTitle => 'Driving Time Calculator';

  @override
  String get drivingTime => 'Driving Time';

  @override
  String get distance => 'Driving distance';

  @override
  String get distanceHint => 'Distance in kilometers';

  @override
  String get speed => 'Driving speed';

  @override
  String get speedHint => 'Speed in kilometers per hour';

  @override
  String get calculate => 'Calculate now';

  @override
  String result(int hours, int minutes) {
    String _temp0 = intl.Intl.pluralLogic(
      hours,
      locale: localeName,
      other: '$hours hours',
      one: '$hours hour',
    );
    String _temp1 = intl.Intl.pluralLogic(
      minutes,
      locale: localeName,
      other: '$minutes minutes',
      one: '$minutes minute',
    );
    return 'Driving time is $_temp0 $_temp1';
  }

  @override
  String resultMinutes(int minutes) {
    String _temp0 = intl.Intl.pluralLogic(
      minutes,
      locale: localeName,
      other: '$minutes minutes',
      one: '$minutes minute',
    );
    return 'Driving time is $_temp0';
  }

  @override
  String get language => 'Language';

  @override
  String get checkTranslations => 'Check for new translations';

  @override
  String get translationsChecked => 'The newest translations are in use';
}
