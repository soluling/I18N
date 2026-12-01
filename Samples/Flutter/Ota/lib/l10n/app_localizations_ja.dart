// ignore: unused_import
import 'package:intl/intl.dart' as intl;

import 'app_localizations.dart';

// ignore_for_file: type=lint

/// The translations for Japanese (`ja`).
class AppLocalizationsJa extends AppLocalizations {
  AppLocalizationsJa([String locale = 'ja']) : super(locale);

  @override
  String get appTitle => '運転時間計算機';

  @override
  String get drivingTime => '運転時間';

  @override
  String get distance => '走行距離';

  @override
  String get distanceHint => '距離 (キロメートル)';

  @override
  String get speed => '速度';

  @override
  String get speedHint => '速度 (キロメートル毎時)';

  @override
  String get calculate => '計算';

  @override
  String result(int hours, int minutes) {
    String _temp0 = intl.Intl.pluralLogic(
      hours,
      locale: localeName,
      other: '$hours 時間',
    );
    String _temp1 = intl.Intl.pluralLogic(
      minutes,
      locale: localeName,
      other: '$minutes 分',
    );
    return '運転時間は $_temp0 $_temp1 です';
  }

  @override
  String resultMinutes(int minutes) {
    String _temp0 = intl.Intl.pluralLogic(
      minutes,
      locale: localeName,
      other: '$minutes 分',
    );
    return '運転時間は $_temp0 です';
  }

  @override
  String get language => '言語';

  @override
  String get checkTranslations => '新しい翻訳を確認';

  @override
  String get translationsChecked => '最新の翻訳を使用しています';
}
