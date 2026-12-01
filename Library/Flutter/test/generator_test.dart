import 'package:flutter_test/flutter_test.dart';
import 'package:soluling_ota/src/generator.dart';

// The abstract class as flutter gen-l10n generates it, shortened
const generated = r'''
import 'package:flutter/widgets.dart';

abstract class AppLocalizations {
  AppLocalizations(String locale)
    : localeName = intl.Intl.canonicalizedLocale(locale.toString());

  final String localeName;

  static AppLocalizations? of(BuildContext context) {
    return Localizations.of<AppLocalizations>(context, AppLocalizations);
  }

  /// No description provided for @title.
  String get title;

  /// The calculated driving time
  String result(int hours, int minutes);

  String greeting(String name, DateTime date);
}

class _AppLocalizationsDelegate extends LocalizationsDelegate<AppLocalizations> {
  @override
  Future<AppLocalizations> load(Locale locale) {
    return SynchronousFuture<AppLocalizations>(lookupAppLocalizations(locale));
  }

  String notAMember(int x);
}
''';

const templateArb = r'''
{
  "@@locale": "en",
  "title": "Driving Time",
  "result": "{hours} h {minutes} min",
  "@result": {
    "placeholders": {
      "hours": { "type": "int", "format": "compact" },
      "minutes": { "type": "int" }
    }
  },
  "greeting": "It's ${name}'s day {date}",
  "@greeting": {
    "placeholders": {
      "date": { "type": "DateTime", "format": "yMd" }
    }
  }
}
''';

void main() {
  test('the members of the generated class, and only those', () {
    var members = readMembers(generated, 'AppLocalizations');

    expect(members.map((m) => m.name), ['title', 'result', 'greeting']);
    expect(members[0].parameters, isNull);
    expect(members[1].parameters, 'int hours, int minutes');
    expect(members[1].parameterNames, ['hours', 'minutes']);
    expect(members[2].parameterNames, ['name', 'date']);

    expect(() => readMembers(generated, 'OtherLocalizations'), throwsFormatException);
  });

  test("the settings of l10n.yaml, and gen-l10n's defaults", () {
    var defaults = L10nSettings.parse(null);

    expect(defaults.arbDir, 'lib/l10n');
    expect(defaults.outputDir, 'lib/l10n');
    expect(defaults.outputClass, 'AppLocalizations');
    expect(defaults.useEscaping, isFalse);

    var settings = L10nSettings.parse('arb-dir: res/arb\ntemplate-arb-file: strings_fi.arb\noutput-class: S\nuse-escaping: true\noutput-dir: lib/gen');

    expect(settings.arbDir, 'res/arb');
    expect(settings.outputDir, 'lib/gen');
    expect(settings.outputClass, 'S');
    expect(settings.useEscaping, isTrue);
    expect(settings.templateLocale({}), 'fi');
    expect(settings.templateLocale({'@@locale': 'en_US'}), 'en_US');
  });

  test('the generated subclass, template, and delegate', () {
    var text = generateOtaLocalizations(
      settings: L10nSettings.parse(null),
      templateArb: templateArb,
      generatedSource: generated,
      baseImport: 'app_localizations.dart',
    );

    expect(text, contains("import 'app_localizations.dart';"));
    expect(text, contains('class OtaAppLocalizations extends AppLocalizations {'));
    expect(text, contains("String get title => _ota?.text('title') ?? _base.title;"));
    expect(text, contains("_ota?.format('result', {'hours': hours, 'minutes': minutes}) ?? _base.result(hours, minutes);"));

    // The original texts as Dart strings: quotes and dollars escaped
    expect(text, contains(r"'greeting': 'It\'s \${name}\'s day {date}',"));

    // The placeholders with their metadata
    expect(text, contains("'hours': PlaceholderInfo(type: 'int', format: 'compact'"));
    expect(text, contains("'date': PlaceholderInfo(type: 'DateTime', format: 'yMd'"));

    // A language added in Soluling Cloud uses the template's compiled translations
    expect(text, contains("SolulingOta.localeOf('en')"));
    expect(text, contains('static LocalizationsDelegate<AppLocalizations> get delegate'));
  });
}
