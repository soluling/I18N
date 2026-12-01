import 'package:flutter_test/flutter_test.dart';
import 'package:intl/date_symbol_data_local.dart';
import 'package:soluling_ota/soluling_ota.dart';

String format(String message, Map<String, Object?> arguments, {String locale = 'en', Map<String, PlaceholderInfo> placeholders = const {}, bool useEscaping = false}) =>
    formatIcu(parseIcu(message, useEscaping: useEscaping), arguments, locale, placeholders: placeholders);

void main() {
  setUpAll(() async => initializeDateFormatting());

  test('text and placeholders', () {
    expect(format('Ajoaika', {}), 'Ajoaika');
    expect(format('Hei {name}!', {'name': 'Jaakko'}), 'Hei Jaakko!');
    expect(format('{a} ja {b}', {'a': 1, 'b': 2}), '1 ja 2');
  });

  test('plural: the categories of the language, =N, and #', () {
    const message = '{count, plural, =0{ei tunteja} one{# tunti} other{# tuntia}}';

    expect(format(message, {'count': 0}, locale: 'fi'), 'ei tunteja');
    expect(format(message, {'count': 1}, locale: 'fi'), '1 tunti');
    expect(format(message, {'count': 5}, locale: 'fi'), '5 tuntia');

    // Polish: one, few, many
    const polish = '{count, plural, one{# godzina} few{# godziny} many{# godzin} other{# godziny}}';

    expect(format(polish, {'count': 1}, locale: 'pl'), '1 godzina');
    expect(format(polish, {'count': 3}, locale: 'pl'), '3 godziny');
    expect(format(polish, {'count': 5}, locale: 'pl'), '5 godzin');
    expect(format(polish, {'count': 22}, locale: 'pl'), '22 godziny');
  });

  test('plural text around, and a placeholder inside a case', () {
    const message = 'Ajo kestää {hours, plural, one{# tunnin} other{# tuntia}}, {name}';

    expect(format(message, {'hours': 2, 'name': 'Matti'}, locale: 'fi'), 'Ajo kestää 2 tuntia, Matti');
  });

  test('select, and plural inside select', () {
    const message = '{gender, select, male{Hän ajoi {n, plural, one{# km} other{# km}}} other{Ajettu}}';

    expect(format(message, {'gender': 'male', 'n': 3}, locale: 'fi'), 'Hän ajoi 3 km');
    expect(format(message, {'gender': 'x', 'n': 3}, locale: 'fi'), 'Ajettu');
  });

  test('escaping', () {
    expect(format("It's {name}", {'name': 'A'}), "It's A");
    expect(format("'{name}' is literal, it''s {name}", {'name': 'A'}, useEscaping: true), "{name} is literal, it's A");
  });

  test('number and date formats of the placeholders', () {
    var placeholders = {
      'n': const PlaceholderInfo(type: 'int', format: 'decimalPattern'),
      'd': const PlaceholderInfo(type: 'DateTime', format: 'yMd'),
      'c': const PlaceholderInfo(type: 'DateTime', format: 'd.M.y', isCustomDateFormat: true),
    };

    expect(format('{n}', {'n': 1234567}, locale: 'fi', placeholders: placeholders), '1 234 567');
    expect(format('{d}', {'d': DateTime(2026, 11, 30)}, locale: 'en_US', placeholders: placeholders), '11/30/2026');
    expect(format('{c}', {'c': DateTime(2026, 11, 30)}, locale: 'fi', placeholders: placeholders), '30.11.2026');

    // The count of a plural with a format
    expect(format('{n, plural, other{# km}}', {'n': 1500}, locale: 'en', placeholders: placeholders), '1,500 km');
  });

  test('invalid messages', () {
    expect(() => parseIcu('{name'), throwsA(isA<IcuFormatException>()));
    expect(() => parseIcu('{n, plural, one{x}}'), throwsA(isA<IcuFormatException>()));
    expect(() => parseIcu('{n, choice, other{x}}'), throwsA(isA<IcuFormatException>()));
    expect(() => parseIcu('text }'), throwsA(isA<IcuFormatException>()));
  });

  group('OtaMessages', () {
    const template = OtaTemplate(originals: {
      'title': 'Driving Time',
      'save': 'Save',
      'hours': '{count, plural, one{{count} hour} other{{count} hours}}',
    });

    test('the downloaded translations, and null for the compiled ones', () {
      var messages = OtaMessages(locale: 'fi', template: template, messages: {
        'title': 'Ajoaika',
        'hours': '{count, plural, one{{count} tunti} other{{count} tuntia}}',
        'unknown': 'Ei sovelluksessa',
      });

      expect(messages.text('title'), 'Ajoaika');
      expect(messages.format('hours', {'count': 3}), '3 tuntia');
      expect(messages.text('save'), isNull, reason: 'not downloaded');
      expect(messages.text('unknown'), isNull, reason: 'not in this version of the application');
    });

    test('a translation with an unknown placeholder, or one that does not parse, is not used', () {
      var messages = OtaMessages(locale: 'fi', template: template, messages: {
        'title': 'Ajoaika {driver}',
        'hours': '{count, plural, one{tunti}',
      });

      expect(messages.text('title'), isNull);
      expect(messages.format('hours', {'count': 1}), isNull);
    });

    test('a translation of a text changed in a later version is not used', () {
      var messages = OtaMessages(
        locale: 'fi',
        template: template,
        messages: {'title': 'Ajoaika', 'save': 'Tallenna ja sulje'},
        publishedOriginals: {'title': 'Driving Time', 'save': 'Save and close'},
      );

      expect(messages.text('title'), 'Ajoaika');
      expect(messages.text('save'), isNull);
    });
  });
}
