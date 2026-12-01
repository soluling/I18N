// The ICU messages of ARB files, formatted at run time: placeholders, plural, and select, as
// flutter gen-l10n compiles them. A downloaded translation can't be compiled into the application,
// so it is parsed and formatted here, with the same rules: the plural categories of the language from
// the intl package, and the number and date formats of the placeholders' metadata.

import 'package:intl/intl.dart';

/// A part of a parsed message
sealed class IcuNode {}

/// Literal text
class IcuText extends IcuNode {
  IcuText(this.text);

  final String text;
}

/// A simple placeholder: {name}
class IcuArgument extends IcuNode {
  IcuArgument(this.name);

  final String name;
}

/// The # of a plural case: the count
class IcuPound extends IcuNode {}

/// {name, plural, =0{...} one{...} other{...}} or {name, select, a{...} other{...}}
class IcuChoice extends IcuNode {
  IcuChoice(this.name, this.kind, this.cases);

  final String name;
  final String kind; // plural or select
  final Map<String, List<IcuNode>> cases;
}

/// The message can't be parsed
class IcuFormatException implements Exception {
  IcuFormatException(this.message);

  final String message;

  @override
  String toString() => 'IcuFormatException: $message';
}

/// The metadata of a placeholder in the template ARB file: "hours": {"type": "int", "format": "compact"}
class PlaceholderInfo {
  const PlaceholderInfo({this.type, this.format, this.isCustomDateFormat = false, this.optionalParameters = const {}});

  final String? type;
  final String? format;
  final bool isCustomDateFormat;
  final Map<String, Object?> optionalParameters;

  /// The placeholders of a message from its ARB metadata ("@id": {"placeholders": {...}})
  static Map<String, PlaceholderInfo> fromMetadata(Object? metadata) {
    var result = <String, PlaceholderInfo>{};

    if (metadata is! Map || metadata['placeholders'] is! Map)
      return result;

    (metadata['placeholders'] as Map).forEach((name, value) {
      var map = (value is Map) ? value : const {};
      var optional = map['optionalParameters'];

      result['$name'] = PlaceholderInfo(
        type: map['type'] as String?,
        format: map['format'] as String?,
        isCustomDateFormat: (map['isCustomDateFormat'] == true) || (map['isCustomDateFormat'] == 'true'),
        optionalParameters: (optional is Map) ? optional.map((k, v) => MapEntry('$k', v)) : const {},
      );
    });

    return result;
  }
}

class _Parser {
  _Parser(this.text, this.useEscaping);

  final String text;
  final bool useEscaping;
  int position = 0;

  bool get atEnd => position >= text.length;

  String get current => text[position];

  IcuFormatException error(String message) => IcuFormatException('$message at $position in "$text"');

  // Nodes until the end of the text or the } that closes a case
  List<IcuNode> parseNodes({required bool inCase, required bool inPlural}) {
    var nodes = <IcuNode>[];
    var buffer = StringBuffer();

    void flush() {
      if (buffer.isNotEmpty) {
        nodes.add(IcuText(buffer.toString()));
        buffer.clear();
      }
    }

    while (!atEnd) {
      var c = current;

      if (useEscaping && (c == "'")) {
        // '' is a quote; 'text' is literal text, braces included
        if ((position + 1 < text.length) && (text[position + 1] == "'")) {
          buffer.write("'");
          position += 2;
          continue;
        }

        var end = text.indexOf("'", position + 1);

        if (end < 0)
          throw error('Unclosed quote');

        buffer.write(text.substring(position + 1, end));
        position = end + 1;
      } else if (c == '{') {
        flush();
        nodes.add(parseArgument());
      } else if (c == '}') {
        if (!inCase)
          throw error('Unexpected }');

        break;
      } else if ((c == '#') && inPlural) {
        flush();
        nodes.add(IcuPound());
        position++;
      } else {
        buffer.write(c);
        position++;
      }
    }

    flush();
    return nodes;
  }

  void skipSpaces() {
    while (!atEnd && current.trim().isEmpty)
      position++;
  }

  String readName() {
    var start = position;

    while (!atEnd && !',{} \t\r\n'.contains(current))
      position++;

    return text.substring(start, position);
  }

  // {name}, {name, plural, ...}, or {name, select, ...}
  IcuNode parseArgument() {
    position++; // {
    skipSpaces();

    var name = readName();

    if (name.isEmpty)
      throw error('Placeholder without a name');

    skipSpaces();

    if (atEnd)
      throw error('Unclosed placeholder');

    if (current == '}') {
      position++;
      return IcuArgument(name);
    }

    if (current != ',')
      throw error('Expected , or }');

    position++;
    skipSpaces();

    var kind = readName();

    if ((kind != 'plural') && (kind != 'select'))
      throw error('Unknown placeholder kind "$kind"');

    skipSpaces();

    if (atEnd || (current != ','))
      throw error('Expected , after $kind');

    position++;

    var cases = <String, List<IcuNode>>{};

    while (true) {
      skipSpaces();

      if (atEnd)
        throw error('Unclosed $kind');

      if (current == '}') {
        position++;
        break;
      }

      var key = readName();

      if (key.isEmpty)
        throw error('Case without a key');

      skipSpaces();

      if (atEnd || (current != '{'))
        throw error('Expected { after $key');

      position++;
      cases[key] = parseNodes(inCase: true, inPlural: kind == 'plural');

      if (atEnd)
        throw error('Unclosed case $key');

      position++; // }
    }

    if (!cases.containsKey('other'))
      throw error('$kind without other');

    return IcuChoice(name, kind, cases);
  }
}

/// Parses an ICU message of an ARB file. With useEscaping (use-escaping of l10n.yaml), text in single
/// quotes is literal, and '' is a quote. Throws IcuFormatException.
List<IcuNode> parseIcu(String text, {bool useEscaping = false}) {
  var parser = _Parser(text, useEscaping);
  return parser.parseNodes(inCase: false, inPlural: false);
}

/// The names of the placeholders that a message uses
Set<String> icuArgumentNames(List<IcuNode> nodes) {
  var names = <String>{};

  void visit(List<IcuNode> nodes) {
    for (var node in nodes) {
      if (node is IcuArgument) {
        names.add(node.name);
      } else if (node is IcuChoice) {
        names.add(node.name);
        node.cases.values.forEach(visit);
      }
    }
  }

  visit(nodes);
  return names;
}

// A number placeholder formatted as gen-l10n does: with its format, or as it is
String _formatNumber(num value, PlaceholderInfo? info, String locale) {
  var format = info?.format;

  if (format == null)
    return '$value';

  var o = info!.optionalParameters;
  int? digits = o['decimalDigits'] as int?;
  String? name = o['name'] as String?;
  String? symbol = o['symbol'] as String?;
  String? pattern = o['customPattern'] as String?;

  NumberFormat? formatter = switch (format) {
    'compact' => NumberFormat.compact(locale: locale),
    'compactCurrency' => NumberFormat.compactCurrency(locale: locale, name: name, symbol: symbol, decimalDigits: digits),
    'compactSimpleCurrency' => NumberFormat.compactSimpleCurrency(locale: locale, name: name, decimalDigits: digits),
    'compactLong' => NumberFormat.compactLong(locale: locale),
    'currency' => NumberFormat.currency(locale: locale, name: name, symbol: symbol, decimalDigits: digits, customPattern: pattern),
    'decimalPattern' => NumberFormat.decimalPattern(locale),
    'decimalPatternDigits' => NumberFormat.decimalPatternDigits(locale: locale, decimalDigits: digits),
    'decimalPercentPattern' => NumberFormat.decimalPercentPattern(locale: locale, decimalDigits: digits),
    'percentPattern' => NumberFormat.percentPattern(locale),
    'scientificPattern' => NumberFormat.scientificPattern(locale),
    'simpleCurrency' => NumberFormat.simpleCurrency(locale: locale, name: name, decimalDigits: digits),
    _ => null,
  };

  return formatter?.format(value) ?? '$value';
}

// A date placeholder formatted as gen-l10n does: a skeleton such as yMd, or a custom pattern
String _formatDate(DateTime value, PlaceholderInfo? info, String locale) {
  var format = info?.format;

  if (format == null)
    return value.toString();

  if (info!.isCustomDateFormat)
    return DateFormat(format, locale).format(value);

  // Several skeletons joined with +, such as yMd+Hm
  var formatter = DateFormat(null, locale);

  for (var skeleton in format.split('+'))
    formatter = formatter.addPattern(skeleton, ' ');

  return formatter.format(value);
}

String _formatValue(Object? value, PlaceholderInfo? info, String locale) {
  if (value is num)
    return _formatNumber(value, info, locale);

  if (value is DateTime)
    return _formatDate(value, info, locale);

  return '$value';
}

/// Formats a parsed message with the values of its placeholders. plural picks =N, then the CLDR
/// category of the count in the locale (zero, one, two, few, many), then other.
String formatIcu(
  List<IcuNode> nodes,
  Map<String, Object?> arguments,
  String locale, {
  Map<String, PlaceholderInfo> placeholders = const {},
}) {
  var buffer = StringBuffer();

  void write(List<IcuNode> nodes, String? pound) {
    for (var node in nodes) {
      switch (node) {
        case IcuText():
          buffer.write(node.text);

        case IcuArgument():
          buffer.write(_formatValue(arguments[node.name], placeholders[node.name], locale));

        case IcuPound():
          buffer.write(pound ?? '#');

        case IcuChoice():
          var value = arguments[node.name];

          if (node.kind == 'plural') {
            var count = (value is num) ? value : num.tryParse('$value') ?? 0;
            var exact = node.cases['=${count is int ? count : count.toString()}'] ??
                ((count == count.roundToDouble()) ? node.cases['=${count.toInt()}'] : null);

            var key = exact != null ? null : Intl.pluralLogic<String>(
              count,
              locale: locale,
              zero: node.cases.containsKey('zero') ? 'zero' : null,
              one: node.cases.containsKey('one') ? 'one' : null,
              two: node.cases.containsKey('two') ? 'two' : null,
              few: node.cases.containsKey('few') ? 'few' : null,
              many: node.cases.containsKey('many') ? 'many' : null,
              other: 'other',
            );

            write(exact ?? node.cases[key] ?? node.cases['other']!, _formatNumber(count, placeholders[node.name], locale));
          } else {
            write(node.cases['$value'] ?? node.cases['other']!, pound);
          }
      }
    }
  }

  write(nodes, null);
  return buffer.toString();
}
