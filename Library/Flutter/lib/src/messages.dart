// The downloaded messages of one language, formatted for the generated localizations class

import 'dart:convert';

import 'icu.dart';

/// What the generator knows of the application's template ARB file (app_en.arb): the original text
/// and the placeholders of each message, and whether the ARB files use escaping. The generated
/// localizations class gives it to SolulingOta.
class OtaTemplate {
  const OtaTemplate({
    required this.originals,
    this.placeholders = const {},
    this.useEscaping = false,
  });

  /// The original text of each message in this version of the application
  final Map<String, String> originals;

  /// The placeholders of each message: id -> placeholder name -> its metadata
  final Map<String, Map<String, PlaceholderInfo>> placeholders;

  /// use-escaping of l10n.yaml
  final bool useEscaping;
}

/// The messages of an ARB file: the values whose key doesn't start with @
Map<String, String> parseArb(String data) {
  var json = jsonDecode(data);
  var result = <String, String>{};

  if (json is Map) {
    json.forEach((key, value) {
      if ((key is String) && !key.startsWith('@') && (value is String))
        result[key] = value;
    });
  }

  return result;
}

/// The downloaded messages of a language. A message is used only when it parses, has the
/// placeholders of the original (a translation can't use a value the application doesn't give it),
/// and - when Soluling Cloud has published the original it was translated from - its original text is
/// the same as in this version of the application. Otherwise the compiled translation is used.
class OtaMessages {
  OtaMessages({
    required this.locale,
    required Map<String, String> messages,
    required this.template,
    Map<String, String>? publishedOriginals,
  })  : _messages = messages,
        _publishedOriginals = publishedOriginals;

  /// The locale that the messages are formatted for, such as fi or pt_BR
  final String locale;
  final OtaTemplate template;
  final Map<String, String> _messages;
  final Map<String, String>? _publishedOriginals;

  // The parsed messages: null for one that is not used
  final Map<String, List<IcuNode>?> _parsed = {};

  /// The number of downloaded messages
  int get length => _messages.length;

  List<IcuNode>? _get(String id) {
    if (_parsed.containsKey(id))
      return _parsed[id];

    return _parsed[id] = _parse(id);
  }

  List<IcuNode>? _parse(String id) {
    var text = _messages[id];
    var original = template.originals[id];

    if ((text == null) || (original == null))
      return null;

    // A translation of another version's text: the developers changed the text but kept the id
    var publishedOriginals = _publishedOriginals;

    if ((publishedOriginals != null) && (publishedOriginals[id] != original))
      return null;

    try {
      var nodes = parseIcu(text, useEscaping: template.useEscaping);
      var originalNames = icuArgumentNames(parseIcu(original, useEscaping: template.useEscaping));

      // The placeholders must be the original's: an unknown one has no value
      if (!originalNames.containsAll(icuArgumentNames(nodes)))
        return null;

      return nodes;
    } on IcuFormatException {
      return null;
    }
  }

  /// The downloaded text of a message without placeholders, or null to use the compiled one
  String? text(String id) => format(id, const {});

  /// The downloaded text of a message with the values of its placeholders, or null to use the
  /// compiled one
  String? format(String id, Map<String, Object?> arguments) {
    var nodes = _get(id);

    if (nodes == null)
      return null;

    return formatIcu(nodes, arguments, locale, placeholders: template.placeholders[id] ?? const {});
  }
}
