// Generates ota_localizations.dart: a subclass of the localizations class that flutter gen-l10n
// generated, whose getters and methods return the translation downloaded from Soluling Cloud and
// the compiled one otherwise. The signatures are read from the generated class, so the overrides
// are exactly those of the version of Flutter that generated it.

import 'dart:convert';

import 'package:yaml/yaml.dart';

import 'icu.dart';

/// The settings of l10n.yaml that the generator needs, with gen-l10n's defaults
class L10nSettings {
  L10nSettings({
    this.arbDir = 'lib/l10n',
    this.templateArbFile = 'app_en.arb',
    this.outputLocalizationFile = 'app_localizations.dart',
    this.outputClass = 'AppLocalizations',
    String? outputDir,
    this.syntheticPackage = false,
    this.useEscaping = false,
  }) : outputDir = outputDir ?? arbDir;

  final String arbDir;
  final String templateArbFile;
  final String outputLocalizationFile;
  final String outputClass;
  final String outputDir;
  final bool syntheticPackage;
  final bool useEscaping;

  /// The settings of l10n.yaml's text, or the defaults when there is none
  factory L10nSettings.parse(String? yamlText) {
    var yaml = (yamlText != null) ? loadYaml(yamlText) : null;
    var map = (yaml is Map) ? yaml : const {};

    String? text(String key) => (map[key] != null) ? '${map[key]}' : null;
    bool flag(String key) => (map[key] == true) || (map[key] == 'true');

    var arbDir = text('arb-dir') ?? 'lib/l10n';

    return L10nSettings(
      arbDir: arbDir,
      templateArbFile: text('template-arb-file') ?? 'app_en.arb',
      outputLocalizationFile: text('output-localization-file') ?? 'app_localizations.dart',
      outputClass: text('output-class') ?? 'AppLocalizations',
      outputDir: text('output-dir'),
      syntheticPackage: flag('synthetic-package'),
      useEscaping: flag('use-escaping'),
    );
  }

  /// The locale of the template file: en of app_en.arb, or its @@locale
  String templateLocale(Map<String, Object?> arb) {
    var locale = arb['@@locale'];

    if (locale is String)
      return locale;

    var name = templateArbFile.replaceAll(RegExp(r'\.arb$'), '');
    var match = RegExp(r'_([a-zA-Z]{2,3}(?:_[a-zA-Z0-9]+)*)$').firstMatch(name);

    return match?.group(1) ?? 'en';
  }
}

/// A getter or method of the generated localizations class
class LocalizationMember {
  LocalizationMember(this.name, this.parameters);

  final String name;

  /// The parameter list as the generated class has it, such as "int hours, String name"; null for
  /// a getter
  final String? parameters;

  /// The names of the parameters, in order
  List<String> get parameterNames {
    var list = parameters;

    if (list == null || list.trim().isEmpty)
      return const [];

    return [
      for (var part in list.split(','))
        if (RegExp(r'(\w+)\s*$').firstMatch(part.replaceAll(RegExp(r'[{}\[\]]'), '').trim()) case var m?) m.group(1)!,
    ];
  }
}

/// The getters and methods of the abstract class that gen-l10n generated
List<LocalizationMember> readMembers(String dartSource, String className) {
  var start = RegExp('abstract class $className\\b[^{]*\\{').firstMatch(dartSource);

  if (start == null)
    throw FormatException('The class $className was not found in the generated localizations file.');

  // The class ends with a } at the start of a line
  var end = dartSource.indexOf('\n}', start.end);
  var body = dartSource.substring(start.end, (end < 0) ? dartSource.length : end);
  var members = <LocalizationMember>[];

  for (var match in RegExp(r'^\s+String\s+get\s+(\w+)\s*;', multiLine: true).allMatches(body))
    members.add(LocalizationMember(match.group(1)!, null));

  for (var match in RegExp(r'^\s+String\s+(\w+)\s*\(([^)]*)\)\s*;', multiLine: true).allMatches(body))
    members.add(LocalizationMember(match.group(1)!, match.group(2)!.replaceAll(RegExp(r'\s+'), ' ').trim()));

  return members;
}

/// A Dart string literal of a text
String dartString(String value) {
  var escaped = value
      .replaceAll(r'\', r'\\')
      .replaceAll("'", r"\'")
      .replaceAll(r'$', r'\$')
      .replaceAll('\n', r'\n')
      .replaceAll('\r', r'\r')
      .replaceAll('\t', r'\t');

  return "'$escaped'";
}

String _dartValue(Object? value) {
  if (value == null)
    return 'null';

  if (value is String)
    return dartString(value);

  if (value is bool || value is num)
    return '$value';

  return dartString(jsonEncode(value));
}

/// The text of ota_localizations.dart
String generateOtaLocalizations({
  required L10nSettings settings,
  required String templateArb,
  required String generatedSource,
  required String baseImport,
}) {
  var arb = (jsonDecode(templateArb) as Map).cast<String, Object?>();
  var className = settings.outputClass;
  var otaClass = 'Ota$className';
  var members = readMembers(generatedSource, className);
  var templateLocale = settings.templateLocale(arb);

  var out = StringBuffer()
    ..writeln('// Generated by soluling_ota from ${settings.arbDir}/${settings.templateArbFile}. Do not edit: run')
    ..writeln('// "dart run soluling_ota:generate" again after flutter gen-l10n, when the ARB files change.')
    ..writeln('//')
    ..writeln('// ignore_for_file: type=lint')
    ..writeln()
    ..writeln("import 'package:flutter/widgets.dart';")
    ..writeln("import 'package:soluling_ota/soluling_ota.dart';")
    ..writeln()
    ..writeln("import '$baseImport';")
    ..writeln()
    ..writeln('/// $className with the translations downloaded from Soluling Cloud, and the compiled ones')
    ..writeln('/// for the messages that have none')
    ..writeln('class $otaClass extends $className {')
    ..writeln('  $otaClass(String locale, this._base, this._ota) : super(locale);')
    ..writeln()
    ..writeln('  final $className _base;')
    ..writeln('  final OtaMessages? _ota;');

  for (var member in members) {
    var id = dartString(member.name);

    out.writeln();
    out.writeln('  @override');

    if (member.parameters == null) {
      out.writeln('  String get ${member.name} => _ota?.text($id) ?? _base.${member.name};');
    } else {
      var names = member.parameterNames;
      var arguments = names.map((n) => '${dartString(n)}: $n').join(', ');
      var call = names.join(', ');

      out.writeln('  String ${member.name}(${member.parameters}) =>');
      out.writeln('      _ota?.format($id, {$arguments}) ?? _base.${member.name}($call);');
    }
  }

  out.writeln('}');

  // The template: the original texts and the placeholders
  out
    ..writeln()
    ..writeln('/// The localizations of the application with the over-the-air translations of Soluling Cloud')
    ..writeln('class OtaLocalizations {')
    ..writeln('  OtaLocalizations._();')
    ..writeln()
    ..writeln('  /// The original texts and the placeholders of ${settings.templateArbFile}')
    ..writeln('  static const template = OtaTemplate(')
    ..writeln('    useEscaping: ${settings.useEscaping},')
    ..writeln('    originals: {');

  arb.forEach((key, value) {
    if (!key.startsWith('@') && value is String)
      out.writeln('      ${dartString(key)}: ${dartString(value)},');
  });

  out
    ..writeln('    },')
    ..writeln('    placeholders: {');

  arb.forEach((key, value) {
    if (key.startsWith('@') && !key.startsWith('@@')) {
      var placeholders = PlaceholderInfo.fromMetadata(value);
      var metadata = (value is Map) ? value['placeholders'] : null;

      if (placeholders.isEmpty || metadata is! Map)
        return;

      out.writeln('      ${dartString(key.substring(1))}: {');

      placeholders.forEach((name, info) {
        var parameters = info.optionalParameters.entries.map((e) => '${dartString(e.key)}: ${_dartValue(e.value)}').join(', ');

        out.writeln('        ${dartString(name)}: PlaceholderInfo(type: ${_dartValue(info.type)}, format: ${_dartValue(info.format)}, '
            'isCustomDateFormat: ${info.isCustomDateFormat}, optionalParameters: {$parameters}),');
      });

      out.writeln('      },');
    }
  });

  out
    ..writeln('    },')
    ..writeln('  );')
    ..writeln()
    ..writeln('  /// The delegate of $className with the over-the-air translations, in place of $className.delegate.')
    ..writeln('  /// Read it when the app is built: it changes when SolulingOta.update uses newer translations.')
    ..writeln('  static LocalizationsDelegate<$className> get delegate => _OtaDelegate(SolulingOta.instanceOrNull?.version ?? 0);')
    ..writeln()
    ..writeln('  /// The delegates for MaterialApp, in place of $className.localizationsDelegates: [delegate] and')
    ..writeln("  /// the other delegates of $className, such as those of Flutter's own widgets")
    ..writeln('  static List<LocalizationsDelegate<dynamic>> get localizationsDelegates => [')
    ..writeln('        delegate,')
    ..writeln('        ...$className.localizationsDelegates.where((delegate) => delegate.type != $className),')
    ..writeln('      ];')
    ..writeln()
    ..writeln("  /// The application's locales and the languages published in Soluling Cloud, in place of")
    ..writeln('  /// $className.supportedLocales')
    ..writeln('  static List<Locale> get supportedLocales =>')
    ..writeln('      SolulingOta.instanceOrNull?.supportedLocales($className.supportedLocales) ?? $className.supportedLocales;')
    ..writeln('}')
    ..writeln()
    ..writeln('class _OtaDelegate extends LocalizationsDelegate<$className> {')
    ..writeln('  const _OtaDelegate(this.version);')
    ..writeln()
    ..writeln('  final int version;')
    ..writeln()
    ..writeln('  @override')
    ..writeln('  bool isSupported(Locale locale) =>')
    ..writeln('      $className.delegate.isSupported(locale) || (SolulingOta.instanceOrNull?.hasLocale(locale) ?? false);')
    ..writeln()
    ..writeln('  @override')
    ..writeln('  Future<$className> load(Locale locale) async {')
    ..writeln('    // A language added only in Soluling Cloud has no compiled translations: the original ones')
    ..writeln('    // are used for the messages it has no translation for')
    ..writeln('    var compiled = $className.delegate.isSupported(locale) ? locale : SolulingOta.localeOf(${dartString(templateLocale)});')
    ..writeln('    var base = await $className.delegate.load(compiled);')
    ..writeln('    var ota = SolulingOta.instanceOrNull?.messagesFor(locale, OtaLocalizations.template);')
    ..writeln()
    ..writeln('    return $otaClass(locale.toString(), base, ota);')
    ..writeln('  }')
    ..writeln()
    ..writeln('  @override')
    ..writeln('  bool shouldReload(_OtaDelegate old) => old.version != version;')
    ..writeln('}');

  return out.toString();
}
