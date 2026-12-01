// dart run soluling_ota:generate [--output <file>]
//
// Run it in the application's folder after flutter gen-l10n (or flutter pub get with generate: true).
// It reads l10n.yaml, the template ARB file, and the generated localizations class, and writes
// ota_localizations.dart next to the generated class.

import 'dart:io';

import 'package:soluling_ota/src/generator.dart';

void main(List<String> args) {
  String? output;

  for (var i = 0; i < args.length; i++) {
    if ((args[i] == '--output') && (i + 1 < args.length))
      output = args[++i];
    else if (args[i].startsWith('--output='))
      output = args[i].substring('--output='.length);
    else {
      stderr.writeln('Usage: dart run soluling_ota:generate [--output <file>]');
      exit(64);
    }
  }

  var yamlFile = File('l10n.yaml');
  var settings = L10nSettings.parse(yamlFile.existsSync() ? yamlFile.readAsStringSync() : null);

  var template = File('${settings.arbDir}/${settings.templateArbFile}');

  if (!template.existsSync()) {
    stderr.writeln('The template ARB file ${template.path} was not found. Run this in the folder of pubspec.yaml.');
    exit(1);
  }

  // The class that gen-l10n generated: in the output dir, or in the synthetic package of old versions
  var generatedPath = settings.syntheticPackage
      ? '.dart_tool/flutter_gen/gen_l10n/${settings.outputLocalizationFile}'
      : '${settings.outputDir}/${settings.outputLocalizationFile}';

  var generated = File(generatedPath);

  if (!generated.existsSync()) {
    stderr.writeln('The generated localizations file $generatedPath was not found. Run flutter gen-l10n first.');
    exit(1);
  }

  var outputPath = output ?? (settings.syntheticPackage ? 'lib/ota_localizations.dart' : '${settings.outputDir}/ota_localizations.dart');

  // The import of the generated class from the output file
  String baseImport;

  if (settings.syntheticPackage) {
    baseImport = 'package:flutter_gen/gen_l10n/${settings.outputLocalizationFile}';
  } else {
    var from = File(outputPath).absolute.parent.uri;
    var to = generated.absolute.uri;
    baseImport = _relative(from, to);
  }

  try {
    var text = generateOtaLocalizations(
      settings: settings,
      templateArb: template.readAsStringSync(),
      generatedSource: generated.readAsStringSync(),
      baseImport: baseImport,
    );

    File(outputPath).writeAsStringSync(text);
    stdout.writeln('Wrote $outputPath');
  } on FormatException catch (e) {
    stderr.writeln(e.message);
    exit(1);
  }
}

// A relative URI from a folder to a file, with /
String _relative(Uri fromDir, Uri to) {
  var from = fromDir.pathSegments.where((s) => s.isNotEmpty).toList();
  var target = to.pathSegments.where((s) => s.isNotEmpty).toList();
  var common = 0;

  while ((common < from.length) && (common < target.length - 1) && (from[common].toLowerCase() == target[common].toLowerCase()))
    common++;

  return [for (var i = common; i < from.length; i++) '..', ...target.sublist(common)].join('/');
}
