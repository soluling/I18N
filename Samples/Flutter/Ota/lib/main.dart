// The Driving sample with over-the-air translation updates from Soluling Cloud. The translations
// published in Soluling Cloud are used in place of the compiled ones, so a translation fix or a new
// language reaches the users without a new release.
//
// Run it with the GUID of your Soluling Cloud project:
//
//   flutter run --dart-define=SOLULING_PROJECT_GUID=<project GUID>
//
// Without it, the compiled translations are used.

import 'package:material_ui/material_ui.dart';
import 'package:soluling_ota/soluling_ota.dart';

import 'l10n/app_localizations.dart';
import 'l10n/ota_localizations.dart';

const projectGuid = String.fromEnvironment('SOLULING_PROJECT_GUID');

Future<void> main() async {
  WidgetsFlutterBinding.ensureInitialized();

  // The translations downloaded before, at once. Newer ones are checked for in the background and
  // used on the next start. The sample checks on every start: leave checkInterval out in your
  // application, and it checks once a day.
  await SolulingOta.init(projectGuid, options: const OtaOptions(checkInterval: Duration.zero));

  runApp(const DrivingApp());
}

class DrivingApp extends StatefulWidget {
  const DrivingApp({super.key});

  @override
  State<DrivingApp> createState() => _DrivingAppState();
}

class _DrivingAppState extends State<DrivingApp> {
  // The language chosen in the list. Null: the device's language
  Locale? _locale;

  @override
  Widget build(BuildContext context) {
    // Rebuilt when SolulingOta.update uses newer translations, so the localizations are reloaded
    return ListenableBuilder(
      listenable: SolulingOta.instance,
      builder: (context, _) => MaterialApp(
        locale: _locale,
        onGenerateTitle: (context) => AppLocalizations.of(context)!.appTitle,

        // The over-the-air translations over the compiled ones, in place of AppLocalizations.delegate,
        // and the translations of Flutter's own widgets. Also the languages added in Soluling Cloud.
        localizationsDelegates: [
          OtaLocalizations.delegate,
          ...GlobalMaterialLocalizations.delegates,
        ],
        supportedLocales: OtaLocalizations.supportedLocales,

        home: DrivingPage(onLocaleChanged: (locale) => setState(() => _locale = locale)),
      ),
    );
  }
}

class DrivingPage extends StatefulWidget {
  const DrivingPage({super.key, required this.onLocaleChanged});

  final ValueChanged<Locale> onLocaleChanged;

  @override
  State<DrivingPage> createState() => _DrivingPageState();
}

class _DrivingPageState extends State<DrivingPage> {
  final _distance = TextEditingController(text: '220');
  final _speed = TextEditingController(text: '88');
  int? _minutes;
  bool _checked = false;

  void _calculate() {
    var distance = double.tryParse(_distance.text) ?? 0;
    var speed = double.tryParse(_speed.text) ?? 0;

    setState(() => _minutes = (speed > 0) ? (60 * distance / speed).round() : null);
  }

  Future<void> _checkTranslations() async {
    await SolulingOta.instance.update();
    setState(() => _checked = true);
  }

  // The name of a language in that language, such as suomi for fi
  static String _languageName(Locale locale) {
    const names = {'en': 'English', 'fi': 'suomi', 'de': 'Deutsch', 'ja': '日本語', 'sv': 'svenska'};
    return names[locale.languageCode] ?? locale.toLanguageTag();
  }

  @override
  Widget build(BuildContext context) {
    var l10n = AppLocalizations.of(context)!;
    var locale = Localizations.localeOf(context);
    var minutes = _minutes;

    String? result;

    if (minutes != null)
      result = (minutes >= 60) ? l10n.result(minutes ~/ 60, minutes % 60) : l10n.resultMinutes(minutes);

    var locales = OtaLocalizations.supportedLocales;
    var current = locales.firstWhere((l) => l.languageCode == locale.languageCode, orElse: () => locales.first);

    return Scaffold(
      appBar: AppBar(title: Text(l10n.drivingTime)),
      body: ListView(
        padding: const EdgeInsets.all(16),
        children: [
          TextField(
            controller: _distance,
            keyboardType: TextInputType.number,
            decoration: InputDecoration(labelText: l10n.distance, helperText: l10n.distanceHint),
          ),
          TextField(
            controller: _speed,
            keyboardType: TextInputType.number,
            decoration: InputDecoration(labelText: l10n.speed, helperText: l10n.speedHint),
          ),
          const SizedBox(height: 16),
          FilledButton(onPressed: _calculate, child: Text(l10n.calculate)),
          if (result != null) Padding(padding: const EdgeInsets.only(top: 16), child: Text(result, key: const Key('result'))),
          const SizedBox(height: 32),
          Row(
            children: [
              Text(l10n.language),
              const SizedBox(width: 16),
              DropdownButton<Locale>(
                value: current,
                items: [for (var l in locales) DropdownMenuItem(value: l, child: Text(_languageName(l)))],
                onChanged: (value) {
                  if (value != null)
                    widget.onLocaleChanged(value);
                },
              ),
            ],
          ),
          const SizedBox(height: 16),
          OutlinedButton(onPressed: _checkTranslations, child: Text(l10n.checkTranslations)),
          if (_checked) Text(l10n.translationsChecked),
        ],
      ),
    );
  }
}
