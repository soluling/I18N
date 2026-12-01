// The sample with a stand-in for Soluling Cloud: the generated OtaLocalizations over the compiled
// AppLocalizations

import 'dart:convert';
import 'dart:io';

import 'package:driving_ota/main.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:http/http.dart' as http;
import 'package:http/testing.dart';
import 'package:material_ui/material_ui.dart';
import 'package:soluling_ota/soluling_ota.dart';

const guid = '11111111-2222-3333-4444-555555555555';
const cdn = 'https://cdn.test/artifacts';

void main() {
  late Map<String, String> routes;
  late Directory dir;

  setUp(() async {
    routes = {};
    dir = await Directory.systemTemp.createTemp('driving_ota_test');
    SolulingOta.reset();
  });

  tearDown(() async => dir.delete(recursive: true));

  // Publishes ARB files on the stand-in CDN
  void publish(Map<String, (String, Map<String, String>)> files) {
    routes['$cdn/$guid/manifest.json'] = jsonEncode([
      for (var e in files.entries)
        {'fileName': 'lib/l10n/app_${e.key}.arb', 'language': e.key, 'hash': e.value.$1, 'url': '$cdn/12/${e.value.$1}/app_${e.key}.arb'},
    ]);

    for (var e in files.entries)
      routes['$cdn/12/${e.value.$1}/app_${e.key}.arb'] = jsonEncode(e.value.$2);
  }

  Future<void> start(WidgetTester tester, String projectGuid, Locale locale) async {
    tester.platformDispatcher.localesTestValue = [locale];
    addTearDown(tester.platformDispatcher.clearLocalesTestValue);

    var client = MockClient((request) async {
      var body = routes[request.url.toString()];
      return (body == null) ? http.Response('', 404) : http.Response.bytes(utf8.encode(body), 200);
    });

    await tester.runAsync(() => SolulingOta.init(projectGuid, options: OtaOptions(cdnUrl: cdn, cacheDir: dir.path, httpClient: client)));
    await tester.pumpWidget(const DrivingApp());
    await tester.pumpAndSettle();
  }

  testWidgets('without a project GUID: the compiled translations', (tester) async {
    await start(tester, '', const Locale('fi'));

    expect(find.text('Ajoaika'), findsOneWidget);
    expect(find.text('Laske'), findsOneWidget);
  });

  testWidgets('the published translations over the compiled ones, plurals too', (tester) async {
    publish({
      'fi': ('h1', {
        'drivingTime': 'Ajoaika (OTA)',
        'result': 'Ajo kestää {hours, plural, one{{hours} tunnin} other{{hours} tuntia}} ja {minutes, plural, one{{minutes} minuutin} other{{minutes} minuuttia}}',
      }),
    });

    await start(tester, guid, const Locale('fi'));

    expect(find.text('Ajoaika (OTA)'), findsOneWidget);
    expect(find.text('Laske'), findsOneWidget, reason: 'not published: the compiled translation');

    await tester.tap(find.text('Laske'));
    await tester.pumpAndSettle();

    // 220 km at 88 km/h: 2 h 30 min
    expect(find.text('Ajo kestää 2 tuntia ja 30 minuuttia'), findsOneWidget);
  });

  testWidgets('a language added only in Soluling Cloud', (tester) async {
    publish({'sv': ('h2', {'drivingTime': 'Körtid', 'calculate': 'Beräkna'})});

    await start(tester, guid, const Locale('sv'));

    expect(find.text('Körtid'), findsOneWidget);
    expect(find.text('Beräkna'), findsOneWidget);

    // Not translated yet: the original
    expect(find.text('Driving distance'), findsOneWidget);
  });

  testWidgets('update shows a fix at once', (tester) async {
    publish({'fi': ('h1', {'drivingTime': 'Ajoaika (OTA)'})});
    await start(tester, guid, const Locale('fi'));

    publish({'fi': ('h3', {'drivingTime': 'Ajoaika (korjattu)'})});

    await tester.runAsync(() => SolulingOta.instance.update());
    await tester.pumpAndSettle();

    expect(find.text('Ajoaika (korjattu)'), findsOneWidget);

    // A second fix
    publish({'fi': ('h4', {'drivingTime': 'Ajoaika (korjattu 2)'})});

    await tester.runAsync(() => SolulingOta.instance.update());
    await tester.pumpAndSettle();

    expect(find.text('Ajoaika (korjattu 2)'), findsOneWidget);
  });
}
