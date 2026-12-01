import 'dart:convert';
import 'dart:io';

import 'package:flutter/widgets.dart';
import 'package:flutter_test/flutter_test.dart';
import 'package:http/http.dart' as http;
import 'package:http/testing.dart';
import 'package:soluling_ota/soluling_ota.dart';

const guid = '11111111-2222-3333-4444-555555555555';
const cdn = 'https://cdn.test/artifacts';
const api = 'https://api.test/api';

const template = OtaTemplate(originals: {
  'title': 'Driving Time',
  'save': 'Save',
  'hours': '{count, plural, one{{count} hour} other{{count} hours}}',
});

/// A stand-in for Soluling's CDN: a table of URLs, and the requests made
class Server {
  final routes = <String, (int, String)>{};
  final requests = <String>[];

  void put(String url, Object body, [int status = 200]) =>
      routes[url] = (status, (body is String) ? body : jsonEncode(body));

  int count(String url) => requests.where((r) => r == url).length;

  late final client = MockClient((request) async {
    var url = request.url.toString();
    requests.add(url);

    var route = routes[url];
    return (route == null) ? http.Response('', 404) : http.Response.bytes(utf8.encode(route.$2), route.$1);
  });

  // Publishes ARB files: the manifest on the CDN, and each file at its URL
  void publish(Map<String, (String, Map<String, String>)> files) {
    put('$cdn/$guid/manifest.json', [
      for (var entry in files.entries)
        {'fileName': 'lib/l10n/app_${entry.key}.arb', 'language': entry.key, 'hash': entry.value.$1, 'url': '$cdn/12/${entry.value.$1}/app_${entry.key}.arb'},
    ]);

    for (var entry in files.entries)
      put('$cdn/12/${entry.value.$1}/app_${entry.key}.arb', entry.value.$2);
  }
}

void main() {
  late Server server;
  late Directory dir;

  setUp(() async {
    server = Server();
    dir = await Directory.systemTemp.createTemp('soluling_ota_test');
    SolulingOta.reset();
  });

  tearDown(() async => dir.delete(recursive: true));

  OtaOptions options({Duration checkInterval = const Duration(days: 1)}) =>
      OtaOptions(cdnUrl: cdn, apiUrl: api, cacheDir: dir.path, httpClient: server.client, checkInterval: checkInterval);

  String? title(SolulingOta ota, String locale) => ota.messagesFor(Locale(locale), template)?.text('title');

  test('the first start downloads the files and uses them', () async {
    server.publish({'fi': ('h1', {'title': 'Ajoaika'})});

    var ota = await SolulingOta.init(guid, options: options());

    expect(title(ota, 'fi'), 'Ajoaika');
    expect(ota.publishedLanguages, ['fi']);
    expect(File('${dir.path}/index.json').existsSync(), isTrue);
  });

  test('the next start uses the saved files without a request', () async {
    server.publish({'fi': ('h1', {'title': 'Ajoaika'})});
    await SolulingOta.init(guid, options: options());
    server.requests.clear();

    var ota = await SolulingOta.init(guid, options: options());

    expect(title(ota, 'fi'), 'Ajoaika');
    expect(server.requests, isEmpty, reason: 'checked less than a day ago');
  });

  test('a newer file is downloaded in the background and used on the next start', () async {
    server.publish({'fi': ('h1', {'title': 'Ajoaika'})});
    await SolulingOta.init(guid, options: options());

    server.publish({'fi': ('h2', {'title': 'Ajoaika (fixed)'})});

    var first = await SolulingOta.init(guid, options: options(checkInterval: Duration.zero));
    await Future<void>.delayed(const Duration(milliseconds: 100));
    var second = await SolulingOta.init(guid, options: options(checkInterval: Duration.zero));

    expect(title(first, 'fi'), 'Ajoaika');
    expect(title(second, 'fi'), 'Ajoaika (fixed)');
  });

  test('update uses a newer file at once and notifies', () async {
    server.publish({'fi': ('h1', {'title': 'Ajoaika'})});
    var ota = await SolulingOta.init(guid, options: options());
    var notified = 0;
    ota.addListener(() => notified++);

    expect(await ota.update(), isFalse, reason: 'nothing new');

    server.publish({'fi': ('h2', {'title': 'Ajoaika (fixed)'})});

    expect(await ota.update(), isTrue);
    expect(title(ota, 'fi'), 'Ajoaika (fixed)');
    expect(ota.version, 1);
    expect(notified, 1);

    // The old file is deleted
    expect(Directory(dir.path).listSync().map((f) => f.path).where((p) => p.contains('h1')), isEmpty);
  });

  test('update uses each newer file, not only the first', () async {
    server.publish({'fi': ('h1', {'title': 'Ajoaika'})});
    var ota = await SolulingOta.init(guid, options: options());

    server.publish({'fi': ('h2', {'title': 'Ajoaika 2'})});
    expect(await ota.update(), isTrue);
    expect(title(ota, 'fi'), 'Ajoaika 2');

    server.publish({'fi': ('h3', {'title': 'Ajoaika 3'})});
    expect(await ota.update(), isTrue);
    expect(title(ota, 'fi'), 'Ajoaika 3');
    expect(ota.version, 2);
  });

  test('the API is read when the CDN has no manifest', () async {
    server.put('$api/artifacts/$guid/manifest', [
      {'fileName': 'app_fi.arb', 'language': 'fi', 'hash': 'h1', 'url': '$cdn/12/h1/app_fi.arb'},
    ]);
    server.put('$cdn/12/h1/app_fi.arb', {'title': 'Ajoaika'});

    var ota = await SolulingOta.init(guid, options: options());

    expect(title(ota, 'fi'), 'Ajoaika');
  });

  test('nothing published, a failed download, or no GUID: the compiled translations', () async {
    var ota = await SolulingOta.init(guid, options: options());
    expect(title(ota, 'fi'), isNull);

    server.publish({'fi': ('h1', {'title': 'Ajoaika'})});
    server.put('$cdn/12/h1/app_fi.arb', 'error', 500);
    ota = await SolulingOta.init(guid, options: options(checkInterval: Duration.zero));
    expect(title(ota, 'fi'), isNull);

    ota = await SolulingOta.init('', options: options());
    expect(title(ota, 'fi'), isNull);
    expect(await ota.update(), isFalse);
  });

  test('a language with a region uses the file of its language', () async {
    server.publish({'de': ('h1', {'title': 'Fahrzeit'})});
    var ota = await SolulingOta.init(guid, options: options());

    expect(ota.messagesFor(const Locale('de', 'CH'), template)?.text('title'), 'Fahrzeit');
    expect(ota.hasLocale(const Locale('de', 'AT')), isTrue);
    expect(ota.hasLocale(const Locale('sv')), isFalse);
  });

  test('a language added in Soluling Cloud is in the supported locales', () async {
    server.publish({'fi': ('h1', {'title': 'Ajoaika'}), 'sv': ('h2', {'title': 'Körtid'}), 'pt-BR': ('h3', {'title': 'Tempo'})});
    var ota = await SolulingOta.init(guid, options: options());

    var locales = ota.supportedLocales(const [Locale('en'), Locale('fi')]);

    expect(locales.map((l) => l.toLanguageTag()), ['en', 'fi', 'sv', 'pt-BR']);
    expect(SolulingOta.localeOf('zh-Hant'), const Locale.fromSubtags(languageCode: 'zh', scriptCode: 'Hant'));
  });

  test('the originals: a translation of a text changed in a later version is not used', () async {
    server.publish({'fi': ('h1', {'title': 'Ajoaika', 'save': 'Tallenna ja sulje'})});
    server.put('$cdn/$guid/originals.json', [
      {'fileName': 'lib/l10n/app_en.arb', 'language': 'en', 'hash': 'o1', 'url': '$cdn/12/original/o1/app_en.arb', 'files': ['lib/l10n/app_fi.arb']},
    ]);
    server.put('$cdn/12/original/o1/app_en.arb', {'title': 'Driving Time', 'save': 'Save and close'});

    var ota = await SolulingOta.init(guid, options: options());
    var messages = ota.messagesFor(const Locale('fi'), template)!;

    expect(messages.text('title'), 'Ajoaika');
    expect(messages.text('save'), isNull, reason: 'version 2 changed Save to Save and close');
  });

  test('a failed read of the originals changes nothing', () async {
    server.publish({'fi': ('h1', {'title': 'Ajoaika'})});
    server.put('$cdn/$guid/originals.json', 'error', 500);

    var ota = await SolulingOta.init(guid, options: options());

    expect(title(ota, 'fi'), isNull, reason: 'tried again later');
    expect(File('${dir.path}/index.json').existsSync(), isFalse);
  });
}
