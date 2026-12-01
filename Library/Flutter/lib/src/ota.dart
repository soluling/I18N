// Over-the-air translation updates from Soluling Cloud: the manifest of the published files, their
// download, and their copies on the device. The files are those that Soluling Cloud builds from the
// application's ARB files, such as app_fi.arb, published when Publish artifacts is on.

import 'dart:async';
import 'dart:convert';
import 'dart:io';

import 'package:flutter/widgets.dart';
import 'package:http/http.dart' as http;
import 'package:path_provider/path_provider.dart';

import 'messages.dart';

/// The default address of the published files on Soluling's CDN, where the manifest is read first
const solulingCdnUrl = 'https://www.soluling.com/artifacts';

/// The default address of Soluling's API, for the manifest when the CDN doesn't have it
const solulingApiUrl = 'https://www.soluling.com/api';

/// The options of [SolulingOta.init]
class OtaOptions {
  const OtaOptions({
    this.cdnUrl = solulingCdnUrl,
    this.apiUrl = solulingApiUrl,
    this.timeout = const Duration(seconds: 3),
    this.checkInterval = const Duration(days: 1),
    this.cacheDir,
    this.httpClient,
  });

  /// The published files on Soluling's CDN. Null reads the manifest from the API only.
  final String? cdnUrl;

  /// Soluling's API, for the manifest when the CDN doesn't have it
  final String apiUrl;

  /// How long the first start waits for the first download, and each request at most
  final Duration timeout;

  /// The time between the checks for newer files. Duration.zero checks on every start.
  final Duration checkInterval;

  /// The folder of the downloaded files. Default: `soluling_ota/<project GUID>` in the application
  /// support directory
  final String? cacheDir;

  /// The HTTP client, such as for tests. Default: a new one
  final http.Client? httpClient;
}

// A downloaded file of a language and the original it was translated from
class _File {
  _File({required this.fileName, required this.hash, required this.local, this.originalHash, this.originalLocal});

  final String fileName; // In the manifest
  final String hash;
  final String local; // Name in the cache dir
  final String? originalHash;
  final String? originalLocal;

  Map<String, Object?> toJson() => {
        'fileName': fileName,
        'hash': hash,
        'local': local,
        if (originalHash != null) 'originalHash': originalHash,
        if (originalLocal != null) 'originalLocal': originalLocal,
      };

  static _File fromJson(Map json) => _File(
        fileName: json['fileName'] as String,
        hash: json['hash'] as String,
        local: json['local'] as String,
        originalHash: json['originalHash'] as String?,
        originalLocal: json['originalLocal'] as String?,
      );
}

// The downloaded files of a language, read from the cache dir
class _Language {
  _Language(this.messages, this.originals);

  final Map<String, String> messages;
  final Map<String, String>? originals; // Null when Soluling Cloud has published no original
}

/// Over-the-air translations from Soluling Cloud. Call [init] before runApp. The translations
/// downloaded before are used at once, and newer ones are checked for in the background once a
/// checkInterval and used on the next start. [update] checks now and uses them at once.
class SolulingOta extends ChangeNotifier {
  SolulingOta._(this.projectGuid, this.options);

  static SolulingOta? _instance;

  /// The instance that [init] made, or null before it
  static SolulingOta? get instanceOrNull => _instance;

  /// The instance that [init] made
  static SolulingOta get instance {
    var instance = _instance;

    if (instance == null)
      throw StateError('Call SolulingOta.init before using the over-the-air translations.');

    return instance;
  }

  /// The GUID of the Soluling Cloud project
  final String projectGuid;
  final OtaOptions options;

  late final http.Client _client = options.httpClient ?? http.Client();
  late Directory _dir;

  // The files on the device, as the index has them, and the published languages
  Map<String, List<_File>> _files = {};
  List<String> _published = [];
  int _checked = 0;

  // The files in use: read at the start, and by update
  Map<String, _Language> _languages = {};

  // The messages made for the localizations class: language -> messages
  final Map<String, OtaMessages> _messages = {};

  Future<bool>? _checking;
  int _version = 0;

  /// Increased when [update] starts using newer translations: the generated delegate reloads the
  /// localizations then
  int get version => _version;

  /// The languages published in Soluling Cloud, such as fi and pt-BR, also those added after the
  /// release
  List<String> get publishedLanguages => List.unmodifiable(_published);

  /// Reads the translations downloaded before, and starts checking for newer ones. On the first start,
  /// when nothing is downloaded yet, waits for the download at most options.timeout. An empty
  /// projectGuid turns the over-the-air translations off: the compiled ones are used.
  static Future<SolulingOta> init(String projectGuid, {OtaOptions options = const OtaOptions()}) async {
    var ota = SolulingOta._(projectGuid.trim(), options);
    _instance = ota;

    if (ota.projectGuid.isEmpty)
      return ota;

    try {
      ota._dir = Directory(options.cacheDir ?? '${(await getApplicationSupportDirectory()).path}/soluling_ota/${ota.projectGuid}');
      await ota._readIndex();
      ota._languages = await ota._readLanguages();

      if (ota._files.isEmpty) {
        // The first start: wait for the first download, but not for long
        if (await ota._check().timeout(options.timeout, onTimeout: () => false))
          ota._languages = await ota._readLanguages();
      } else if (DateTime.now().millisecondsSinceEpoch - ota._checked >= options.checkInterval.inMilliseconds) {
        // Newer files are used on the next start
        unawaited(ota._check());
      }
    } catch (e) {
      debugPrint('Soluling OTA: $e');
    }

    return ota;
  }

  /// For the tests: forget the instance
  @visibleForTesting
  static void reset() => _instance = null;

  /// Checks Soluling Cloud for newer translations now, and uses them at once, such as for a "Check for
  /// new translations" command. Resolves to true when the translations changed: the generated
  /// delegate then reloads the localizations of the widgets that listen to this instance.
  Future<bool> update() async {
    if (projectGuid.isEmpty)
      return false;

    var changed = await _check();

    if (changed) {
      _languages = await _readLanguages();
      _messages.clear();
      _version++;
      notifyListeners();
    }

    return changed;
  }

  /// The locales of the application: its own, and the languages published in Soluling Cloud, so that
  /// a language added after the release can be chosen
  List<Locale> supportedLocales(Iterable<Locale> own) {
    var result = [...own];

    for (var language in _published) {
      var locale = localeOf(language);

      if (!result.any((l) => l.toLanguageTag().toLowerCase() == locale.toLanguageTag().toLowerCase()))
        result.add(locale);
    }

    return result;
  }

  /// The locale of a language code of Soluling Cloud: pt-BR is Locale('pt', 'BR'), zh-Hant
  /// Locale.fromSubtags(languageCode: 'zh', scriptCode: 'Hant')
  static Locale localeOf(String language) {
    var parts = language.split(RegExp('[-_]'));
    String? script;
    String? country;

    for (var part in parts.skip(1)) {
      if (part.length == 4)
        script = part[0].toUpperCase() + part.substring(1).toLowerCase();
      else
        country = part.toUpperCase();
    }

    return Locale.fromSubtags(languageCode: parts[0].toLowerCase(), scriptCode: script, countryCode: country);
  }

  // The language of the downloaded files for a locale: the locale itself, or its language
  String? _findLanguage(Locale locale) {
    var tag = locale.toLanguageTag().toLowerCase();
    var languages = _languages.keys;

    for (var candidate in [tag, '${locale.languageCode}-${locale.countryCode}'.toLowerCase(), locale.languageCode.toLowerCase()]) {
      for (var language in languages) {
        if (language.toLowerCase() == candidate)
          return language;
      }
    }

    return null;
  }

  /// Whether there are downloaded translations for the locale
  bool hasLocale(Locale locale) => _findLanguage(locale) != null;

  /// The downloaded messages of a locale, or null when there are none
  OtaMessages? messagesFor(Locale locale, OtaTemplate template) {
    var language = _findLanguage(locale);

    if (language == null)
      return null;

    var key = '$language:${identityHashCode(template)}';
    var existing = _messages[key];

    if (existing != null)
      return existing;

    var files = _languages[language]!;

    return _messages[key] = OtaMessages(
      locale: locale.toString(),
      messages: files.messages,
      template: template,
      publishedOriginals: files.originals,
    );
  }

  // The cache dir

  File _file(String name) => File('${_dir.path}/$name');

  Future<void> _readIndex() async {
    var index = _file('index.json');

    if (!await index.exists())
      return;

    try {
      var json = jsonDecode(await index.readAsString()) as Map;
      _checked = (json['checked'] as num?)?.toInt() ?? 0;
      _published = [for (var language in (json['languages'] as List? ?? const [])) '$language'];
      _files = {
        for (var entry in (json['files'] as Map? ?? const {}).entries)
          '${entry.key}': [for (var file in entry.value as List) _File.fromJson(file as Map)],
      };
    } catch (_) {
      // A damaged index: everything is downloaded again
      _files = {};
    }
  }

  Future<void> _writeIndex() async {
    await _dir.create(recursive: true);

    var json = jsonEncode({
      'checked': _checked,
      'languages': _published,
      'files': {for (var entry in _files.entries) entry.key: [for (var file in entry.value) file.toJson()]},
    });

    // Written to a temporary file and renamed, so a crash never leaves half an index
    var temp = _file('index.json.tmp');
    await temp.writeAsString(json, flush: true);
    await temp.rename(_file('index.json').path);
  }

  Future<Map<String, _Language>> _readLanguages() async {
    var result = <String, _Language>{};

    for (var entry in _files.entries) {
      var messages = <String, String>{};
      Map<String, String>? originals = {};

      for (var file in entry.value) {
        try {
          messages.addAll(parseArb(await _file(file.local).readAsString()));

          // Without an original for a file, nothing is compared
          if ((file.originalLocal != null) && (originals != null))
            originals.addAll(parseArb(await _file(file.originalLocal!).readAsString()));
          else
            originals = null;
        } catch (_) {
          // A file that can't be read: the compiled translations are used
        }
      }

      if (messages.isNotEmpty)
        result[entry.key] = _Language(messages, originals);
    }

    return result;
  }

  // Soluling Cloud

  Future<String?> _get(String url, {bool notFoundIsEmpty = false}) async {
    try {
      var response = await _client.get(Uri.parse(url)).timeout(options.timeout * 3);

      if (response.statusCode == 200)
        return utf8.decode(response.bodyBytes);

      if (notFoundIsEmpty && (response.statusCode == 404))
        return '';
    } catch (_) {
      // Failed: checked again later
    }

    return null;
  }

  Future<List?> _readManifest() async {
    var cdnUrl = options.cdnUrl?.replaceAll(RegExp(r'/+$'), '');
    var apiUrl = options.apiUrl.replaceAll(RegExp(r'/+$'), '');
    String? text;

    if (cdnUrl != null)
      text = await _get('$cdnUrl/$projectGuid/manifest.json');

    text ??= await _get('$apiUrl/artifacts/$projectGuid/manifest');

    try {
      var json = (text != null) ? jsonDecode(text) : null;
      return (json is List) ? json : null;
    } catch (_) {
      return null;
    }
  }

  // The originals list: empty when there is none, null when reading it failed
  Future<List?> _readOriginals() async {
    var cdnUrl = options.cdnUrl?.replaceAll(RegExp(r'/+$'), '');

    if (cdnUrl == null)
      return [];

    var text = await _get('$cdnUrl/$projectGuid/originals.json', notFoundIsEmpty: true);

    if (text == null)
      return null;

    if (text.isEmpty)
      return [];

    try {
      var json = jsonDecode(text);
      return (json is List) ? json : null;
    } catch (_) {
      return null;
    }
  }

  // One check at a time
  Future<bool> _check() => _checking ??= _doCheck().whenComplete(() => _checking = null);

  // Downloads the published files that changed and their originals, and saves the index. Resolves to
  // true when the files on the device changed. A failure changes nothing: checked again later.
  Future<bool> _doCheck() async {
    var manifest = await _readManifest();

    if (manifest == null)
      return false;

    var originals = await _readOriginals();

    if (originals == null)
      return false;

    await _dir.create(recursive: true);

    var files = <String, List<_File>>{};
    var languages = <String>[];

    for (var item in manifest.whereType<Map>()) {
      var language = item['language'];
      var fileName = item['fileName'];
      var hash = item['hash'];
      var url = item['url'];

      if ((language is! String) || (fileName is! String) || (hash is! String) || (url is! String) ||
          !fileName.toLowerCase().endsWith('.arb'))
        continue;

      if (!languages.contains(language))
        languages.add(language);

      var previous = _files[language]?.where((f) => f.fileName == fileName).firstOrNull;
      var local = (previous != null) && (previous.hash == hash) ? previous.local : '${_safe(language)}_$hash.arb';

      if ((previous == null) || (previous.hash != hash) || !await _file(local).exists()) {
        var data = await _get(url);

        if (data == null)
          return false;

        await _file(local).writeAsString(data, flush: true);
      }

      // The original that the file was translated from
      var original = originals.whereType<Map>().where((o) => (o['files'] is List) &&
          (o['files'] as List).any((f) => '$f'.toLowerCase() == fileName.toLowerCase())).firstOrNull;

      String? originalHash;
      String? originalLocal;

      if ((original != null) && (original['hash'] is String) && (original['url'] is String)) {
        originalHash = original['hash'] as String;
        originalLocal = 'original_$originalHash.arb';

        if (!await _file(originalLocal).exists()) {
          var data = await _get(original['url'] as String);

          if (data == null)
            return false;

          await _file(originalLocal).writeAsString(data, flush: true);
        }
      }

      (files[language] ??= []).add(_File(
        fileName: fileName,
        hash: hash,
        local: local,
        originalHash: originalHash,
        originalLocal: originalLocal,
      ));
    }

    var changed = jsonEncode(_filesJson(files)) != jsonEncode(_filesJson(_files));
    var oldFiles = _files;

    _files = files;
    _published = languages;
    _checked = DateTime.now().millisecondsSinceEpoch;
    await _writeIndex();

    // The files that are no longer used. Not those that the running application still reads: they
    // were read at the start.
    if (changed) {
      var used = {for (var list in files.values) for (var f in list) ...[f.local, if (f.originalLocal != null) f.originalLocal!]};

      for (var list in oldFiles.values) {
        for (var f in list) {
          for (var name in [f.local, if (f.originalLocal != null) f.originalLocal!]) {
            if (!used.contains(name)) {
              try {
                await _file(name).delete();
              } catch (_) {
                // Deleted on a later check
              }
            }
          }
        }
      }
    }

    return changed;
  }

  static Map<String, Object?> _filesJson(Map<String, List<_File>> files) =>
      {for (var e in files.entries) e.key: [for (var f in e.value) f.toJson()]};

  static String _safe(String value) => value.replaceAll(RegExp(r'[^A-Za-z0-9_-]'), '_');
}
