import 'package:flutter_test/flutter_test.dart';
import 'package:soluling_ota/soluling_ota.dart';

// A plural as Soluling builds it: a space between the case key and its brace
void main() {
  test('a plural as Soluling builds it', () {
    const original = 'Driving time is {hours, plural, one{{hours} hour} other{{hours} hours}} {minutes, plural, one{{minutes} minute} other{{minutes} minutes}}';
    const built = 'Ajo kestää {hours, plural, one {{hours} tunnin} other {{hours} tuntia}} {minutes, plural, one {{minutes} minuutti} other {{minutes} minuuttia}}';

    var messages = OtaMessages(
      locale: 'fi',
      template: const OtaTemplate(originals: {'result': original}),
      messages: {'result': built},
    );

    expect(messages.format('result', {'hours': 2, 'minutes': 30}), 'Ajo kestää 2 tuntia 30 minuuttia');
    expect(messages.format('result', {'hours': 1, 'minutes': 1}), 'Ajo kestää 1 tunnin 1 minuutti');
  });
}
