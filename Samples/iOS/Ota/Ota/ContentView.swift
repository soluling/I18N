import SwiftUI

struct ContentView: View {
  @Environment(DrivingModel.self) private var model

  var body: some View {
    @Bindable var model = model

    NavigationStack {
      Form {
        Section {
          LocalizedImage(name: "car")
        }

        // The texts of Text, Section, Button, and navigationTitle are keys of the String Catalog,
        // and SolulingOta returns their downloaded translations
        Section("Driving distance:") {
          TextField(text: $model.distance) {
            Text("Driving distance:")
          }
          .keyboardType(.decimalPad)
        }

        Section("Speed:") {
          TextField(text: $model.speed) {
            Text("Speed:")
          }
          .keyboardType(.decimalPad)
        }

        Section {
          Button("Calculate", action: calculate)
            .disabled((number(model.distance) <= 0) || (number(model.speed) <= 0))

          if let time = model.time {
            // The plural forms of the language: one and other in English, Finnish, and German, only
            // other in Japanese. String(localized:) with an Int is the key "%lld hours".
            let hoursText = String(localized: "\(time.hours) hours")
            let minutesText = String(localized: "\(time.minutes) minutes")

            Text("Driving time is \(hoursText) and \(minutesText)")
          }
        }

        Section {
          LocalizedImage(name: "flag")
        }

        Section {
          Button("Check for new translations", action: model.checkTranslations)

          switch model.status {
          case .updated:
            Text("New translations downloaded")
          case .upToDate:
            Text("The translations are up to date")
          case .failed:
            Text("Cannot connect to Soluling Cloud")
          case .notSet:
            Text(verbatim: "Set SOLULING_PROJECT_GUID in Local.xcconfig to get the translations over the air")
          case nil:
            EmptyView()
          }
        }
      }
      .navigationTitle("Driving Time")
    }
    // Made again when new translations arrive, so that every text uses them
    .id(model.translationVersion)
  }

  private func calculate() {
    let hours = number(model.distance) / number(model.speed)
    let wholeHours = Int(hours)
    model.time = (wholeHours, Int(60 * (hours - Double(wholeHours))))
  }

  // A number in the format of the user's language, such as 12,5 in Finnish
  private func number(_ text: String) -> Double {
    let formatter = NumberFormatter()
    formatter.numberStyle = .decimal
    return formatter.number(from: text)?.doubleValue ?? Double(text) ?? 0
  }
}

// An image of the language's .lproj folder: fi.lproj/flag.png in Finnish, and en.lproj/flag.png,
// of the development language, in the languages that have no image of their own. Images are built
// into the application, so they are not updated over the air.
struct LocalizedImage: View {
  let name: String

  var body: some View {
    if let path = Bundle.main.path(forResource: name, ofType: "png"),
       let image = UIImage(contentsOfFile: path) {
      Image(uiImage: image)
        .frame(maxWidth: .infinity)
        .accessibilityHidden(true)
    }
  }
}

#Preview {
  ContentView()
    .environment(DrivingModel())
}
