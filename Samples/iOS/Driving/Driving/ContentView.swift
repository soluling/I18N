import SwiftUI

struct ContentView: View {
  @State private var distance = ""
  @State private var speed = ""
  @State private var time: (hours: Int, minutes: Int)?

  var body: some View {
    NavigationStack {
      Form {
        Section {
          LocalizedImage(name: "car")
        }

        // The texts of Text, Section, Button, and navigationTitle are keys of the String Catalog
        Section("Driving distance:") {
          TextField(text: $distance) {
            Text("Driving distance:")
          }
          .keyboardType(.decimalPad)
        }

        Section("Speed:") {
          TextField(text: $speed) {
            Text("Speed:")
          }
          .keyboardType(.decimalPad)
        }

        Section {
          Button("Calculate", action: calculate)
            .disabled((number(distance) <= 0) || (number(speed) <= 0))

          if let time {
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
      }
      .navigationTitle("Driving Time")
    }
  }

  private func calculate() {
    let hours = number(distance) / number(speed)
    let wholeHours = Int(hours)
    time = (wholeHours, Int(60 * (hours - Double(wholeHours))))
  }

  // A number in the format of the user's language, such as 12,5 in Finnish
  private func number(_ text: String) -> Double {
    let formatter = NumberFormatter()
    formatter.numberStyle = .decimal
    return formatter.number(from: text)?.doubleValue ?? Double(text) ?? 0
  }
}

// An image of the language's .lproj folder: fi.lproj/flag.png in Finnish, and en.lproj/flag.png,
// of the development language, in the languages that have no image of their own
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
}
