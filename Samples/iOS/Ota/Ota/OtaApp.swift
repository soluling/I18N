// The Driving sample with over-the-air translation updates from Soluling Cloud: SolulingOta
// downloads the published String Catalog and gives its strings to the application.
import SwiftUI
import SolulingOta

@main
struct OtaApp: App {
  @State private var model = DrivingModel()

  var body: some Scene {
    WindowGroup {
      ContentView()
        .environment(model)
    }
  }
}

// The state of the application. It is kept here, not in the view, because the view is made again
// when new translations arrive.
@Observable
final class DrivingModel {
  enum Status {
    case updated, upToDate, failed, notSet
  }

  var distance = ""
  var speed = ""
  var time: (hours: Int, minutes: Int)?
  var status: Status?

  // Increases when new translations arrive: the view uses it as its identity, so it is made again
  // with the new strings. Texts already on the screen don't change by themselves.
  var translationVersion = 0

  // The GUID of the Soluling Cloud project, from Local.xcconfig through Info.plist
  let projectGuid: String

  init() {
    let guid = Bundle.main.object(forInfoDictionaryKey: "SolulingProjectGuid") as? String ?? ""
    projectGuid = guid.trimmingCharacters(in: .whitespacesAndNewlines)

    // Without a project GUID, the application uses its built-in translations only
    if projectGuid.isEmpty {
      return
    }

    var options = SolulingOta.Options(projectGuid: projectGuid)

    // The sample checks every time it starts. Leave this out in your application: it then checks once a day.
    options.checkInterval = 0

    // Called on the main thread when new translations were downloaded
    options.onUpdated = { [weak self] _ in
      self?.translationVersion += 1
    }

    SolulingOta.initialize(options)
  }

  // Checks Soluling Cloud at once, without waiting for the next start
  func checkTranslations() {
    if projectGuid.isEmpty {
      status = .notSet
      return
    }

    SolulingOta.update(force: true) { [weak self] result in
      switch result {
      case .updated:
        self?.status = .updated
      case .upToDate:
        self?.status = .upToDate
      default:
        self?.status = .failed
      }
    }
  }
}
