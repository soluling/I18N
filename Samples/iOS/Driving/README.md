# Driving

A driving time calculator that shows how to localize an iOS application with [Soluling](https://www.soluling.com). It is written in SwiftUI, keeps its strings in a String Catalog, and is translated into Finnish, German, and Japanese. Learn more from the [iOS localization guide](https://www.soluling.com/Guides/iOS).

| File | Description |
| ---- | ----------- |
| `Driving/ContentView.swift` | The view. The texts of `Text`, `Section`, `Button`, and `navigationTitle`, and `String(localized:)`, are keys of the String Catalog. The hours and minutes use plurals: `String(localized: "\(hours) hours")` is the key `%lld hours`. |
| `Driving/Localizable.xcstrings` | The String Catalog: the strings, the plural forms of each language (one and other in English, Finnish, and German, only other in Japanese), a comment for the translator of each string, and the translations. |
| `Driving/en.lproj`, `Driving/fi.lproj` | The car and the flag. `fi.lproj` has the Finnish ones, and the other languages use those of `en.lproj`, the development language. |
| `Driving.xcodeproj` | The Xcode project. It lists its files, so Soluling finds the localized images. |
| `Driving.ntp` | A Soluling project with two sources: the String Catalog for the strings, and the Xcode project for the images. *Home \| Build All* writes the translations into `Localizable.xcstrings` itself, and the images into `fi.lproj`. For Soluling Desktop. |
| `Localizable.ntp` | A Soluling project made from `Localizable.xcstrings` alone: the strings, but not the images. The String Catalog is one file that contains every language, so this is the project to use with Soluling Cloud, also when you work on a Mac. |

## Run

Open `Driving.xcodeproj` in Xcode 16 or later, and run the application on a simulator or a device. To see a translation, change the language of the device in *Settings* > *General* > *Language & Region*, or run in another language from Xcode: *Product* > *Scheme* > *Edit Scheme*, *Run* > *Options* > *App Language*.

## Localize

Open `Driving.ntp` in Soluling, translate, and choose *Home \| Build All*. Soluling writes the translations into `Localizable.xcstrings`, the same file that Xcode builds into the application, and the localized images into `fi.lproj`. Build the application in Xcode again.

To add a language, add it to the project in Soluling, translate, and build. Add the language to the Xcode project too (*Project* > *Info* > *Localizations*), so that the application lists it.

When you add a string in the code, build the application in Xcode first: Xcode adds the new key to the String Catalog. Then scan and translate it in Soluling.

## Localize in Soluling Cloud

Soluling Cloud localizes the String Catalog, a single file, so you don't need Windows: work on a Mac with Xcode and Soluling Cloud.

1. On the dashboard, add a project and select `Driving/Localizable.xcstrings`. Soluling Cloud reads the existing Finnish, German, and Japanese translations from it. Or upload `Localizable.ntp` from Soluling Desktop or with `SoluMake upload Localizable.ntp`.
2. Translate, and click *Build localized files*. The download is `Localizable.xcstrings` with the translations of every language: save it over `Driving/Localizable.xcstrings`.
3. Build the application in Xcode.

When the application changes, build it in Xcode first, so that the catalog has the new keys, and upload the new `Localizable.xcstrings`; the existing translations are kept.

The images are not in the catalog, so Soluling Cloud doesn't localize them: keep them in the `.lproj` folders of the Xcode project, or localize them with `Driving.ntp` in Soluling Desktop.
