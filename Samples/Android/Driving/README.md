# Driving

A driving time calculator that shows how to localize an Android application with [Soluling](https://www.soluling.com). It is written in Kotlin with an XML layout, and translated into Finnish, German, and Japanese. Learn more from the [Android localization guide](https://www.soluling.com/Guides/Android).

| File | Description |
| ---- | ----------- |
| `app/src/main/res/values/strings.xml` | The strings, including the plurals `hours` and `minutes`, and comments for the translator: a `comment` attribute and an XML comment, with maximum lengths (`MaxChars`). |
| `app/src/main/res/layout/main.xml` | The layout. Its texts come from `strings.xml`. |
| `app/src/main/res/drawable/flag.png` | An image with a localized variant: `drawable-fi/flag.png` is the Finnish flag. |
| `app/src/main/kotlin/.../DrivingActivity.kt` | Reads the strings with `getString` and the plurals with `getQuantityString`. |
| `Driving.ntp` | A Soluling project made from the Android Studio project (`settings.gradle.kts`): the strings, layouts, and images. *Home \| Build All* writes `values-fi/strings.xml` and the other localized resources. |
| `strings.ntp` | A Soluling project made from `strings.xml` only - the way to use with Soluling Cloud, which localizes the strings but not layouts or images. |

## Run

Open the folder in Android Studio, and run the application. Change the device's language to Finnish, German, or Japanese to see the translations: the texts, the plural forms of each language (one and other in Finnish and German, only other in Japanese), and the Finnish flag.

To build from the command line:

```
gradlew assembleDebug
```

## Localize

Open `Driving.ntp` in Soluling, translate, and choose *Home \| Build All*. Soluling writes the localized resources next to the original ones, such as `app/src/main/res/values-fi/strings.xml`, and Android picks the language of the device at runtime. To add a language, add it to the project in Soluling, translate, and build.

To create such a project yourself, drop the project's `settings.gradle.kts` on Soluling, or `strings.xml` to localize the strings only.
