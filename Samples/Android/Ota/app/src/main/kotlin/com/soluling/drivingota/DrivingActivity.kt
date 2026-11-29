// The Driving sample with over-the-air translation updates: the activity's context is wrapped by
// SolulingOta, so getString, getQuantityString, and the texts of the layout use the translations
// downloaded from Soluling Cloud instead of the built-in ones.
package com.soluling.drivingota

import android.app.Activity
import android.content.Context
import android.os.Bundle
import android.text.Editable
import android.text.TextWatcher
import android.view.View
import android.widget.Button
import android.widget.EditText
import android.widget.TextView
import android.widget.Toast
import com.soluling.ota.SolulingOta

class DrivingActivity : Activity() {
  private lateinit var distanceEdit: EditText
  private lateinit var speedEdit: EditText
  private lateinit var calculateButton: Button
  private lateinit var timeText: TextView
  private lateinit var checkButton: Button

  override fun attachBaseContext(base: Context) {
    super.attachBaseContext(SolulingOta.wrap(base))
  }

  override fun onCreate(savedInstanceState: Bundle?) {
    super.onCreate(savedInstanceState)
    setContentView(R.layout.main)

    // Android sets the title from the manifest's label with the built-in strings. Set it again, so
    // that it is the downloaded translation too.
    title = getString(R.string.app_name)

    distanceEdit = findViewById(R.id.distanceEdit)
    speedEdit = findViewById(R.id.speedEdit)
    calculateButton = findViewById(R.id.calculateButton)
    timeText = findViewById(R.id.timeText)
    checkButton = findViewById(R.id.checkButton)

    // Calculate is enabled when both the distance and the speed have a value
    val watcher = object : TextWatcher {
      override fun beforeTextChanged(s: CharSequence?, start: Int, count: Int, after: Int) {}
      override fun onTextChanged(s: CharSequence?, start: Int, before: Int, count: Int) {}

      override fun afterTextChanged(s: Editable?) {
        calculateButton.isEnabled = (distance > 0) && (speed > 0)
      }
    }

    distanceEdit.addTextChangedListener(watcher)
    speedEdit.addTextChangedListener(watcher)
    calculateButton.setOnClickListener { calculate() }
    checkButton.setOnClickListener { checkTranslations() }

    // When new translations recreate the activity, show the result again in the new translation
    if (savedInstanceState?.getBoolean(CALCULATED) == true)
      calculate()
  }

  override fun onSaveInstanceState(outState: Bundle) {
    super.onSaveInstanceState(outState)
    outState.putBoolean(CALCULATED, timeText.visibility == View.VISIBLE)
  }

  private val distance: Double
    get() = distanceEdit.text.toString().toDoubleOrNull() ?: 0.0

  private val speed: Double
    get() = speedEdit.text.toString().toDoubleOrNull() ?: 0.0

  private fun calculate() {
    if ((distance <= 0) || (speed <= 0))
      return

    val time = distance / speed
    val hours = time.toInt()
    val minutes = (60 * (time - hours)).toInt()

    // The plural forms of the language: one/other in English and Finnish, only other in Japanese
    val hoursText = resources.getQuantityString(R.plurals.hours, hours, hours)
    val minutesText = resources.getQuantityString(R.plurals.minutes, minutes, minutes)

    timeText.text = getString(R.string.time, hoursText, minutesText)
    timeText.visibility = View.VISIBLE
  }

  // Checks Soluling Cloud at once, without waiting for the next start
  private fun checkTranslations() {
    if (BuildConfig.SOLULING_PROJECT_GUID.isEmpty()) {
      showMessage(getString(R.string.otaNotSet))
      return
    }

    checkButton.isEnabled = false

    SolulingOta.update(true) { result ->
      // With new translations, the application has already recreated the activity
      if (!isDestroyed)
        checkButton.isEnabled = true

      val message = when (result) {
        SolulingOta.Result.UPDATED -> R.string.translationsUpdated
        SolulingOta.Result.UP_TO_DATE -> R.string.translationsUpToDate
        else -> R.string.translationsFailed
      }

      showMessage(getString(message))
    }
  }

  private fun showMessage(message: String) {
    Toast.makeText(applicationContext, message, Toast.LENGTH_SHORT).show()
  }

  private companion object {
    const val CALCULATED = "calculated"
  }
}
