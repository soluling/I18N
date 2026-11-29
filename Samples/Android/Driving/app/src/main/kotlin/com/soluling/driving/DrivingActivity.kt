// A driving time calculator that shows how to localize an Android application: its texts are in
// strings.xml, including plurals, and its layout and images are localized too.
package com.soluling.driving

import android.app.Activity
import android.os.Bundle
import android.text.Editable
import android.text.TextWatcher
import android.view.View
import android.widget.Button
import android.widget.EditText
import android.widget.TextView

class DrivingActivity : Activity() {
  private lateinit var distanceEdit: EditText
  private lateinit var speedEdit: EditText
  private lateinit var calculateButton: Button
  private lateinit var timeText: TextView

  override fun onCreate(savedInstanceState: Bundle?) {
    super.onCreate(savedInstanceState)
    setContentView(R.layout.main)

    distanceEdit = findViewById(R.id.distanceEdit)
    speedEdit = findViewById(R.id.speedEdit)
    calculateButton = findViewById(R.id.calculateButton)
    timeText = findViewById(R.id.timeText)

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
  }

  private val distance: Double
    get() = distanceEdit.text.toString().toDoubleOrNull() ?: 0.0

  private val speed: Double
    get() = speedEdit.text.toString().toDoubleOrNull() ?: 0.0

  private fun calculate() {
    val time = distance / speed
    val hours = time.toInt()
    val minutes = (60 * (time - hours)).toInt()

    // The plural forms of the language: one/other in English and Finnish, only other in Japanese
    val hoursText = resources.getQuantityString(R.plurals.hours, hours, hours)
    val minutesText = resources.getQuantityString(R.plurals.minutes, minutes, minutes)

    timeText.text = getString(R.string.time, hoursText, minutesText)
    timeText.visibility = View.VISIBLE
  }
}
