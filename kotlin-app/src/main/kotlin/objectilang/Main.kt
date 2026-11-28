package objectilang

import androidx.compose.ui.unit.dp
import androidx.compose.ui.window.Window
import androidx.compose.ui.window.application
import androidx.compose.ui.window.rememberWindowState
import objectilang.ui.MainWindow

fun main() = application {
    Window(
        onCloseRequest = ::exitApplication,
        title = "Objectilang",
        state = rememberWindowState(width = 1000.dp, height = 780.dp)
    ) {
        MainWindow()
    }
}
