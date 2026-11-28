package objectilang.ui

import androidx.compose.foundation.background
import androidx.compose.foundation.layout.*
import androidx.compose.foundation.rememberScrollState
import androidx.compose.foundation.shape.RoundedCornerShape
import androidx.compose.foundation.text.selection.SelectionContainer
import androidx.compose.foundation.verticalScroll
import androidx.compose.material3.*
import androidx.compose.runtime.*
import androidx.compose.ui.Alignment
import androidx.compose.ui.Modifier
import androidx.compose.ui.graphics.Color
import androidx.compose.ui.text.font.FontFamily
import androidx.compose.ui.unit.Dp
import androidx.compose.ui.unit.dp
import androidx.compose.ui.unit.sp
import kotlinx.coroutines.launch
import objectilang.model.RunResult
import objectilang.service.VeriLangService
import java.awt.Desktop
import java.io.File
import javax.swing.JFileChooser
import javax.swing.filechooser.FileNameExtensionFilter

// Colores del tema oscuro
private val Verde = Color(0xFF43A047)
private val Rojo = Color(0xFFE53935)
private val Amarillo = Color(0xFFFFB300)
private val Azul = Color(0xFF90CAF9)
private val Lila = Color(0xFFCE93D8)
private val Fondo = Color(0xFF1E1E1E)
private val Superficie = Color(0xFF2D2D2D)
private val Texto = Color(0xFFEEEEEE)
private val Gris = Color(0xFF9E9E9E)

// Estado de cada etapa: si el parser falla, las demas etapas no se evaluan
private enum class Estado { OK, FAIL, NO_EVALUADO }

@Composable
fun MainWindow() {
    val service = remember { VeriLangService() }
    val scope = rememberCoroutineScope()

    var filePath by remember { mutableStateOf("") }
    var result by remember { mutableStateOf<RunResult?>(null) }
    var running by remember { mutableStateOf(false) }

    fun correr() {
        scope.launch {
            running = true
            result = service.run(filePath)
            running = false
        }
    }

    Column(
        modifier = Modifier
            .fillMaxSize()
            .background(Fondo)
            .verticalScroll(rememberScrollState())
            .padding(24.dp),
        verticalArrangement = Arrangement.spacedBy(16.dp)
    ) {
        Column {
            Text("Objectilang — Runner", color = Texto, fontSize = 22.sp)
            Text(
                "Parser, checker (TypePal) e interprete en Rascal, ejecutados desde Kotlin",
                color = Gris, fontSize = 12.sp
            )
        }

        // Ruta del archivo + Buscar + Correr
        Row(
            verticalAlignment = Alignment.CenterVertically,
            horizontalArrangement = Arrangement.spacedBy(8.dp)
        ) {
            OutlinedTextField(
                value = filePath,
                onValueChange = { filePath = it },
                label = { Text("Archivo Objectilang (.ol)", color = Color.Gray) },
                modifier = Modifier.weight(1f),
                singleLine = true,
                colors = OutlinedTextFieldDefaults.colors(
                    focusedTextColor = Texto, unfocusedTextColor = Texto,
                    focusedBorderColor = Azul, unfocusedBorderColor = Color.Gray
                ),
                textStyle = LocalTextStyle.current.copy(fontFamily = FontFamily.Monospace)
            )

            Button(
                onClick = {
                    val chooser = JFileChooser().apply {
                        fileFilter = FileNameExtensionFilter("Archivos Objectilang (*.ol, *.objl, *.obj)", "ol", "objl", "obj")
                        val instancias = service.projectRoot.resolve("instance")
                        currentDirectory = if (instancias.isDirectory) instancias else File(System.getProperty("user.home"))
                    }
                    if (chooser.showOpenDialog(null) == JFileChooser.APPROVE_OPTION) {
                        filePath = chooser.selectedFile.absolutePath
                        result = null
                    }
                },
                colors = ButtonDefaults.buttonColors(containerColor = Color(0xFF455A64))
            ) { Text("Buscar") }

            Button(
                onClick = { correr() },
                enabled = filePath.isNotBlank() && !running,
                colors = ButtonDefaults.buttonColors(containerColor = Color(0xFF1565C0))
            ) {
                if (running) CircularProgressIndicator(modifier = Modifier.size(18.dp), color = Texto, strokeWidth = 2.dp)
                else Text("Correr")
            }
        }

        if (running) {
            Text("Ejecutando Rascal... (carga todos los modulos, puede tardar unos segundos)", color = Gris, fontSize = 12.sp)
        }

        result?.let { r -> PanelResultado(r) }
    }
}

@Composable
private fun PanelResultado(r: RunResult) {
    val parser = if (r.parseOk) Estado.OK else Estado.FAIL
    val tipos = when { !r.parseOk -> Estado.NO_EVALUADO; r.typeCheckOk -> Estado.OK; else -> Estado.FAIL }
    val semantica = when { !r.parseOk -> Estado.NO_EVALUADO; r.semanticOk -> Estado.OK; else -> Estado.FAIL }
    val ejecucion = when {
        r.success -> Estado.OK
        r.parseOk && r.typeCheckOk && r.semanticOk -> Estado.FAIL   // paso el checker pero fallo al correr
        else -> Estado.NO_EVALUADO
    }

    Column(
        modifier = Modifier
            .fillMaxWidth()
            .background(Superficie, RoundedCornerShape(8.dp))
            .padding(16.dp),
        verticalArrangement = Arrangement.spacedBy(12.dp)
    ) {
        // Estado de cada etapa
        Row(
            horizontalArrangement = Arrangement.spacedBy(10.dp),
            verticalAlignment = Alignment.CenterVertically
        ) {
            StatusChip("Parser", parser)
            StatusChip("Tipos", tipos)
            StatusChip("Semantica", semantica)
            StatusChip("Ejecucion", ejecucion)
            Spacer(Modifier.width(8.dp))
            if (r.module.isNotBlank())
                Text("archivo: ${r.module}", color = Azul, fontFamily = FontFamily.Monospace, fontSize = 13.sp)
            Text("${r.tiempoMs} ms", color = Gris, fontSize = 12.sp)
        }

        if (r.resumen.isNotBlank()) {
            Text(r.resumen, color = Gris, fontFamily = FontFamily.Monospace, fontSize = 12.sp)
        }

        if (r.error.isNotBlank()) {
            val titulo = if (!r.parseOk && r.module.isNotBlank()) "Error del parser (Rascal)" else "Error"
            SectionBox(titulo, r.error, Rojo)
        }

        if (r.modulos.isNotEmpty()) {
            SectionBox("Modulos del archivo (${r.modulos.size})", r.modulos.joinToString("\n") { "• $it" }, Lila)
        }

        if (r.typeErrors.isNotEmpty()) {
            SectionBox("Errores de tipos (${r.typeErrors.size})", r.typeErrors.joinToString("\n"), Amarillo)
        }

        if (r.semanticErrors.isNotEmpty()) {
            SectionBox("Errores semanticos (${r.semanticErrors.size})", r.semanticErrors.joinToString("\n"), Amarillo)
        }

        if (r.output.isNotEmpty()) {
            SectionBox("Salida del programa", r.output.joinToString("\n"), Verde)
        } else if (r.success) {
            Text("El programa corrio sin imprimir nada.", color = Gris, fontSize = 12.sp)
        }

        // AST leido desde el archivo JSON que exporto Rascal
        if (r.astArchivo.isNotBlank() || r.astEstadisticas.isNotBlank()) {
            Column(verticalArrangement = Arrangement.spacedBy(6.dp)) {
                Row(
                    verticalAlignment = Alignment.CenterVertically,
                    horizontalArrangement = Arrangement.spacedBy(8.dp)
                ) {
                    Text("AST (leido desde el JSON)", color = Azul, fontSize = 13.sp)
                    if (r.astArchivo.isNotBlank() && Desktop.isDesktopSupported()) {
                        TextButton(onClick = {
                            try { Desktop.getDesktop().open(File(r.astArchivo)) } catch (_: Exception) { }
                        }) { Text("Abrir .ast.json", color = Azul, fontSize = 12.sp) }
                    }
                }
                if (r.astArchivo.isNotBlank())
                    Text(r.astArchivo, color = Gris, fontFamily = FontFamily.Monospace, fontSize = 11.sp)
                if (r.astEstadisticas.isNotBlank())
                    Text(r.astEstadisticas, color = Gris, fontFamily = FontFamily.Monospace, fontSize = 12.sp)
                if (r.astArbol.isNotBlank())
                    SectionBox("Arbol", r.astArbol, Azul, alto = 320.dp)
            }
        }
    }
}

// Chip de estado: OK (verde), FAIL (rojo) o — (no se evaluo)
@Composable
private fun StatusChip(etiqueta: String, estado: Estado) {
    val (color, texto) = when (estado) {
        Estado.OK -> Verde to "OK"
        Estado.FAIL -> Rojo to "FAIL"
        Estado.NO_EVALUADO -> Gris to "—"
    }
    Box(
        modifier = Modifier
            .background(color.copy(alpha = 0.2f), RoundedCornerShape(4.dp))
            .padding(horizontal = 10.dp, vertical = 4.dp)
    ) {
        Text("$etiqueta: $texto", color = color, fontSize = 12.sp)
    }
}

// Caja con titulo y contenido con scroll; el texto se puede seleccionar y copiar
@Composable
private fun SectionBox(titulo: String, contenido: String, color: Color, alto: Dp = 200.dp) {
    Column(verticalArrangement = Arrangement.spacedBy(4.dp)) {
        Text(titulo, color = color, fontSize = 13.sp)
        Box(
            modifier = Modifier
                .fillMaxWidth()
                .background(color.copy(alpha = 0.07f), RoundedCornerShape(4.dp))
                .heightIn(max = alto)
                .verticalScroll(rememberScrollState())
                .padding(10.dp)
        ) {
            SelectionContainer {
                Text(contenido, color = Texto, fontFamily = FontFamily.Monospace, fontSize = 13.sp)
            }
        }
    }
}
