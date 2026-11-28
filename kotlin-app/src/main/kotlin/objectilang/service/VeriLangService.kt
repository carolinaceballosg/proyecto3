package objectilang.service

import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.withContext
import kotlinx.serialization.json.Json
import kotlinx.serialization.json.JsonArray
import kotlinx.serialization.json.JsonElement
import kotlinx.serialization.json.JsonObject
import kotlinx.serialization.json.JsonPrimitive
import kotlinx.serialization.json.contentOrNull
import kotlinx.serialization.json.jsonPrimitive
import objectilang.model.RunResult
import java.io.File
import java.net.URI
import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit

/**
 * Servicio que conecta la app de Kotlin con Objectilang en Rascal.
 *
 * 1. Ejecuta Rascal como subproceso:
 *      java -jar rascal-shell-stable.jar Runner <archivo.ol>
 *    desde la raiz del proyecto (donde estan el jar y el pom.xml, para que Rascal
 *    encuentre src/main/rascal y TypePal).
 * 2. Lee el JSON que imprime Runner.rsc y lo convierte en RunResult.
 * 3. Abre el archivo <archivo>.ast.json (el AST exportado por AstExport.rsc) y saca
 *    de ahi la estructura del arbol y estadisticas para mostrarlas en la ventana.
 *
 * Estructura esperada:
 *   proyecto3/
 *   ├── rascal-shell-stable.jar
 *   ├── pom.xml
 *   ├── src/main/rascal/Runner.rsc   (y el resto de modulos)
 *   ├── instance/                    (archivos .ol)
 *   └── kotlin-app/                  (esta app)
 */
class VeriLangService {

    private val json = Json { ignoreUnknownKeys = true; isLenient = true }

    // Modulo de Rascal que hace de puente (src/main/rascal/Runner.rsc)
    private val moduloRascal = "Runner"

    // Lineas maximas del arbol del AST que se muestran en la ventana
    private val limiteArbol = 600

    // Sube desde la carpeta actual (kotlin-app/) hasta encontrar el jar de Rascal
    val projectRoot: File by lazy {
        var dir: File? = File(System.getProperty("user.dir")).absoluteFile
        while (dir != null) {
            if (dir.resolve("rascal-shell-stable.jar").exists()) return@lazy dir
            dir = dir.parentFile
        }
        File(System.getProperty("user.dir")).absoluteFile.parentFile ?: File(".").absoluteFile
    }

    private val rascalJar: File get() = projectRoot.resolve("rascal-shell-stable.jar")

    // Corre en un hilo de I/O para no congelar la interfaz
    suspend fun run(filePath: String): RunResult = withContext(Dispatchers.IO) {
        val t0 = System.currentTimeMillis()
        fun ms() = System.currentTimeMillis() - t0

        try {
            val archivo = File(filePath.trim().removeSurrounding("\"")).absoluteFile
            if (!archivo.exists()) {
                return@withContext RunResult(module = archivo.name, error = "El archivo no existe: ${archivo.path}", tiempoMs = ms())
            }

            println("[VeriLangService] archivo : ${archivo.path}")
            println("[VeriLangService] proyecto: ${projectRoot.path}")

            val salida = ejecutarRascal(archivo)
            val jsonStr = extraerJson(salida)
                ?: return@withContext RunResult(module = archivo.name, error = "Rascal no produjo un JSON valido:\n$salida", tiempoMs = ms())

            val resultado = json.decodeFromString<RunResult>(jsonStr)
            leerAst(resultado).copy(tiempoMs = ms())
        } catch (e: Exception) {
            e.printStackTrace()
            RunResult(error = e.message ?: "Error desconocido", tiempoMs = ms())
        }
    }

    // ---------- Rascal ----------

    private fun ejecutarRascal(archivo: File): String {
        if (!rascalJar.exists())
            throw RuntimeException("No se encontro rascal-shell-stable.jar en ${projectRoot.path}")

        val cmd = listOf(
            "java", "-Dfile.encoding=UTF-8",
            "-jar", rascalJar.absolutePath,
            moduloRascal,
            archivo.absolutePath
        )

        val proceso = ProcessBuilder(cmd)
            .directory(projectRoot)          // aqui esta el pom.xml: Rascal encuentra src/ y TypePal
            .redirectErrorStream(false)
            .start()
        proceso.outputStream.close()

        // stdout y stderr en hilos separados para que el proceso no se bloquee
        val hilos = Executors.newFixedThreadPool(2)
        try {
            val out = hilos.submit<String> { proceso.inputStream.bufferedReader(Charsets.UTF_8).readText() }
            val err = hilos.submit<String> { proceso.errorStream.bufferedReader(Charsets.UTF_8).readText() }

            if (!proceso.waitFor(180, TimeUnit.SECONDS)) {
                proceso.destroyForcibly()
                throw RuntimeException("Rascal tardo mas de 180 s y se detuvo")
            }

            val stdout = out.get()
            val stderr = err.get()
            if (stderr.isNotBlank()) println("[VeriLangService] stderr:\n$stderr")

            // Si Rascal se cayo antes de imprimir el JSON, se muestra su error tal cual
            if (proceso.exitValue() != 0 && extraerJson(stdout) == null)
                throw RuntimeException("Rascal termino con error (codigo ${proceso.exitValue()}):\n${stderr.ifBlank { stdout }}")

            return stdout
        } finally {
            hilos.shutdownNow()
        }
    }

    // Busca en la salida de Rascal el objeto JSON que tiene la clave "success"
    // (antes vienen las lineas [INFO] del pom.xml)
    private fun extraerJson(salida: String): String? {
        val limpia = salida
            .replace(Regex("\\x1b\\[[^a-zA-Z]*[a-zA-Z]"), "")
            .replace(Regex("\\x1b[^\\[\\x1b]"), "")

        var inicio = 0
        while (inicio < limpia.length) {
            val llave = limpia.indexOf('{', inicio)
            if (llave == -1) break
            var nivel = 0; var enTexto = false; var escape = false; var fin = -1
            for (i in llave until limpia.length) {
                val c = limpia[i]
                if (escape) { escape = false; continue }
                if (c == '\\' && enTexto) { escape = true; continue }
                if (c == '"') { enTexto = !enTexto; continue }
                if (!enTexto) {
                    if (c == '{') nivel++
                    else if (c == '}') { nivel--; if (nivel == 0) { fin = i; break } }
                }
            }
            if (fin != -1) {
                val candidato = limpia.substring(llave, fin + 1)
                try {
                    val e = Json.parseToJsonElement(candidato)
                    if (e is JsonObject && e.containsKey("success")) return candidato
                } catch (_: Exception) { }
            }
            inicio = llave + 1
        }
        return null
    }

    // ---------- AST exportado (<archivo>.ast.json) ----------

    private fun leerAst(r: RunResult): RunResult {
        if (r.astJson.isBlank()) return r
        return try {
            val archivoAst = archivoDesdeLoc(r.astJson)
                ?: return r.copy(astEstadisticas = "Ubicacion del AST no reconocida: ${r.astJson}")
            if (!archivoAst.exists())
                return r.copy(astEstadisticas = "No se encontro el AST en ${archivoAst.path}")

            val raiz = json.parseToJsonElement(archivoAst.readText(Charsets.UTF_8))

            val conteo = mutableMapOf<String, Int>()
            contar(raiz, conteo)
            val total = conteo.values.sum()
            val masComunes = conteo.entries.sortedByDescending { it.value }.take(8)
                .joinToString(", ") { "${it.key}: ${it.value}" }

            val lineas = mutableListOf<String>()
            esquema(raiz, 0, lineas)
            if (lineas.size >= limiteArbol) lineas += "... (arbol recortado a $limiteArbol lineas)"

            r.copy(
                astArchivo = archivoAst.path,
                astEstadisticas = "$total nodos  |  $masComunes",
                astArbol = lineas.joinToString("\n")
            )
        } catch (e: Exception) {
            r.copy(astEstadisticas = "No se pudo leer el AST: ${e.message}")
        }
    }

    // Rascal entrega la ubicacion como "file:///C:/..." o, si la ruta era relativa, "cwd:///..."
    private fun archivoDesdeLoc(loc: String): File? = when {
        loc.startsWith("file:") -> File(URI(loc))
        loc.startsWith("cwd:///") -> projectRoot.resolve(loc.removePrefix("cwd:///"))
        else -> null
    }

    // Cuenta cuantos nodos hay de cada constructor (objeto, metodo, nuevo, llamada...)
    private fun contar(e: JsonElement, conteo: MutableMap<String, Int>) {
        when (e) {
            is JsonObject -> {
                val tipo = e["tipo"]?.jsonPrimitive?.contentOrNull
                if (tipo != null) conteo[tipo] = (conteo[tipo] ?: 0) + 1
                e["hijos"]?.let { contar(it, conteo) }
            }
            is JsonArray -> e.forEach { contar(it, conteo) }
            else -> { }
        }
    }

    // Dibuja el AST con sangria: cada nodo en una linea, con sus valores (nombres, numeros) al lado
    private fun esquema(e: JsonElement, nivel: Int, out: MutableList<String>) {
        if (out.size >= limiteArbol) return
        when (e) {
            is JsonObject -> {
                val tipo = e["tipo"]?.jsonPrimitive?.contentOrNull ?: "?"
                val hijos = (e["hijos"] as? JsonArray) ?: JsonArray(emptyList())
                val valores = hijos.filterIsInstance<JsonPrimitive>()
                    .map { if (it.isString) "\"${it.content}\"" else it.content }
                out += "  ".repeat(nivel) + tipo + (if (valores.isEmpty()) "" else " " + valores.joinToString(" "))
                hijos.filter { it !is JsonPrimitive }.forEach { esquema(it, nivel + 1, out) }
            }
            is JsonArray -> e.forEach { esquema(it, nivel, out) }
            is JsonPrimitive -> out += "  ".repeat(nivel) + e.content
        }
    }
}
