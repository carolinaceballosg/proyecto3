package objectilang.model

import kotlinx.serialization.Serializable
import kotlinx.serialization.Transient

/**
 * Resultado de correr un archivo Objectilang.
 *
 * Los campos serializables vienen del JSON que imprime Runner.rsc en Rascal;
 * sus nombres deben coincidir EXACTAMENTE con las claves de jsonResult(...) en Runner.rsc.
 *
 * Los campos @Transient no vienen de Rascal: los llena VeriLangService despues de
 * abrir el archivo <programa>.ast.json que genero AstExport.rsc.
 */
@Serializable
data class RunResult(
    val success: Boolean = false,
    val module: String = "",                         // nombre del archivo .ol
    val parseOk: Boolean = false,
    val typeCheckOk: Boolean = false,
    val semanticOk: Boolean = false,
    val typeErrors: List<String> = emptyList(),
    val semanticErrors: List<String> = emptyList(),
    val output: List<String> = emptyList(),          // lo que imprimio el programa
    val error: String = "",                          // error del parser, del checker o de ejecucion
    val modulos: List<String> = emptyList(),         // los object del archivo y el main
    val resumen: String = "",
    val astJson: String = "",                        // ubicacion del AST exportado (loc de Rascal)

    @Transient val astArchivo: String = "",
    @Transient val astEstadisticas: String = "",
    @Transient val astArbol: String = "",
    @Transient val tiempoMs: Long = 0
)
