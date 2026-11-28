module Runner
import Syntax;
import Checker;
import Generator;
import AstExport;
import ParseTree;
import Message;
import IO;
import List;
import String;

void main(list[str] args) {
  if (isEmpty(args)) {
    println(jsonResult(err = "Uso: java -jar rascal-shell-stable.jar Runner \<archivo.ol\>"));
    return;
  }

  loc archivo = aLoc(args[0]);
  str nombre = archivo.file;

  // 0. Leer el archivo
  str fuente = "";
  try {
    fuente = readFile(archivo);
  } catch e: {
    println(jsonResult(archivo = nombre, err = "No se pudo leer el archivo <archivo>: <e>"));
    return;
  }

  // 1. Parser
  Tree arbol;
  try {
    arbol = parse(#start[Module], fuente, archivo);
  } catch ParseError(loc at): {
    println(jsonResult(archivo = nombre, err = errorDeParser(at, fuente)));
    return;
  } catch e: {
    println(jsonResult(archivo = nombre, err = "Error de parsing: <e>"));
    return;
  }

  // 2. AST -> JSON y lista de modulos
  list[str] listaMods = [];
  str textoResumen = "";
  str rutaAST = "";
  try {
    tuple[list[str] modulos, str resumen, loc astJson] a = analizarAST(fuente, archivo);
    listaMods = a.modulos;
    textoResumen = a.resumen;
    rutaAST = a.astJson.uri;
  } catch e: {
    println(jsonResult(archivo = nombre, parseOk = true, err = "Error construyendo el AST: <e>"));
    return;
  }

  list[Message] msgs = [];
  try {
    msgs = getMessages(objectilangTModel(arbol));
  } catch e: {
    println(jsonResult(archivo = nombre, parseOk = true, mods = listaMods, res = textoResumen, ast = rutaAST,
                       err = "El checker fallo: <e>"));
    return;
  }
  list[Message] errores = sort([m | m <- msgs, m is error], bool (Message x, Message y) { return lineaDe(x.at) < lineaDe(y.at); });
  list[str] semanticos = ["linea <lineaDe(m.at)>: <m.msg>" | m <- errores, esSemantico(m.msg)];
  list[str] deTipos    = ["linea <lineaDe(m.at)>: <m.msg>" | m <- errores, !esSemantico(m.msg)];
  bool tiposOk = deTipos == [];
  bool semOk = semanticos == [];

  if (!(tiposOk && semOk)) {
    println(jsonResult(archivo = nombre, parseOk = true, typeCheckOk = tiposOk, semanticOk = semOk,
                       typeErrors = deTipos, semanticErrors = semanticos,
                       mods = listaMods, res = textoResumen, ast = rutaAST,
                       err = "El programa no se ejecuto porque tiene <size(errores)> error(es)"));
    return;
  }

  list[str] lineas = [];
  try {
    iniciarCaptura();
    generar(archivo);
    lineas = terminarCaptura();
  } catch str msg: {
    lineas = terminarCaptura();
    println(jsonResult(archivo = nombre, parseOk = true, typeCheckOk = true, semanticOk = true, output = lineas,
                       mods = listaMods, res = textoResumen, ast = rutaAST, err = "Error en ejecucion: <msg>"));
    return;
  } catch e: {
    lineas = terminarCaptura();
    println(jsonResult(archivo = nombre, parseOk = true, typeCheckOk = true, semanticOk = true, output = lineas,
                       mods = listaMods, res = textoResumen, ast = rutaAST, err = "Error en ejecucion: <e>"));
    return;
  }

  println(jsonResult(archivo = nombre, success = true, parseOk = true, typeCheckOk = true, semanticOk = true,
                     output = lineas, mods = listaMods, res = textoResumen, ast = rutaAST));
}

loc aLoc(str ruta) {
  str p = replaceAll(trim(ruta), "\\", "/");
  if (/^[a-zA-Z]:\// := p) return |file:///| + p;
  if (startsWith(p, "/")) return |file:///| + substring(p, 1);
  return |cwd:///| + p;
}

bool esSemantico(str msg) =
  any(k <- ["ndefined", "Double declaration", "override", "es val", "no existe"], contains(msg, k));

int lineaDe(loc l) {
  try {
    return l.begin.line;
  } catch: {
    return 0;
  }
}

str errorDeParser(loc at, str fuente) {
  try {
    int l = at.begin.line;
    int c = at.begin.column;
    list[str] lineasFuente = split("\n", fuente);
    str codigo = (l - 1 < size(lineasFuente)) ? trim(lineasFuente[l - 1]) : "";
    return "Error de sintaxis en la linea <l>, columna <c + 1>: <codigo>\nRascal: ParseError(<at>)";
  } catch: {
    return "Error de sintaxis. Rascal: ParseError(<at>)";
  }
}

str esc(str s) =
  replaceAll(replaceAll(replaceAll(replaceAll(replaceAll(
    s, "\\", "\\\\"), "\"", "\\\""), "\n", "\\n"), "\r", "\\r"), "\t", "\\t");

str jsonArr(list[str] items) = "[<intercalate(",", ["\"<esc(i)>\"" | i <- items])>]";

str jsonResult(str archivo = "", bool success = false, bool parseOk = false, bool typeCheckOk = false,
               bool semanticOk = false, list[str] typeErrors = [], list[str] semanticErrors = [],
               list[str] output = [], str err = "", list[str] mods = [], str res = "", str ast = "")
  = "{\"success\":<success>,"
  + "\"module\":\"<esc(archivo)>\","
  + "\"parseOk\":<parseOk>,"
  + "\"typeCheckOk\":<typeCheckOk>,"
  + "\"semanticOk\":<semanticOk>,"
  + "\"typeErrors\":<jsonArr(typeErrors)>,"
  + "\"semanticErrors\":<jsonArr(semanticErrors)>,"
  + "\"output\":<jsonArr(output)>,"
  + "\"error\":\"<esc(err)>\","
  + "\"modulos\":<jsonArr(mods)>,"
  + "\"resumen\":\"<esc(res)>\","
  + "\"astJson\":\"<esc(ast)>\"}";
