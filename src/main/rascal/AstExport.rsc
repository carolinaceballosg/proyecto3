module AstExport

import AST;
import Parser;
import Imploder;
import IO;
import List;
import String;
import Node;

tuple[list[str] modulos, str resumen, loc astJson] analizarAST(str fuente, loc archivo) {
  Programa p = convertir(parsear(fuente));
  loc destino = exportarAST(p, archivo);
  return <modulos(p), resumen(p), destino>;
}

loc exportarAST(Programa p, loc archivo) {
  loc destino = archivo.parent + (replaceLast(archivo.file, ".ol", "") + ".ast.json");
  writeFile(destino, aJSON(p));
  return destino;
}

str aJSON(value v) {
  switch (v) {
    case str s: return "\"<escJSON(s)>\"";
    case int i: return "<i>";
    case bool b: return "<b>";
    case list[value] xs: return "[<intercalate(",", [aJSON(x) | x <- xs])>]";
    case node n: return "{\"tipo\":\"<getName(n)>\",\"hijos\":[<intercalate(",", [aJSON(h) | h <- getChildren(n)])>]}";
  }
  return "\"<escJSON("<v>")>\"";
}

str escJSON(str s) =
  replaceAll(replaceAll(replaceAll(replaceAll(replaceAll(
    s, "\\", "\\\\"), "\"", "\\\""), "\n", "\\n"), "\r", "\\r"), "\t", "\\t");

list[str] modulos(Programa p) {
  list[str] r = [];
  if (modulo(list[Declaration] ds, main(bloque(list[Statement] ss))) := p) {
    // metodos asignados desde afuera: Clase.metodo = method(...)
    map[str, list[str]] asignados = ();
    for (asignMetodo(asigna(rutaClase(str cl, list[str] ms), list[Param] ps, list[Type] rt, _)) <- ds) {
      asignados[cl] = (asignados[cl] ? []) + ["<last(ms)>(<paramsStr(ps)>)<retStr(rt)> [asignado]"];
    }

    for (objeto(objeto(str n, list[GenericParams] gs, list[Heritage] hs, list[ObjectParams] ops, list[ObjectBody] bs)) <- ds) {
      str linea = "object <n>";
      for (genericos(list[GenericSingleParam] g) <- gs) {
        linea += "[<intercalate(", ", ["<m><x>" | generico(str m, str x) <- g])>]";
      }
      for (params(list[Param] lp) <- ops) linea += "(<paramsStr(lp)>)";
      for (herencia(str padre) <- hs) linea += " extends <padre>";

      list[str] atributos = [x | cuerpo(cs) <- bs, atributo(attr(_, str x, _, _)) <- cs];
      list[str] metodos = [(ov ? "override " : "") + "<m>(<paramsStr(lp)>)<retStr(rt)>"
                          | cuerpo(cs) <- bs, metodo(metodo(bool ov, str m, list[Param] lp, list[Type] rt, _)) <- cs]
                          + (asignados[n] ? []);

      if (atributos != []) linea += "  |  atributos: <intercalate(", ", atributos)>";
      if (metodos != []) linea += "  |  metodos: <intercalate(", ", metodos)>";
      r += [linea];
    }
    r += ["method main  |  <size(ss)> sentencias"];
  }
  return r;
}

str resumen(Programa p) {
  if (modulo(list[Declaration] ds, main(bloque(list[Statement] ss))) := p) {
    int nObj = size([1 | objeto(_) <- ds]);
    int nAsig = size([1 | asignMetodo(_) <- ds]);
    int nHer = size([1 | objeto(objeto(_, _, [_, *_], _, _)) <- ds]);
    int nGen = size([1 | objeto(objeto(_, [_, *_], _, _, _)) <- ds]);
    return "<nObj> objects (<nHer> con extends, <nGen> genericos), <nAsig> metodos asignados, main con <size(ss)> sentencias";
  }
  return "";
}

str paramsStr(list[Param] ps) =
  intercalate(", ", [(m == "" ? "" : m + " ") + "<x>: <tipoStr(t)>" | param(str m, str x, Type t) <- ps]);

str retStr([Type t]) = ": <tipoStr(t)>";
default str retStr(list[Type] _) = "";

str tipoStr(tipo(str n, [])) = n;
str tipoStr(tipo(str n, [tipos(list[Type] ts), *_])) = "<n>[<intercalate(", ", [tipoStr(t) | t <- ts])>]";
str tipoStr(funcion(str n, list[TypeList] tl, Type r)) = "<tipoStr(tipo(n, tl))> -\> <tipoStr(r)>";
default str tipoStr(Type _) = "?";
