module Checker

extend analysis::typepal::TypePal;
import Syntax;
import ParseTree;
import IO;
import Message;
import String;

data AType
  = tipoInt()
  | tipoBool()
  | tipoString()
  | tipoChar()
  | tipoLista(AType elemento)
  | tipoClase(str nombre)
  | tipoGen(str nombre, list[AType] args)     // clase con tipos genericos: Caja[Int], Transformer[Animal, Food]
  | tipoGenerico(str nombre)
  | tipoDesconocido()
  | tipoFirma(list[AType] params, AType retorno)
  ;

data PathRole = extendsPath();

data IdRole
  = claseId()
  | valId()
  | varId()
  | paramId()
  | metodoId()
  | genericoId()
  | firmaId()
  ;

str prettyAType(tipoInt()) = "Int";
str prettyAType(tipoBool()) = "Boolean";
str prettyAType(tipoString()) = "String";
str prettyAType(tipoChar()) = "Char";
str prettyAType(tipoLista(AType e)) = "List[<prettyAType(e)>]";
str prettyAType(tipoClase(str n)) = n;
str prettyAType(tipoGen(str n, list[AType] ts)) {
  str r = "";
  for (t <- ts) r += (r == "" ? "" : ", ") + prettyAType(t);
  return "<n>[<r>]";
}
str prettyAType(tipoGenerico(str n)) = n;
str prettyAType(tipoDesconocido()) = "?";

map[str, AType] basicos = (
  "Int": tipoInt(), "Integer": tipoInt(),
  "Boolean": tipoBool(), "Bool": tipoBool(),
  "String": tipoString(),
  "Char": tipoChar()
);

set[IdRole] rolesValor = {valId(), varId(), paramId(), metodoId()};

map[str, str] padres = ();
map[str, str] calcularPadres(Tree pt)
  = ("<n>" : "<p>"
    | /(ObjectCreation) `object <ClassName n> <GenericParams? g> extends <ClassName p> <ObjectParams? ps> <ObjectBody? b>` := pt);

map[str, ClassName] arbolPadre = ();

map[str, Tree] declClases = ();
map[str, Tree] calcularDeclClases(Tree pt)
  = ("<n>" : oc
    | /oc:(ObjectCreation) `object <ClassName n> <GenericParams? g> <Heritage? h> <ObjectParams? ps> <ObjectBody? b>` := pt);

bool listaInterna() = "List" notin declClases;

list[Type] tipoAnotado(Tree t) {
  if (appl(_, list[Tree] hijos) := t) {
    for (appl(regular(\opt(_)), [appl(_, list[Tree] partes)]) <- hijos, Type ty <- partes) return [ty];
  }
  return [];
}

// Firmas: tipos de los parametros + tipo de retorno. Se guardan como "metodo$firma"
// y "$constructor", nombres que el programador no puede escribir.

list[Type] tiposDeParams(Tree t) {
  if (appl(_, list[Tree] hijos) := t) {
    return [ty | appl(regular(_), list[Tree] elems) <- hijos, Param pa <- elems, appl(_, list[Tree] ps) := pa, Type ty <- ps];
  }
  return [];
}

DefInfo firma(list[Type] ps, list[Type] ret)
  = defType([*ps, *ret], AType (Solver s) {
      return tipoFirma([s.getType(p) | p <- ps], ret == [] ? tipoDesconocido() : s.getType(ret[0]));
    });

loc raiz = |unknown:///|;

// Busca una firma en la clase cl o en sus ancestros
AType firmaEn(str cl, str clave, Solver s) {
  int pasos = 0;
  while (cl != "" && pasos < 100) {
    for (<str id, AType f> <- s.getAllDefinedInType(tipoClase(cl), raiz, {firmaId()}), id == clave) return f;
    cl = padres[cl] ? "";
    pasos += 1;
  }
  return tipoDesconocido();
}

// Cantidad y tipo de los argumentos
void comparar(Tree current, str m, list[AType] ps, list[Expression] args, Solver s) {
  if (size(ps) != size(args)) {
    s.report(error(current, "%v espera %v argumentos, pero recibio %v", m, size(ps), size(args)));
    return;
  }
  // report se detiene en el primer error: juntamos todos y los reportamos juntos
  list[FailMessage] errores = [];
  for (int i <- [0..size(args)]) {
    if (!esSubtipo(s.getType(args[i]), ps[i])) {
      errores += [error(args[i], "El argumento %v de %v debe ser de tipo %t, pero es %t", i + 1, m, ps[i], args[i])];
    }
  }
  s.reports(errores);
}

// x.m(args): busca la firma de m en la clase de x
void revisarLlamadaEn(Tree current, Tree receptor, str m, list[Expression] args, Collector c) {
  c.require("argumentos de <m>", current, [receptor, *args], void (Solver s) {
    str cl = nombreDeClase(s.getType(receptor));
    if (cl != "", tipoFirma(list[AType] ps, _) := firmaEn(cl, "<m>$firma", s)) {
      comparar(current, m, ps, args, s);
    }
  });
}

// m(args) dentro de una clase: busca la firma desde el scope actual (incluye lo heredado)
void revisarLlamadaPropia(Tree current, str m, list[Expression] args, Collector c) {
  loc ambito = c.getScope();
  c.require("argumentos de <m>", current, args, void (Solver s) {
    for (d <- s.getDefinitions("<m>$firma", ambito, {firmaId()})) {
      if (tipoFirma(list[AType] ps, _) := s.getType(d.defined)) comparar(current, m, ps, args, s);
      return;
    }
  });
}

// new C(args): compara con los parametros de C (o del primer ancestro que los tenga)
void revisarConstructor(Tree current, ClassName n, list[Expression] args, Collector c) {
  str cl = "<n>";
  if (cl in basicos || (cl == "List" && listaInterna()) || cl notin declClases) return;
  c.require("constructor de <cl>", current, args, void (Solver s) {
    list[AType] ps = [];
    if (tipoFirma(list[AType] x, _) := firmaEn(cl, "$constructor", s)) ps = x;
    comparar(current, "new <cl>", ps, args, s);
  });
}

map[str, list[str]] varianzas = ();

map[str, list[str]] calcularVarianzas(Tree pt) {
  map[str, list[str]] r = ();
  for (/(ObjectCreation) `object <ClassName n> <GenericParams? g> <Heritage? h> <ObjectParams? ps> <ObjectBody? b>` := pt) {
    r["<n>"] = [];
    if (appl(_, [GenericParams gps]) := g, (GenericParams) `[ <{GenericSingleParam ","}+ ls> ]` := gps) {
      r["<n>"] = [startsWith("<gp>", "+") ? "+" : (startsWith("<gp>", "-") ? "-" : "") | GenericSingleParam gp <- ls];
    }
  }
  return r;
}

// Regla: la cantidad de tipos genericos debe coincidir con la definicion de la clase
void revisarCantidad(ClassName n, int k, Collector c) {
  str cl = "<n>";
  if (cl in varianzas && size(varianzas[cl]) != k) {
    c.report(error(n, "%v espera %v tipos genericos, pero recibio %v", cl, size(varianzas[cl]), k));
  }
}

// Una clase generica usada como tipo sin corchetes (val t: Transformer = ...) tambien es error.
// En new si se permite omitirlos (new List(new Dog) del Snippet 1): ahi los tipos se infieren.
void revisarSinCorchetes(ClassName n, Collector c) {
  str cl = "<n>";
  if (cl in varianzas && size(varianzas[cl]) > 0) {
    c.report(error(n, "%v espera %v tipos genericos, pero recibio 0", cl, size(varianzas[cl])));
  }
}

void revisarCantidadLista(ClassName n, int k, Collector c) {
  if (k != 1) c.report(error(n, "List espera 1 tipo, pero recibio %v", k));
}

list[Tree] valoresDelBloque(Block b) {
  list[Statement] ss = [];
  if ((Block) `{ <Statement* xs> }` := b) ss = [s | Statement s <- xs];
  if (ss == []) return [];
  Statement ultima = ss[size(ss) - 1];

  if ((Statement) `<NewSimple ns>` := ultima) return [ns];
  if ((Statement) `<NewExpr ne> <StmtSuffix* sufs>` := ultima, [x | StmtSuffix x <- sufs] == []) return [ne];
  if ((Statement) `<PathName pn>` := ultima) return ultimoId(pn);
  if ((Statement) `<CallStmt cs>` := ultima,
      (CallStmt) `<PathName pn> ( <{Expression ","}* args> ) <StmtSuffix* sufs>` := cs,
      [x | StmtSuffix x <- sufs] == []) return ultimoId(pn);
  if ((Statement) `<IfExpr ie>` := ultima,
      (IfExpr) `if <BoolExpr cond> then <IfBranch a> else <IfBranch b2>` := ie) {
    return [e | IfBranch r <- [a, b2], (IfBranch) `<Expression e>` := r];
  }
  return [];
}

list[Tree] ultimoId(PathName pn) {
  if ((PathName) `<{Identifier "."}+ ids>` := pn) {
    list[Identifier] partes = [i | Identifier i <- ids];
    if ("getClass" in ["<i>" | i <- partes]) return [];
    return [partes[size(partes) - 1]];
  }
  return [];
}

void revisarRetornoBloque(str m, Block b, Type t, Collector c) {
  for (Tree v <- valoresDelBloque(b)) {
    c.requireSubType(v, t, error(v, "El metodo %v debe devolver %t, pero su bloque termina en un valor de tipo %t", m, t, v));
  }
}

// Nombre del metodo en una asignacion: Clase.metodo = method ...
str nombreAsignado(MethodAssignment ma) {
  for (/(MethodPath) `<ClassName cl> . <{Identifier "."}+ ids>` := ma) {
    list[Identifier] partes = [i | Identifier i <- ids];
    return "<partes[size(partes) - 1]>";
  }
  return "metodo";
}

map[str, set[str]] metodosDe = ();

str nombreMetodo(MethodDecl md) {
  if (appl(_, list[Tree] hs) := md, Tree h <- hs, Identifier n := h) return "<n>";
  return "";
}

list[MethodDecl] metodosDirectos(Tree cuerpoOpt) {
  if (appl(_, [ObjectBody ob]) := cuerpoOpt, (ObjectBody) `{ <ObjectContent* cs> }` := ob) {
    return [md | ObjectContent oc <- cs, (ObjectContent) `<MethodDecl md>` := oc];
  }
  return [];
}

map[str, set[str]] calcularMetodos(Tree pt) {
  map[str, set[str]] r = ();
  for (/(ObjectCreation) `object <ClassName n> <GenericParams? g> <Heritage? h> <ObjectParams? ps> <ObjectBody? b>` := pt) {
    r["<n>"] = {nombreMetodo(md) | md <- metodosDirectos(b)};
  }
  for (/(MethodPath) `<ClassName cl> . <Identifier m>` := pt) {
    r["<cl>"] = (r["<cl>"] ? {}) + {"<m>"};
  }
  return r;
}

bool metodoEnAncestros(str cl, str m) {
  int pasos = 0;
  while (cl != "" && pasos < 100) {
    if (m in (metodosDe[cl] ? {})) return true;
    cl = padres[cl] ? "";
    pasos += 1;
  }
  return false;
}

// override solo si el padre tiene el metodo; y si el padre lo tiene, hay que usar override
void revisarOverrides(Tree cuerpoOpt, str padre, Collector c) {
  for (MethodDecl md <- metodosDirectos(cuerpoOpt)) {
    str m = nombreMetodo(md);
    bool esOverride = startsWith("<md>", "override");
    bool enPadre = padre != "" && metodoEnAncestros(padre, m);
    if (esOverride && !enPadre) c.report(error(md, "override de %v, pero ninguna clase padre tiene ese metodo", m));
    if (!esOverride && enPadre) c.report(error(md, "%v ya existe en una clase padre: debe usar override", m));
  }
}

DefInfo tipoDeRetorno(Tree decl) {
  if ([Type t] := tipoAnotado(decl)) return defType(t);
  return defType(tipoDesconocido());
}

tuple[list[str] typeNames, set[IdRole] idRoles] nombresDeTipo(tipoClase(str n)) = <[n], {claseId()}>;
tuple[list[str] typeNames, set[IdRole] idRoles] nombresDeTipo(tipoGen(str n, _)) = <[n], {claseId()}>;

str nombreDeClase(tipoClase(str n)) = n;
str nombreDeClase(tipoGen(str n, _)) = n;
default str nombreDeClase(AType _) = "";
default tuple[list[str] typeNames, set[IdRole] idRoles] nombresDeTipo(AType t) = <[], {}>;

AType tipoSinNombre(AType contenedor, Tree selector, loc scope, Solver s) {
  str m = "<selector>";
  if (tipoLista(AType el) := contenedor) {
    if (m == "size") return tipoInt();
    if (m in {"isEmpty", "contains"}) return tipoBool();
    if (m in {"get", "head"}) return el;
    if (m in {"tail", "add"}) return contenedor;
    s.report(error(selector, "Las listas no tienen el metodo %v", m));
    return tipoDesconocido();
  }
  if (contenedor == tipoString()) {
    if (m == "length") return tipoInt();
    if (m == "getSimpleName") return tipoString();
  }
  if (contenedor in {tipoInt(), tipoBool(), tipoChar(), tipoString()}) {
    s.report(error(selector, "El tipo %t no tiene el miembro %v", contenedor, m));
  }
  return tipoDesconocido();
}
map[str, ClassName] calcularArbolPadre(Tree pt)
  = ("<n>" : p
    | /(ObjectCreation) `object <ClassName n> <GenericParams? g> extends <ClassName p> <ObjectParams? ps> <ObjectBody? b>` := pt);

void conectarAncestros(ClassName n, Collector c) {
  c.addPathToDef(n, {claseId()}, extendsPath());
  str ancestro = "<n>";
  int pasos = 0;
  while (ancestro in arbolPadre && pasos < 100) {
    c.addPathToDef(arbolPadre[ancestro], {claseId()}, extendsPath());
    ancestro = "<arbolPadre[ancestro]>";
    pasos += 1;
  }
}

bool esSubclase(str hija, str madre) {
  int pasos = 0;
  while (hija != madre) {
    if (hija notin padres || pasos > 100) return false;
    hija = padres[hija];
    pasos += 1;
  }
  return true;
}

bool esSubtipo(AType a, AType b) {
  if (a == b) return true;
  if (overloadedAType(_) := a || overloadedAType(_) := b) return true;   // metodo redefinido con override
  if (tipoDesconocido() := a || tipoDesconocido() := b) return true;
  if (tipoGenerico(_) := a || tipoGenerico(_) := b) return true;
  if (tipoLista(x) := a, tipoLista(y) := b) return esSubtipo(x, y);
  if (tipoClase(x) := a, tipoClase(y) := b) return esSubclase(x, y);
  if (tipoGen(x, xs) := a, tipoGen(y, ys) := b) {
    if (!esSubclase(x, y)) return false;
    if (x != y || size(xs) != size(ys)) return true;
    list[str] vs = varianzas[y] ? [];
    for (int i <- [0..size(xs)]) {
      str v = i < size(vs) ? vs[i] : "";
      if (v == "+" && !esSubtipo(xs[i], ys[i])) return false;                                   // covariante
      if (v == "-" && !esSubtipo(ys[i], xs[i])) return false;                                   // contravariante
      if (v == "" && !(esSubtipo(xs[i], ys[i]) && esSubtipo(ys[i], xs[i]))) return false;      // invariante
    }
    return true;
  }
  if (tipoGen(x, _) := a, tipoClase(y) := b) return esSubclase(x, y);
  if (tipoClase(x) := a, tipoGen(y, _) := b) return esSubclase(x, y);
  return false;
}

bool permitirOverride(set[loc] defs, map[loc, Define] defines)
  = all(loc d <- defs, defines[d].idRole in {metodoId(), firmaId()});

bool omitir(appl(prod(lit(_), _, _), _)) = true;
bool omitir(appl(prod(layouts(_), _, _), _)) = true;
default bool omitir(Tree _) = false;

void collectHijos(Tree t, Collector c) {
  if (appl(_, list[Tree] hijos) := t) {
    for (Tree h <- hijos, !omitir(h)) collect(h, c);
  }
}

void pasar(Tree current, Tree hijo, Collector c) {
  c.fact(current, hijo);
  collect(hijo, c);
}

void collect(start[Module] current, Collector c) {
  if (appl(_, list[Tree] hijos) := current) collect(hijos[1], c);
}

void collect(current: (Module) `<Declaration* ds> <MainMethod m>`, Collector c) {
  raiz = current.src;
  c.enterScope(current);
    collect(ds, m, c);
  c.leaveScope(current);
}

void collect(current: (Block) `{ <Statement* ss> }`, Collector c) {
  c.enterScope(current);
    collect(ss, c);
  c.leaveScope(current);
}

void collect(MainMethod current, Collector c) = collectHijos(current, c);
void collect(ObjectParams current, Collector c) = collectHijos(current, c);
void collect(GenericParams current, Collector c) = collectHijos(current, c);
void collect(ObjectBody current, Collector c) = collectHijos(current, c);
void collect(TypeList current, Collector c) = collectHijos(current, c);
void collect(Statement current, Collector c) = collectHijos(current, c);
void collect(PrintStatement current, Collector c) = collectHijos(current, c);
void collect(current: (CallStmt) `<PathName pn> ( <{Expression ","}* args> ) <StmtSuffix* sufs>`, Collector c) {
  list[Expression] lista = [a | Expression a <- args];
  if ((PathName) `<{Identifier "."}+ ids>` := pn) {
    list[Identifier] partes = [i | Identifier i <- ids];
    str m = "<partes[size(partes) - 1]>";
    if (size(partes) == 1) revisarLlamadaPropia(current, m, lista, c);
    else if (m != "getClass") revisarLlamadaEn(current, partes[size(partes) - 2], m, lista, c);
  }
  collect(pn, args, sufs, c);
}
void collect(StmtSuffix current, Collector c) = collectHijos(current, c);
void collect(IfBranch current, Collector c) = collectHijos(current, c);
void collect(MethodBody current, Collector c) = collectHijos(current, c);
void collect(Declaration current, Collector c) = collectHijos(current, c);

void collect(current: (ObjectCreation) `object <ClassName n> <GenericParams? gs> <Heritage? h> <ObjectParams? ps> <ObjectBody? b>`, Collector c) {
  c.define("<n>", claseId(), current, defType(tipoClase("<n>")));
  str padre = "";
  for (/(Heritage) `extends <ClassName p>` := h) padre = "<p>";
  revisarOverrides(b, padre, c);
  c.enterScope(current);
    for (/(Heritage) `extends <ClassName p>` := h) conectarAncestros(p, c);
    if (appl(_, [ObjectParams op]) := ps) c.define("$constructor", firmaId(), op, firma(tiposDeParams(op), []));
    collect(gs, ps, b, c);
  c.leaveScope(current);
}

void collect(GenericSingleParam current, Collector c) {
  for (/ClassName n := current) c.define("<n>", genericoId(), n, defType(tipoGenerico("<n>")));
  for (/Identifier n := current) c.define("<n>", genericoId(), n, defType(tipoGenerico("<n>")));
}

void collect(current: (Param) `<Identifier n> : <Type t>`, Collector c) = declararParam(n, t, c);
void collect(current: (Param) `val <Identifier n> : <Type t>`, Collector c) = declararParam(n, t, c);
void collect(current: (Param) `var <Identifier n> : <Type t>`, Collector c) = declararParam(n, t, c);

void declararParam(Identifier n, Type t, Collector c) {
  c.define("<n>", paramId(), n, defType(t));
  collect(t, c);
}

void collect(current: (Attribute) `val <Identifier n> : <Type t> = <Expression e>`, Collector c) = declarar(n, valId(), t, e, c);
void collect(current: (Attribute) `var <Identifier n> : <Type t> = <Expression e>`, Collector c) = declarar(n, varId(), t, e, c);
void collect(current: (Attribute) `val <Identifier n> = <Expression e>`, Collector c) = declarar(n, valId(), e, c);
void collect(current: (Attribute) `var <Identifier n> = <Expression e>`, Collector c) = declarar(n, varId(), e, c);

void collect(MethodDecl current, Collector c) {
  if (appl(_, list[Tree] hijos) := current, Tree h <- hijos, Identifier n := h) {
    c.define("<n>", metodoId(), n, tipoDeRetorno(current));
    c.define("<n>$firma", firmaId(), current, firma(tiposDeParams(current), tipoAnotado(current)));
    if ([Type t] := tipoAnotado(current), Tree k <- hijos, (MethodBody) `<Expression e>` := k) {
      c.requireSubType(e, t, error(e, "El metodo %v debe devolver %t, pero devuelve %t", "<n>", t, e));
    }
    if ([Type t] := tipoAnotado(current), Tree k <- hijos, (MethodBody) `<Block b>` := k) {
      revisarRetornoBloque("<n>", b, t, c);
    }
  }
  c.enterScope(current);
    collectHijos(current, c);
  c.leaveScope(current);
}

void collect(MethodAssignment current, Collector c) {
  if ([Type t] := tipoAnotado(current), appl(_, list[Tree] hijos) := current,
      Tree h <- hijos, appl(regular(\opt(_)), [Block b]) := h) {
    revisarRetornoBloque(nombreAsignado(current), b, t, c);
  }
  c.enterScope(current);
    for (/(MethodPath) `<ClassName cl> . <{Identifier "."}+ ids>` := current) {
      conectarAncestros(cl, c);
      list[Identifier] partes = [i | Identifier i <- ids];
      if ("<cl>" in declClases, size(partes) == 1) {
        c.defineInScope(declClases["<cl>"], "<partes[0]>", metodoId(), partes[0], tipoDeRetorno(current));
        c.defineInScope(declClases["<cl>"], "<partes[0]>$firma", firmaId(), current, firma(tiposDeParams(current), tipoAnotado(current)));
      }
    }
    collectHijos(current, c);
  c.leaveScope(current);
}

void collect(MethodPath current, Collector c) { }

void collect(current: (Type) `<ClassName n>`, Collector c) {
  str nombre = "<n>";
  if (nombre in basicos) {
    c.fact(current, basicos[nombre]);
  } else if (nombre == "List" && listaInterna()) {
    c.fact(current, tipoLista(tipoDesconocido()));
  } else {
    c.use(n, {claseId(), genericoId()});
    revisarSinCorchetes(n, c);
    c.fact(current, n);
  }
}

void collect(current: (Type) `<ClassName n> [ <{Type ","}+ args> ]`, Collector c) {
  if ("<n>" == "List" && listaInterna()) {
    revisarCantidadLista(n, size([a | Type a <- args]), c);
    if (Type el <- args) {
      c.calculate("tipo lista", current, [el], AType (Solver s) { return tipoLista(s.getType(el)); });
    }
  } else {
    list[Type] lista = [a | Type a <- args];
    c.use(n, {claseId()});
    revisarCantidad(n, size(lista), c);
    c.calculate("tipo generico", current, lista, AType (Solver s) { return tipoGen("<n>", [s.getType(a) | a <- lista]); });
  }
  collect(args, c);
}

void collect(current: (Type) `<ClassName n> <TypeList? tl> -\> <Type r>`, Collector c) {
  if ("<n>" notin basicos && "<n>" != "List") c.use(n, {claseId(), genericoId()});
  c.fact(current, tipoDesconocido());
  collect(tl, r, c);
}

void declarar(Identifier n, IdRole rol, Type t, Expression e, Collector c) {
  c.define("<n>", rol, n, defType(t));
  c.requireSubType(e, t, error(e, "Se esperaba un valor de tipo %t, pero la expresion es de tipo %t", t, e));
  collect(t, e, c);
}

void declarar(Identifier n, IdRole rol, Expression e, Collector c) {
  c.define("<n>", rol, n, defType(e));
  collect(e, c);
}

void collect(current: (ValueDecl) `val <Identifier n> : <Type t> = <Expression e>`, Collector c) = declarar(n, valId(), t, e, c);
void collect(current: (ValueDecl) `val <Identifier n> = <Expression e>`, Collector c) = declarar(n, valId(), e, c);
void collect(current: (VarDecl) `var <Identifier n> : <Type t> = <Expression e>`, Collector c) = declarar(n, varId(), t, e, c);
void collect(current: (VarDecl) `var <Identifier n> = <Expression e>`, Collector c) = declarar(n, varId(), e, c);

void collect(current: (PathName) `<{Identifier "."}+ ids>`, Collector c) {
  list[Identifier] partes = [i | Identifier i <- ids];
  c.use(partes[0], rolesValor);
  for (int k <- [1..size(partes)]) {
    if ("<partes[k]>" == "getClass") break;
    c.useViaType(partes[k - 1], partes[k], rolesValor);
  }
}

void collect(current: (Assignment) `<PathName p> = <Expression e>`, Collector c) {
  if ((PathName) `<Identifier n>` := p) {
    loc ambito = c.getScope();
    c.require("asignar <n>", current, [n], void (Solver s) {
      if (s.getDefinitions("<n>", ambito, {valId()}) != {} && s.getDefinitions("<n>", ambito, {varId(), paramId()}) == {}) {
        s.report(error(current, "%v es val y no se puede reasignar (use var)", "<n>"));
      }
    });
  }
  if ((PathName) `<{Identifier "."}+ ids>` := p) {
    list[Identifier] partes = [i | Identifier i <- ids];
    Identifier destino = partes[size(partes) - 1];
    if (!("getClass" in ["<i>" | i <- partes])) {
      c.requireSubType(e, destino, error(e, "No se puede asignar un valor de tipo %t a %v, que es de tipo %t", e, "<p>", destino));
    }
  }
  collect(p, e, c);
}

void collect(current: (IfExpr) `if <BoolExpr cond> then <IfBranch a>`, Collector c) {
  condicion(cond, c);
  collect(cond, a, c);
}

void collect(current: (IfExpr) `if <BoolExpr cond> then <IfBranch a> else <IfBranch b>`, Collector c) {
  condicion(cond, c);
  collect(cond, a, b, c);
}

void condicion(Tree cond, Collector c) {
  c.requireSubType(cond, tipoBool(), error(cond, "La condicion del if debe ser Boolean, pero es %t", cond));
}

void collect(current: (ForStatement) `for ( <Identifier x> in <Expression col> ) <Statement body>`, Collector c) {
  collect(col, c);
  c.enterScope(current);
    c.define("<x>", valId(), x, defType([col], AType (Solver s) {
      if (tipoLista(el) := s.getType(col)) return el;
      return tipoDesconocido();
    }));
    collect(body, c);
  c.leaveScope(current);
}

void collect(current: (ForStatement) `for ( <ForVariables vs> \<- <Expression col> ) <Statement body>`, Collector c) {
  collect(col, c);
  c.enterScope(current);
    for (/Identifier v := vs) c.define("<v>", valId(), v, defType(tipoDesconocido()));
    collect(body, c);
  c.leaveScope(current);
}

void collect(current: (Expression) `<BoolExpr e>`, Collector c) = pasar(current, e, c);
void collect(current: (BoolExpr) `<BoolAnd e>`, Collector c) = pasar(current, e, c);
void collect(current: (BoolAnd) `<BoolAtomico e>`, Collector c) = pasar(current, e, c);
void collect(current: (BoolAtomico) `<Comparison e>`, Collector c) = pasar(current, e, c);
void collect(current: (Comparison) `<SumExpr e>`, Collector c) = pasar(current, e, c);
void collect(current: (SumExpr) `<MulExpr e>`, Collector c) = pasar(current, e, c);
void collect(current: (MulExpr) `<PowExpr e>`, Collector c) = pasar(current, e, c);
void collect(current: (PowExpr) `<UnaryExpr e>`, Collector c) = pasar(current, e, c);
void collect(current: (UnaryExpr) `<PostFix e>`, Collector c) = pasar(current, e, c);
void collect(current: (UnaryExpr) `<NewSimple e>`, Collector c) = pasar(current, e, c);
void collect(current: (PostFix) `<Primary e>`, Collector c) = pasar(current, e, c);
void collect(current: (Primary) `<Literal e>`, Collector c) = pasar(current, e, c);
void collect(current: (Primary) `<NewExpr e>`, Collector c) = pasar(current, e, c);
void collect(current: (Primary) `( <Expression e> )`, Collector c) = pasar(current, e, c);

void collect(current: (Literal) `<IntLiteral i>`, Collector c) { c.fact(current, tipoInt()); }
void collect(current: (Literal) `<BoolLiteral b>`, Collector c) { c.fact(current, tipoBool()); }
// Los $x y ${expresion} dentro del string tambien se revisan
void collect(current: (Literal) `<StringLiteral s>`, Collector c) {
  c.fact(current, tipoString());
  if (appl(_, list[Tree] hs) := s) {
    for (appl(regular(_), list[Tree] partes) <- hs, Tree parte <- partes, appl(_, [Interpolation ip]) := parte, appl(_, list[Tree] ips) := ip) {
      for (Expression e <- ips) collect(e, c);
      for (Identifier x <- ips) c.use(x, rolesValor);
    }
  }
}
void collect(current: (Literal) `<CharLiteral ch>`, Collector c) { c.fact(current, tipoChar()); }

void collect(current: (Primary) `<Identifier n>`, Collector c) {
  c.use(n, rolesValor);
  c.fact(current, n);
}

void collect(current: (SumExpr) `<SumExpr l> + <MulExpr r>`, Collector c) {
  c.calculate("suma", current, [l, r], AType (Solver s) {
    AType a = s.getType(l);
    AType b = s.getType(r);
    if (tipoDesconocido() := a || tipoDesconocido() := b) return tipoDesconocido();
    if (a == tipoInt() && b == tipoInt()) return tipoInt();
    if (a == tipoString() || b == tipoString()) return tipoString();
    s.report(error(current, "No se puede sumar %t con %t", l, r));
    return tipoDesconocido();
  });
  collect(l, r, c);
}

void aritmetica(str op, Tree current, Tree l, Tree r, Collector c) {
  c.calculate(op, current, [l, r], AType (Solver s) {
    s.requireSubType(l, tipoInt(), error(l, "El operador %v espera Int, pero recibio %t", op, l));
    s.requireSubType(r, tipoInt(), error(r, "El operador %v espera Int, pero recibio %t", op, r));
    return tipoInt();
  });
  collect(l, r, c);
}

void collect(current: (SumExpr) `<SumExpr l> - <MulExpr r>`, Collector c) = aritmetica("-", current, l, r, c);
void collect(current: (MulExpr) `<MulExpr l> * <PowExpr r>`, Collector c) = aritmetica("*", current, l, r, c);
void collect(current: (MulExpr) `<MulExpr l> / <PowExpr r>`, Collector c) = aritmetica("/", current, l, r, c);
void collect(current: (MulExpr) `<MulExpr l> % <PowExpr r>`, Collector c) = aritmetica("%", current, l, r, c);
void collect(current: (PowExpr) `<UnaryExpr l> ** <PowExpr r>`, Collector c) = aritmetica("**", current, l, r, c);

void collect(current: (UnaryExpr) `- <UnaryExpr e>`, Collector c) {
  c.calculate("negativo", current, [e], AType (Solver s) {
    s.requireSubType(e, tipoInt(), error(e, "El signo - espera Int, pero recibio %t", e));
    return tipoInt();
  });
  collect(e, c);
}

void ordenar(str op, Tree current, Tree l, Tree r, Collector c) {
  c.calculate(op, current, [l, r], AType (Solver s) {
    AType a = s.getType(l);
    AType b = s.getType(r);
    bool ok = a in {tipoInt(), tipoChar(), tipoDesconocido()} && esSubtipo(a, b) && esSubtipo(b, a);
    if (!ok) s.report(error(current, "No se puede comparar %t con %t usando %v", l, r, op));
    return tipoBool();
  });
  collect(l, r, c);
}

void collect(current: (Comparison) `<SumExpr l> \< <SumExpr r>`, Collector c) = ordenar("\<", current, l, r, c);
void collect(current: (Comparison) `<SumExpr l> \> <SumExpr r>`, Collector c) = ordenar("\>", current, l, r, c);
void collect(current: (Comparison) `<SumExpr l> \<= <SumExpr r>`, Collector c) = ordenar("\<=", current, l, r, c);
void collect(current: (Comparison) `<SumExpr l> \>= <SumExpr r>`, Collector c) = ordenar("\>=", current, l, r, c);

void igualdad(str op, Tree current, Tree l, Tree r, Collector c) {
  c.calculate(op, current, [l, r], AType (Solver s) {
    s.requireComparable(l, r, error(current, "No se puede comparar %t con %t", l, r));
    return tipoBool();
  });
  collect(l, r, c);
}

void collect(current: (Comparison) `<SumExpr l> = <SumExpr r>`, Collector c) = igualdad("=", current, l, r, c);
void collect(current: (Comparison) `<SumExpr l> \<\> <SumExpr r>`, Collector c) = igualdad("\<\>", current, l, r, c);

void logico(str op, Tree current, Tree l, Tree r, Collector c) {
  c.calculate(op, current, [l, r], AType (Solver s) {
    s.requireSubType(l, tipoBool(), error(l, "El operador %v espera Boolean, pero recibio %t", op, l));
    s.requireSubType(r, tipoBool(), error(r, "El operador %v espera Boolean, pero recibio %t", op, r));
    return tipoBool();
  });
  collect(l, r, c);
}

void collect(current: (BoolExpr) `<BoolExpr l> or <BoolAnd r>`, Collector c) = logico("or", current, l, r, c);
void collect(current: (BoolAnd) `<BoolAnd l> and <BoolAtomico r>`, Collector c) = logico("and", current, l, r, c);

void collect(current: (BoolAtomico) `neg <BoolAtomico e>`, Collector c) {
  c.calculate("neg", current, [e], AType (Solver s) {
    s.requireSubType(e, tipoBool(), error(e, "neg espera Boolean, pero recibio %t", e));
    return tipoBool();
  });
  collect(e, c);
}

void collect(current: (Expression) `if <BoolExpr cond> then <Expression a> else <Expression b>`, Collector c) {
  c.calculate("if-expresion", current, [cond, a, b], AType (Solver s) {
    s.requireSubType(cond, tipoBool(), error(cond, "La condicion del if debe ser Boolean, pero es %t", cond));
    s.requireComparable(a, b, error(current, "Las ramas del if tienen tipos distintos: %t y %t", a, b));
    return (tipoDesconocido() := s.getType(a)) ? s.getType(b) : s.getType(a);
  });
  collect(cond, a, b, c);
}

void tipoNuevo(Tree current, ClassName n, Tree tl, Collector c) {
  str nombre = "<n>";
  if (nombre == "List" && listaInterna()) {
    if (appl(_, [TypeList tlist]) := tl, (TypeList) `[ <{Type ","}+ ts> ]` := tlist) revisarCantidadLista(n, size([a | Type a <- ts]), c);
    c.fact(current, tipoLista(tipoDesconocido()));
  } else if (nombre in basicos) {
    c.report(error(n, "No se puede usar new con el tipo basico %v", nombre));
    c.fact(current, basicos[nombre]);
  } else {
    c.use(n, {claseId()});
    list[Type] targs = [];
    if (appl(_, [TypeList tlist]) := tl, (TypeList) `[ <{Type ","}+ ts> ]` := tlist) targs = [a | Type a <- ts];
    if (targs == []) {
      c.fact(current, n);
    } else {
      revisarCantidad(n, size(targs), c);
      c.calculate("new generico", current, targs, AType (Solver s) { return tipoGen("<n>", [s.getType(a) | a <- targs]); });
    }
  }
}

void collect(current: (NewExpr) `new <ClassName n> <TypeList? tl> ( <{Expression ","}* args> ) <ObjectBody? b>`, Collector c) {
  tipoNuevo(current, n, tl, c);
  revisarConstructor(current, n, [a | Expression a <- args], c);
  if ("<b>" != "") revisarOverrides(b, "<n>", c);
  collect(tl, args, c);
  c.enterScope(current);
    if ("<b>" != "" && "<n>" notin basicos && "<n>" != "List") conectarAncestros(n, c);
    collect(b, c);
  c.leaveScope(current);
}

void collect(current: (NewSimple) `new <ClassName n> <TypeList? tl> <ObjectBody? b>`, Collector c) {
  tipoNuevo(current, n, tl, c);
  revisarConstructor(current, n, [], c);
  if ("<b>" != "") revisarOverrides(b, "<n>", c);
  collect(tl, c);
  c.enterScope(current);
    if ("<b>" != "" && "<n>" notin basicos && "<n>" != "List") conectarAncestros(n, c);
    collect(b, c);
  c.leaveScope(current);
}

void collect(current: (PostFix) `<PostFix p> . <Identifier n>`, Collector c) {
  if ("<n>" == "getClass") {
    c.fact(current, tipoString());
  } else {
    c.useViaType(p, n, rolesValor);
    c.fact(current, n);
  }
  collect(p, c);
}

void collect(current: (PostFix) `<PostFix p> ( <{Expression ","}* args> )`, Collector c) {
  c.fact(current, p);
  list[Expression] lista = [a | Expression a <- args];
  if ((PostFix) `<PostFix x> . <Identifier m>` := p) {
    if ("<m>" != "getClass") revisarLlamadaEn(current, x, "<m>", lista, c);
  } else if ((PostFix) `<Identifier m>` := p) {
    revisarLlamadaPropia(current, "<m>", lista, c);
  }
  collect(p, args, c);
}

TModel objectilangTModel(Tree pt) {
  padres = calcularPadres(pt);
  arbolPadre = calcularArbolPadre(pt);
  declClases = calcularDeclClases(pt);
  metodosDe = calcularMetodos(pt);
  varianzas = calcularVarianzas(pt);
  Collector c = newCollector("objectilang", pt, tconfig(
    isSubType = esSubtipo,
    mayOverload = permitirOverride,
    getTypeNamesAndRole = nombresDeTipo,
    getTypeInNamelessType = tipoSinNombre
  ));
  collect(pt, c);
  return newSolver(pt, c.run()).run();
}

void revisar(loc archivo) {
  list[Message] msgs = getMessages(objectilangTModel(parse(#start[Module], archivo)));
  if (msgs == []) println("Sin errores de tipo");
  for (m <- msgs) println("linea <m.at.begin.line>: <m.msg>");
}