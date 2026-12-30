import ts from "ts-ast";
import type { LanguageAnalysisResult } from "../../core/adapter.ts";
import {
  compareStrings,
  getBaseName,
  getDirectory,
  makeCallEdgeId,
  makeModuleEdgeId,
  makeModuleId,
  makeSymbolId,
  normalizePath,
} from "../../core/id.ts";
import type {
  AnalyzerDiagnostic,
  CallEdge,
  ImportSpecifier,
  ModuleEdge,
  ModuleEdgeKind,
  ModuleExport,
  ModuleImport,
  ModuleNode,
  SourceSpan,
  SymbolKind,
  SymbolNode,
  VirtualFile,
} from "../../core/ir.ts";
import { buildControlFlowGraph, type ResolvedCallInfo } from "./cfg.ts";
import { extractJsxComponents } from "./jsx-components.ts";

interface ParsedFileContext {
  readonly path: string;
  readonly moduleId: string;
  readonly sourceFile: ts.SourceFile;
  readonly lineCount: number;
  readonly imports: ModuleImport[];
  readonly exports: ModuleExport[];
  readonly symbolDrafts: SymbolDraft[];
  readonly localSymbolsByName: Map<string, string>;
  readonly classMethods: Map<string, Map<string, string>>; // classSymbolId -> methodName -> methodSymbolId
  readonly classFieldTypes: Map<string, Map<string, string>>; // classSymbolId -> fieldName -> typeName
}

interface SymbolDraft {
  readonly id: string;
  readonly moduleId: string;
  readonly filePath: string;
  readonly name: string;
  readonly qualifiedName: string;
  readonly kind: SymbolKind;
  readonly exported: boolean;
  readonly isDefaultExport: boolean;
  readonly isAsync: boolean;
  readonly parentSymbolId: string | null;
  readonly parameters: readonly string[];
  readonly paramTypes: ReadonlyMap<string, string>;
  readonly returnType: string | null;
  readonly span: SourceSpan;
  readonly body: ts.ConciseBody | null;
}

const TS_CANDIDATE_EXTENSIONS = [
  ".ts",
  ".tsx",
  ".mts",
  ".cts",
  ".js",
  ".jsx",
  ".mjs",
  ".cjs",
  ".d.ts",
];

function detectModuleLanguage(filePath: string): "typescript" | "javascript" {
  const lower = filePath.toLowerCase();

  if (
    lower.endsWith(".js") ||
    lower.endsWith(".jsx") ||
    lower.endsWith(".mjs") ||
    lower.endsWith(".cjs")
  ) {
    return "javascript";
  }

  return "typescript";
}

function getScriptKind(filePath: string): ts.ScriptKind {
  const lower = filePath.toLowerCase();

  if (lower.endsWith(".tsx")) return ts.ScriptKind.TSX;

  if (lower.endsWith(".jsx")) return ts.ScriptKind.JSX;

  if (lower.endsWith(".js") || lower.endsWith(".mjs") || lower.endsWith(".cjs")) {
    return ts.ScriptKind.JS;
  }

  return ts.ScriptKind.TS;
}

function getSpan(node: ts.Node, sourceFile: ts.SourceFile, filePath: string): SourceSpan {
  const start = sourceFile.getLineAndCharacterOfPosition(node.getStart(sourceFile));
  const end = sourceFile.getLineAndCharacterOfPosition(node.getEnd());

  return {
    file: filePath,
    startLine: start.line + 1,
    startCol: start.character + 1,
    endLine: end.line + 1,
    endCol: end.character + 1,
  };
}

function hasModifier(node: ts.Node, kind: ts.SyntaxKind): boolean {
  if (!ts.canHaveModifiers(node)) return false;
  const mods = ts.getModifiers(node);

  return Boolean(mods?.some((mod) => mod.kind === kind));
}

function extractTypeName(
  typeNode: ts.TypeNode | undefined,
  sourceFile: ts.SourceFile,
): string | null {
  if (!typeNode) return null;

  if (ts.isTypeReferenceNode(typeNode)) {
    return typeNode.typeName.getText(sourceFile).trim();
  }

  return typeNode.getText(sourceFile).replace(/\s+/g, " ").trim();
}

interface ExtractedParameters {
  readonly labels: string[];
  readonly types: Map<string, string>;
}

function extractParameters(
  params: readonly ts.ParameterDeclaration[],
  sourceFile: ts.SourceFile,
): ExtractedParameters {
  const labels: string[] = [];
  const types = new Map<string, string>();

  for (const param of params) {
    const nameText = param.name.getText(sourceFile).trim();
    const typeName = extractTypeName(param.type, sourceFile);
    const optionalMark = param.questionToken ? "?" : "";
    labels.push(
      typeName ? `${nameText}${optionalMark}: ${typeName}` : `${nameText}${optionalMark}`,
    );

    if (ts.isIdentifier(param.name) && typeName) {
      types.set(param.name.text, typeName);
    }
  }

  return { labels, types };
}

function resolveRelativeSpecifier(
  fromFilePath: string,
  specifier: string,
  knownPaths: ReadonlySet<string>,
): string | null {
  if (!specifier.startsWith(".")) {
    return null;
  }

  const fromDir = getDirectory(fromFilePath);
  const rawJoined = fromDir === "." ? specifier : `${fromDir}/${specifier}`;
  const normalizedBase = normalizePath(rawJoined);

  // Strip .js/.jsx/.mjs/.cjs extension commonly used in ESM TypeScript imports
  const strippedJs = normalizedBase.replace(/\.(mjs|cjs|jsx|js)$/i, "");
  const candidates: string[] = [];

  if (knownPaths.has(normalizedBase)) {
    return normalizedBase;
  }

  for (const ext of TS_CANDIDATE_EXTENSIONS) {
    candidates.push(`${strippedJs}${ext}`);

    if (strippedJs !== normalizedBase) {
      candidates.push(`${normalizedBase}${ext}`);
    }
  }

  for (const ext of TS_CANDIDATE_EXTENSIONS) {
    candidates.push(`${strippedJs}/index${ext}`);
  }

  for (const candidate of candidates) {
    const norm = normalizePath(candidate);

    if (knownPaths.has(norm)) {
      return norm;
    }
  }

  return null;
}

function getPropertyNameText(name: ts.PropertyName, sourceFile: ts.SourceFile): string {
  if (ts.isIdentifier(name) || ts.isStringLiteral(name) || ts.isNumericLiteral(name)) {
    return name.text;
  }

  return name.getText(sourceFile).trim();
}

function collectLocalVarTypes(
  body: ts.ConciseBody,
  sourceFile: ts.SourceFile,
  initialTypes: ReadonlyMap<string, string>,
): Map<string, string> {
  const env = new Map<string, string>(initialTypes);

  const visit = (node: ts.Node): void => {
    if (
      node !== body &&
      (ts.isFunctionExpression(node) || ts.isArrowFunction(node) || ts.isFunctionDeclaration(node))
    ) {
      return;
    }

    if (ts.isVariableDeclaration(node) && ts.isIdentifier(node.name)) {
      const varName = node.name.text;

      if (node.type) {
        const typeName = extractTypeName(node.type, sourceFile);

        if (typeName) {
          env.set(varName, typeName);
        }
      } else if (node.initializer && ts.isNewExpression(node.initializer)) {
        const exprText = node.initializer.expression.getText(sourceFile).trim();
        env.set(varName, exprText);
      }
    }

    ts.forEachChild(node, visit);
  };

  visit(body);

  return env;
}

export function analyzeTypeScriptFiles(files: readonly VirtualFile[]): LanguageAnalysisResult {
  // 1. Canonicalize & sort input files up-front so input order NEVER affects output
  const canonicalFiles = files
    .map((f) => ({
      path: normalizePath(f.path),
      content: f.content,
    }))
    .sort((a, b) => compareStrings(a.path, b.path));

  // Deduplicate identical normalized paths (last wins after sort, deterministic)
  const fileByPath = new Map<string, VirtualFile>();

  for (const f of canonicalFiles) {
    fileByPath.set(f.path, f);
  }

  const sortedPaths = [...fileByPath.keys()].sort(compareStrings);
  const knownPaths = new Set(sortedPaths);

  const diagnostics: AnalyzerDiagnostic[] = [];
  const contexts = new Map<string, ParsedFileContext>();
  const contextByModuleId = new Map<string, ParsedFileContext>();

  // 2. Parse ASTs, extract imports, exports, and symbol declarations
  for (const filePath of sortedPaths) {
    const file = fileByPath.get(filePath);

    if (!file) continue;

    const moduleId = makeModuleId(filePath);

    const sourceFile = ts.createSourceFile(
      filePath,
      file.content,
      ts.ScriptTarget.Latest,
      true,
      getScriptKind(filePath),
    );

    const lineCount = file.content.length === 0 ? 0 : file.content.split(/\r?\n/).length;

    // Collect TypeScript parse diagnostics deterministically (internal TS SourceFile field).
    // SAFETY: TypeScript's parser attaches `parseDiagnostics` on every parsed `ts.SourceFile` instance.
    const parseDiagnostics = (
      sourceFile as ts.SourceFile & {
        parseDiagnostics?: readonly ts.DiagnosticWithLocation[];
      }
    ).parseDiagnostics;

    if (parseDiagnostics) {
      for (const diag of parseDiagnostics) {
        const pos =
          diag.start !== undefined
            ? sourceFile.getLineAndCharacterOfPosition(diag.start).line + 1
            : 1;

        diagnostics.push({
          severity: "error",
          file: filePath,
          line: pos,
          message: ts.flattenDiagnosticMessageText(diag.messageText, " "),
        });
      }
    }

    const imports: ModuleImport[] = [];
    const exports: ModuleExport[] = [];
    const symbolDrafts: SymbolDraft[] = [];
    const localSymbolsByName = new Map<string, string>();
    const classMethods = new Map<string, Map<string, string>>();
    const classFieldTypes = new Map<string, Map<string, string>>();

    const registerDraft = (draft: SymbolDraft): void => {
      symbolDrafts.push(draft);

      if (!draft.parentSymbolId) {
        localSymbolsByName.set(draft.name, draft.id);
      }
    };

    for (const stmt of sourceFile.statements) {
      // Import declarations
      if (ts.isImportDeclaration(stmt) && ts.isStringLiteral(stmt.moduleSpecifier)) {
        const specifier = stmt.moduleSpecifier.text;
        const resolvedPath = resolveRelativeSpecifier(filePath, specifier, knownPaths);
        const resolvedModuleId = resolvedPath ? makeModuleId(resolvedPath) : null;
        const importClause = stmt.importClause;
        const isTypeOnly = Boolean(importClause?.isTypeOnly);
        const specifiers: ImportSpecifier[] = [];

        if (importClause?.name) {
          specifiers.push({
            imported: "default",
            local: importClause.name.text,
            kind: "default",
            isTypeOnly,
          });
        }

        if (importClause?.namedBindings) {
          if (ts.isNamespaceImport(importClause.namedBindings)) {
            specifiers.push({
              imported: "*",
              local: importClause.namedBindings.name.text,
              kind: "namespace",
              isTypeOnly,
            });
          } else if (ts.isNamedImports(importClause.namedBindings)) {
            for (const elem of importClause.namedBindings.elements) {
              specifiers.push({
                imported: elem.propertyName ? elem.propertyName.text : elem.name.text,
                local: elem.name.text,
                kind: "named",
                isTypeOnly: isTypeOnly || elem.isTypeOnly,
              });
            }
          }
        }

        specifiers.sort((a, b) => compareStrings(a.local, b.local));

        imports.push({
          specifier,
          resolvedModuleId,
          isExternal: !specifier.startsWith("."),
          isTypeOnly:
            isTypeOnly || (specifiers.length > 0 && specifiers.every((spec) => spec.isTypeOnly)),
          specifiers,
          span: getSpan(stmt, sourceFile, filePath),
        });
        continue;
      }

      // Export declarations (`export { a, b } from "./x"`, `export * from "./x"`, `export { a }`)
      if (ts.isExportDeclaration(stmt)) {
        const fromSpec =
          stmt.moduleSpecifier && ts.isStringLiteral(stmt.moduleSpecifier)
            ? stmt.moduleSpecifier.text
            : null;

        const resolvedPath = fromSpec
          ? resolveRelativeSpecifier(filePath, fromSpec, knownPaths)
          : null;

        const resolvedModuleId = resolvedPath ? makeModuleId(resolvedPath) : null;

        if (fromSpec) {
          imports.push({
            specifier: fromSpec,
            resolvedModuleId,
            isExternal: !fromSpec.startsWith("."),
            isTypeOnly: stmt.isTypeOnly,
            specifiers: [],
            span: getSpan(stmt, sourceFile, filePath),
          });
        }

        if (!stmt.exportClause) {
          exports.push({
            name: "*",
            localName: "*",
            symbolId: null,
            kind: "namespace-reexport",
            fromSpecifier: fromSpec,
            span: getSpan(stmt, sourceFile, filePath),
          });
        } else if (ts.isNamedExports(stmt.exportClause)) {
          for (const elem of stmt.exportClause.elements) {
            const localName = elem.propertyName ? elem.propertyName.text : elem.name.text;
            const exportName = elem.name.text;
            exports.push({
              name: exportName,
              localName,
              symbolId: null,
              kind: fromSpec ? "reexport" : "named",
              fromSpecifier: fromSpec,
              span: getSpan(elem, sourceFile, filePath),
            });
          }
        } else if (ts.isNamespaceExport(stmt.exportClause)) {
          exports.push({
            name: stmt.exportClause.name.text,
            localName: "*",
            symbolId: null,
            kind: "namespace-reexport",
            fromSpecifier: fromSpec,
            span: getSpan(stmt, sourceFile, filePath),
          });
        }

        continue;
      }

      // Export assignment (`export default expr`)
      if (ts.isExportAssignment(stmt) && !stmt.isExportEquals) {
        if (ts.isArrowFunction(stmt.expression) || ts.isFunctionExpression(stmt.expression)) {
          const fnName = stmt.expression.name?.text ?? "defaultExport";
          const symId = makeSymbolId(filePath, fnName);
          const { labels, types } = extractParameters(stmt.expression.parameters, sourceFile);
          registerDraft({
            id: symId,
            moduleId,
            filePath,
            name: fnName,
            qualifiedName: fnName,
            kind: ts.isArrowFunction(stmt.expression) ? "arrow-function" : "function",
            exported: true,
            isDefaultExport: true,
            isAsync: hasModifier(stmt.expression, ts.SyntaxKind.AsyncKeyword),
            parentSymbolId: null,
            parameters: labels,
            paramTypes: types,
            returnType: extractTypeName(stmt.expression.type, sourceFile),
            span: getSpan(stmt, sourceFile, filePath),
            body: stmt.expression.body,
          });
          exports.push({
            name: "default",
            localName: fnName,
            symbolId: symId,
            kind: "default",
            fromSpecifier: null,
            span: getSpan(stmt, sourceFile, filePath),
          });
        } else if (ts.isIdentifier(stmt.expression)) {
          exports.push({
            name: "default",
            localName: stmt.expression.text,
            symbolId: null,
            kind: "default",
            fromSpecifier: null,
            span: getSpan(stmt, sourceFile, filePath),
          });
        }

        continue;
      }

      // Function declarations
      if (ts.isFunctionDeclaration(stmt) && stmt.body) {
        const isExported = hasModifier(stmt, ts.SyntaxKind.ExportKeyword);
        const isDefault = hasModifier(stmt, ts.SyntaxKind.DefaultKeyword);

        const name =
          stmt.name?.text ?? (isDefault ? "defaultExport" : `anonymousFn_${symbolDrafts.length}`);

        const symId = makeSymbolId(filePath, name);
        const { labels, types } = extractParameters(stmt.parameters, sourceFile);

        registerDraft({
          id: symId,
          moduleId,
          filePath,
          name,
          qualifiedName: name,
          kind: "function",
          exported: isExported,
          isDefaultExport: isDefault,
          isAsync: hasModifier(stmt, ts.SyntaxKind.AsyncKeyword),
          parentSymbolId: null,
          parameters: labels,
          paramTypes: types,
          returnType: extractTypeName(stmt.type, sourceFile),
          span: getSpan(stmt, sourceFile, filePath),
          body: stmt.body,
        });

        if (isExported) {
          exports.push({
            name: isDefault ? "default" : name,
            localName: name,
            symbolId: symId,
            kind: isDefault ? "default" : "named",
            fromSpecifier: null,
            span: getSpan(stmt, sourceFile, filePath),
          });
        }

        continue;
      }

      // Top-level arrow functions, function expressions, & CommonJS require() imports
      if (ts.isVariableStatement(stmt)) {
        const isExported = hasModifier(stmt, ts.SyntaxKind.ExportKeyword);

        for (const decl of stmt.declarationList.declarations) {
          if (!decl.initializer) continue;

          // CommonJS: const foo = require("./foo") or const { a, b } = require("./foo")
          if (
            ts.isCallExpression(decl.initializer) &&
            ts.isIdentifier(decl.initializer.expression) &&
            decl.initializer.expression.text === "require" &&
            decl.initializer.arguments.length === 1 &&
            decl.initializer.arguments[0] &&
            ts.isStringLiteral(decl.initializer.arguments[0])
          ) {
            const specifier = decl.initializer.arguments[0].text;
            const resolvedPath = resolveRelativeSpecifier(filePath, specifier, knownPaths);
            const resolvedModuleId = resolvedPath ? makeModuleId(resolvedPath) : null;
            const specifiers: ImportSpecifier[] = [];

            if (ts.isIdentifier(decl.name)) {
              specifiers.push({
                imported: "default",
                local: decl.name.text,
                kind: "namespace",
                isTypeOnly: false,
              });
            } else if (ts.isObjectBindingPattern(decl.name)) {
              for (const elem of decl.name.elements) {
                if (!ts.isIdentifier(elem.name)) continue;

                const imported =
                  elem.propertyName && ts.isIdentifier(elem.propertyName)
                    ? elem.propertyName.text
                    : elem.name.text;

                specifiers.push({
                  imported,
                  local: elem.name.text,
                  kind: "named",
                  isTypeOnly: false,
                });
              }
            }

            specifiers.sort((a, b) => compareStrings(a.local, b.local));
            imports.push({
              specifier,
              resolvedModuleId,
              isExternal: !specifier.startsWith("."),
              isTypeOnly: false,
              specifiers,
              span: getSpan(stmt, sourceFile, filePath),
            });
            continue;
          }

          if (!ts.isIdentifier(decl.name)) continue;

          if (ts.isArrowFunction(decl.initializer) || ts.isFunctionExpression(decl.initializer)) {
            const fn = decl.initializer;
            const name = decl.name.text;
            const symId = makeSymbolId(filePath, name);
            const { labels, types } = extractParameters(fn.parameters, sourceFile);

            registerDraft({
              id: symId,
              moduleId,
              filePath,
              name,
              qualifiedName: name,
              kind: ts.isArrowFunction(fn) ? "arrow-function" : "function",
              exported: isExported,
              isDefaultExport: false,
              isAsync: hasModifier(fn, ts.SyntaxKind.AsyncKeyword),
              parentSymbolId: null,
              parameters: labels,
              paramTypes: types,
              returnType: extractTypeName(fn.type, sourceFile),
              span: getSpan(decl, sourceFile, filePath),
              body: fn.body,
            });

            if (isExported) {
              exports.push({
                name,
                localName: name,
                symbolId: symId,
                kind: "named",
                fromSpecifier: null,
                span: getSpan(decl, sourceFile, filePath),
              });
            }
          }
        }

        continue;
      }

      // CommonJS exports (`module.exports = { a, b }`, `exports.foo = ...`)
      if (
        ts.isExpressionStatement(stmt) &&
        ts.isBinaryExpression(stmt.expression) &&
        stmt.expression.operatorToken.kind === ts.SyntaxKind.EqualsToken &&
        ts.isPropertyAccessExpression(stmt.expression.left)
      ) {
        const lhs = stmt.expression.left;
        const rhs = stmt.expression.right;

        if (
          ts.isIdentifier(lhs.expression) &&
          lhs.expression.text === "module" &&
          lhs.name.text === "exports"
        ) {
          if (ts.isObjectLiteralExpression(rhs)) {
            for (const prop of rhs.properties) {
              if (ts.isShorthandPropertyAssignment(prop)) {
                exports.push({
                  name: prop.name.text,
                  localName: prop.name.text,
                  symbolId: null,
                  kind: "named",
                  fromSpecifier: null,
                  span: getSpan(prop, sourceFile, filePath),
                });
              } else if (ts.isPropertyAssignment(prop) && ts.isIdentifier(prop.initializer)) {
                const exportName = getPropertyNameText(prop.name, sourceFile);
                exports.push({
                  name: exportName,
                  localName: prop.initializer.text,
                  symbolId: null,
                  kind: "named",
                  fromSpecifier: null,
                  span: getSpan(prop, sourceFile, filePath),
                });
              }
            }
          } else if (ts.isIdentifier(rhs)) {
            exports.push({
              name: "default",
              localName: rhs.text,
              symbolId: null,
              kind: "default",
              fromSpecifier: null,
              span: getSpan(stmt, sourceFile, filePath),
            });
          }
        } else if (ts.isIdentifier(lhs.expression) && lhs.expression.text === "exports") {
          const exportName = lhs.name.text;

          if (ts.isIdentifier(rhs)) {
            exports.push({
              name: exportName,
              localName: rhs.text,
              symbolId: null,
              kind: "named",
              fromSpecifier: null,
              span: getSpan(stmt, sourceFile, filePath),
            });
          } else if (ts.isArrowFunction(rhs) || ts.isFunctionExpression(rhs)) {
            const symId = makeSymbolId(filePath, exportName);
            const { labels, types } = extractParameters(rhs.parameters, sourceFile);
            registerDraft({
              id: symId,
              moduleId,
              filePath,
              name: exportName,
              qualifiedName: exportName,
              kind: ts.isArrowFunction(rhs) ? "arrow-function" : "function",
              exported: true,
              isDefaultExport: false,
              isAsync: hasModifier(rhs, ts.SyntaxKind.AsyncKeyword),
              parentSymbolId: null,
              parameters: labels,
              paramTypes: types,
              returnType: extractTypeName(rhs.type, sourceFile),
              span: getSpan(stmt, sourceFile, filePath),
              body: rhs.body,
            });
            exports.push({
              name: exportName,
              localName: exportName,
              symbolId: symId,
              kind: "named",
              fromSpecifier: null,
              span: getSpan(stmt, sourceFile, filePath),
            });
          }
        }

        continue;
      }

      // Class declarations + methods/constructors/getters/setters/arrow properties
      if (ts.isClassDeclaration(stmt)) {
        const isExported = hasModifier(stmt, ts.SyntaxKind.ExportKeyword);
        const isDefault = hasModifier(stmt, ts.SyntaxKind.DefaultKeyword);

        const className =
          stmt.name?.text ?? (isDefault ? "DefaultClass" : `AnonymousClass_${symbolDrafts.length}`);

        const classId = makeSymbolId(filePath, className);

        registerDraft({
          id: classId,
          moduleId,
          filePath,
          name: className,
          qualifiedName: className,
          kind: "class",
          exported: isExported,
          isDefaultExport: isDefault,
          isAsync: false,
          parentSymbolId: null,
          parameters: [],
          paramTypes: new Map(),
          returnType: null,
          span: getSpan(stmt, sourceFile, filePath),
          body: null,
        });

        if (isExported) {
          exports.push({
            name: isDefault ? "default" : className,
            localName: className,
            symbolId: classId,
            kind: isDefault ? "default" : "named",
            fromSpecifier: null,
            span: getSpan(stmt, sourceFile, filePath),
          });
        }

        const methodMap = new Map<string, string>();
        const fieldTypes = new Map<string, string>();
        classMethods.set(classId, methodMap);
        classFieldTypes.set(classId, fieldTypes);

        for (const member of stmt.members) {
          if (ts.isPropertyDeclaration(member)) {
            const propName = getPropertyNameText(member.name, sourceFile);
            const propType = extractTypeName(member.type, sourceFile);

            if (propType) {
              fieldTypes.set(propName, propType);
            } else if (member.initializer && ts.isNewExpression(member.initializer)) {
              fieldTypes.set(propName, member.initializer.expression.getText(sourceFile).trim());
            }

            if (
              member.initializer &&
              (ts.isArrowFunction(member.initializer) ||
                ts.isFunctionExpression(member.initializer))
            ) {
              const fn = member.initializer;
              const qualifiedName = `${className}.${propName}`;
              const methodId = makeSymbolId(filePath, qualifiedName);
              const { labels, types } = extractParameters(fn.parameters, sourceFile);
              methodMap.set(propName, methodId);
              registerDraft({
                id: methodId,
                moduleId,
                filePath,
                name: propName,
                qualifiedName,
                kind: "method",
                exported: isExported,
                isDefaultExport: false,
                isAsync: hasModifier(fn, ts.SyntaxKind.AsyncKeyword),
                parentSymbolId: classId,
                parameters: labels,
                paramTypes: types,
                returnType: extractTypeName(fn.type, sourceFile),
                span: getSpan(member, sourceFile, filePath),
                body: fn.body,
              });
            }

            continue;
          }

          if (ts.isConstructorDeclaration(member) && member.body) {
            const qualifiedName = `${className}.constructor`;
            const ctorId = makeSymbolId(filePath, qualifiedName);
            const { labels, types } = extractParameters(member.parameters, sourceFile);

            // Parameter properties (`constructor(private readonly repo: UserRepo)`)
            for (const param of member.parameters) {
              if (
                ts.isIdentifier(param.name) &&
                (hasModifier(param, ts.SyntaxKind.PrivateKeyword) ||
                  hasModifier(param, ts.SyntaxKind.ProtectedKeyword) ||
                  hasModifier(param, ts.SyntaxKind.PublicKeyword) ||
                  hasModifier(param, ts.SyntaxKind.ReadonlyKeyword))
              ) {
                const pType = extractTypeName(param.type, sourceFile);

                if (pType) {
                  fieldTypes.set(param.name.text, pType);
                }
              }
            }

            methodMap.set("constructor", ctorId);
            registerDraft({
              id: ctorId,
              moduleId,
              filePath,
              name: "constructor",
              qualifiedName,
              kind: "constructor",
              exported: isExported,
              isDefaultExport: false,
              isAsync: false,
              parentSymbolId: classId,
              parameters: labels,
              paramTypes: types,
              returnType: null,
              span: getSpan(member, sourceFile, filePath),
              body: member.body,
            });
            continue;
          }

          if (
            (ts.isMethodDeclaration(member) ||
              ts.isGetAccessorDeclaration(member) ||
              ts.isSetAccessorDeclaration(member)) &&
            member.body
          ) {
            const memberName = getPropertyNameText(member.name, sourceFile);

            const kind: SymbolKind = ts.isGetAccessorDeclaration(member)
              ? "getter"
              : ts.isSetAccessorDeclaration(member)
                ? "setter"
                : "method";

            const qualifiedName = `${className}.${memberName}`;
            const memberId = makeSymbolId(filePath, qualifiedName);
            const { labels, types } = extractParameters(member.parameters, sourceFile);
            methodMap.set(memberName, memberId);

            registerDraft({
              id: memberId,
              moduleId,
              filePath,
              name: memberName,
              qualifiedName,
              kind,
              exported: isExported && !hasModifier(member, ts.SyntaxKind.PrivateKeyword),
              isDefaultExport: false,
              isAsync: hasModifier(member, ts.SyntaxKind.AsyncKeyword),
              parentSymbolId: classId,
              parameters: labels,
              paramTypes: types,
              returnType: extractTypeName(member.type, sourceFile),
              span: getSpan(member, sourceFile, filePath),
              body: member.body,
            });
          }
        }
      }
    }

    // Capture dynamic `import("./...")` calls (e.g., lazy route/screen chunks)
    const scanDynamicImports = (node: ts.Node): void => {
      if (
        ts.isCallExpression(node) &&
        node.expression.kind === ts.SyntaxKind.ImportKeyword &&
        node.arguments.length >= 1 &&
        node.arguments[0] !== undefined &&
        ts.isStringLiteral(node.arguments[0])
      ) {
        const specifier = node.arguments[0].text;
        const resolvedPath = resolveRelativeSpecifier(filePath, specifier, knownPaths);
        const resolvedModuleId = resolvedPath ? makeModuleId(resolvedPath) : null;

        imports.push({
          specifier,
          resolvedModuleId,
          isExternal: !specifier.startsWith("."),
          isTypeOnly: false,
          specifiers: [],
          span: getSpan(node, sourceFile, filePath),
        });
      }

      ts.forEachChild(node, scanDynamicImports);
    };

    scanDynamicImports(sourceFile);

    // Backfill symbolId on local named/default exports (`export { foo }`, `export default foo`)
    const resolvedExports: ModuleExport[] = exports.map((exp) => {
      if (exp.symbolId || exp.fromSpecifier) return exp;
      const localId = localSymbolsByName.get(exp.localName) ?? null;

      return { ...exp, symbolId: localId };
    });

    // Mark symbols exported if they were exported via `export { foo }` or `export default foo`
    const exportedLocalIds = new Set<string>();
    const defaultExportLocalIds = new Set<string>();

    for (const exp of resolvedExports) {
      if (exp.symbolId === null) continue;
      exportedLocalIds.add(exp.symbolId);

      if (exp.kind === "default") defaultExportLocalIds.add(exp.symbolId);
    }

    const finalizedDrafts: SymbolDraft[] = symbolDrafts.map((d) => ({
      ...d,
      exported: d.exported || exportedLocalIds.has(d.id),
      isDefaultExport: d.isDefaultExport || defaultExportLocalIds.has(d.id),
    }));

    const ctx: ParsedFileContext = {
      path: filePath,
      moduleId,
      sourceFile,
      lineCount,
      imports,
      exports: resolvedExports,
      symbolDrafts: finalizedDrafts,
      localSymbolsByName,
      classMethods,
      classFieldTypes,
    };

    contexts.set(filePath, ctx);
    contextByModuleId.set(moduleId, ctx);
  }

  // Global symbol lookup maps for cross-file resolution
  const globalDraftById = new Map<string, SymbolDraft>();
  const globalClassMethods = new Map<string, Map<string, string>>();
  const globalClassFieldTypes = new Map<string, Map<string, string>>();

  for (const ctx of contexts.values()) {
    for (const draft of ctx.symbolDrafts) {
      globalDraftById.set(draft.id, draft);
    }

    for (const [cid, methods] of ctx.classMethods) {
      globalClassMethods.set(cid, methods);
    }

    for (const [cid, fields] of ctx.classFieldTypes) {
      globalClassFieldTypes.set(cid, fields);
    }
  }

  // Recursive cycle-safe export lookup across re-exports (e.g. barrel `index.ts`)
  const resolveExportedSymbol = (
    moduleId: string,
    exportName: string,
    visited = new Set<string>(),
  ): string | null => {
    const visitKey = `${moduleId}#${exportName}`;

    if (visited.has(visitKey)) return null;
    visited.add(visitKey);

    const ctx = contextByModuleId.get(moduleId);

    if (!ctx) return null;

    for (const exp of ctx.exports) {
      if (exp.name === exportName) {
        if (exp.symbolId) return exp.symbolId;

        if (exp.fromSpecifier) {
          const targetPath = resolveRelativeSpecifier(ctx.path, exp.fromSpecifier, knownPaths);

          if (targetPath) {
            return resolveExportedSymbol(makeModuleId(targetPath), exp.localName, visited);
          }
        }
      }
    }

    // Namespace re-exports (`export * from "./sub"`)
    for (const exp of ctx.exports) {
      if (exp.kind === "namespace-reexport" && exp.name === "*" && exp.fromSpecifier) {
        const targetPath = resolveRelativeSpecifier(ctx.path, exp.fromSpecifier, knownPaths);

        if (targetPath) {
          const found = resolveExportedSymbol(makeModuleId(targetPath), exportName, visited);

          if (found) return found;
        }
      }
    }

    return null;
  };

  // Build per-module imported bindings (local identifier -> target symbolId, namespace -> target moduleId)
  const moduleBindings = new Map<
    string,
    {
      readonly symbols: Map<string, string>;
      readonly namespaces: Map<string, string>;
    }
  >();

  for (const ctx of contexts.values()) {
    const symbols = new Map<string, string>(ctx.localSymbolsByName);
    const namespaces = new Map<string, string>();

    for (const imp of ctx.imports) {
      if (!imp.resolvedModuleId) continue;

      for (const spec of imp.specifiers) {
        if (spec.kind === "namespace") {
          namespaces.set(spec.local, imp.resolvedModuleId);
        } else {
          const targetSymId = resolveExportedSymbol(imp.resolvedModuleId, spec.imported);

          if (targetSymId) {
            symbols.set(spec.local, targetSymId);
          }
        }
      }
    }

    moduleBindings.set(ctx.moduleId, { symbols, namespaces });
  }

  // 3. Build ModuleEdges deterministically
  const moduleEdgeMap = new Map<
    string,
    {
      readonly id: string;
      readonly fromModuleId: string;
      readonly toModuleId: string;
      readonly kind: ModuleEdgeKind;
      readonly specifiers: Set<string>;
      line: number;
    }
  >();

  for (const ctx of contexts.values()) {
    for (const imp of ctx.imports) {
      if (!imp.resolvedModuleId) continue;

      const isReexport =
        imp.specifiers.length === 0 && ctx.exports.some((e) => e.fromSpecifier === imp.specifier);

      const kind: ModuleEdgeKind = isReexport
        ? "reexport"
        : imp.isTypeOnly
          ? "type-import"
          : "import";

      const edgeId = makeModuleEdgeId(ctx.moduleId, imp.resolvedModuleId, kind);
      const existing = moduleEdgeMap.get(edgeId);

      if (existing) {
        for (const s of imp.specifiers) {
          existing.specifiers.add(s.imported === "default" ? s.local : s.imported);
        }

        existing.line = Math.min(existing.line, imp.span.startLine);
      } else {
        const specs = new Set<string>();

        for (const s of imp.specifiers) {
          specs.add(s.imported === "default" ? s.local : s.imported);
        }

        moduleEdgeMap.set(edgeId, {
          id: edgeId,
          fromModuleId: ctx.moduleId,
          toModuleId: imp.resolvedModuleId,
          kind,
          specifiers: specs,
          line: imp.span.startLine,
        });
      }
    }
  }

  const moduleEdges: ModuleEdge[] = [...moduleEdgeMap.values()]
    .map((e) => ({
      id: e.id,
      fromModuleId: e.fromModuleId,
      toModuleId: e.toModuleId,
      kind: e.kind,
      specifiers: [...e.specifiers].sort(compareStrings),
      line: e.line,
    }))
    .sort((a, b) => {
      return (
        compareStrings(a.fromModuleId, b.fromModuleId) ||
        compareStrings(a.toModuleId, b.toModuleId) ||
        compareStrings(a.kind, b.kind) ||
        a.line - b.line
      );
    });

  // 4. Resolve calls & build CFGs for every symbol
  const symbols: SymbolNode[] = [];
  const callEdgeMap = new Map<string, CallEdge>();

  for (const filePath of sortedPaths) {
    const ctx = contexts.get(filePath);

    if (!ctx) continue;

    const bindings = moduleBindings.get(ctx.moduleId);
    const localAndImportedSymbols = bindings?.symbols ?? new Map<string, string>();
    const namespaceImports = bindings?.namespaces ?? new Map<string, string>();

    for (const draft of ctx.symbolDrafts) {
      if (!draft.body) {
        symbols.push({
          id: draft.id,
          moduleId: draft.moduleId,
          name: draft.name,
          qualifiedName: draft.qualifiedName,
          kind: draft.kind,
          exported: draft.exported,
          isDefaultExport: draft.isDefaultExport,
          isAsync: draft.isAsync,
          parentSymbolId: draft.parentSymbolId,
          parameters: draft.parameters,
          returnType: draft.returnType,
          span: draft.span,
          hasControlFlow: false,
          cfg: null,
        });
        continue;
      }

      const localVarTypes = collectLocalVarTypes(draft.body, ctx.sourceFile, draft.paramTypes);

      const enclosingClassFields = draft.parentSymbolId
        ? globalClassFieldTypes.get(draft.parentSymbolId)
        : undefined;

      const enclosingClassMethods = draft.parentSymbolId
        ? globalClassMethods.get(draft.parentSymbolId)
        : undefined;

      const resolveCall = (
        callNode: ts.CallExpression | ts.NewExpression,
      ): ResolvedCallInfo | null => {
        const expr = callNode.expression;

        // `new ClassName(...)`
        if (ts.isNewExpression(callNode)) {
          const className = expr.getText(ctx.sourceFile).trim();
          const classSymId = localAndImportedSymbols.get(className);

          if (classSymId) {
            const ctorId = globalClassMethods.get(classSymId)?.get("constructor") ?? classSymId;
            const targetDraft = globalDraftById.get(ctorId);

            return {
              symbolId: ctorId,
              displayName: targetDraft?.qualifiedName ?? `new ${className}`,
            };
          }

          return { symbolId: null, displayName: `new ${className}` };
        }

        // Direct call: `foo(...)`
        if (ts.isIdentifier(expr)) {
          const name = expr.text;
          const targetId = localAndImportedSymbols.get(name) ?? null;
          const targetDraft = targetId ? globalDraftById.get(targetId) : undefined;

          return {
            symbolId: targetId,
            displayName: targetDraft?.qualifiedName ?? name,
          };
        }

        // Member call: `obj.method(...)`, `this.method(...)`, `this.repo.find(...)`, `ns.helper(...)`
        if (ts.isPropertyAccessExpression(expr)) {
          const propName = expr.name.text;
          const receiver = expr.expression;

          // `this.method()`
          if (receiver.kind === ts.SyntaxKind.ThisKeyword && enclosingClassMethods) {
            const methodId = enclosingClassMethods.get(propName) ?? null;
            const targetDraft = methodId ? globalDraftById.get(methodId) : undefined;

            return {
              symbolId: methodId,
              displayName: targetDraft?.qualifiedName ?? `this.${propName}`,
            };
          }

          // `this.field.method()`
          if (
            ts.isPropertyAccessExpression(receiver) &&
            receiver.expression.kind === ts.SyntaxKind.ThisKeyword &&
            enclosingClassFields
          ) {
            const fieldName = receiver.name.text;
            const fieldType = enclosingClassFields.get(fieldName);

            if (fieldType) {
              const classSymId = localAndImportedSymbols.get(fieldType);

              const methodId = classSymId
                ? (globalClassMethods.get(classSymId)?.get(propName) ?? null)
                : null;

              if (methodId) {
                const targetDraft = globalDraftById.get(methodId);

                return {
                  symbolId: methodId,
                  displayName: targetDraft?.qualifiedName ?? `${fieldType}.${propName}`,
                };
              }
            }
          }

          // `ns.fn()` or `ClassName.staticMethod()` or `instance.method()`
          if (ts.isIdentifier(receiver)) {
            const recvName = receiver.text;

            // Namespace import
            const nsModuleId = namespaceImports.get(recvName);

            if (nsModuleId) {
              const targetId = resolveExportedSymbol(nsModuleId, propName);
              const targetDraft = targetId ? globalDraftById.get(targetId) : undefined;

              return {
                symbolId: targetId,
                displayName: targetDraft?.qualifiedName ?? `${recvName}.${propName}`,
              };
            }

            // Static method on imported/local class
            const directClassId = localAndImportedSymbols.get(recvName);

            if (directClassId) {
              const staticMethodId = globalClassMethods.get(directClassId)?.get(propName) ?? null;

              if (staticMethodId) {
                const targetDraft = globalDraftById.get(staticMethodId);

                return {
                  symbolId: staticMethodId,
                  displayName: targetDraft?.qualifiedName ?? `${recvName}.${propName}`,
                };
              }
            }

            // Instance method via parameter / local variable type annotation or `new`
            const varType = localVarTypes.get(recvName);

            if (varType) {
              const classSymId = localAndImportedSymbols.get(varType);

              const methodId = classSymId
                ? (globalClassMethods.get(classSymId)?.get(propName) ?? null)
                : null;

              if (methodId) {
                const targetDraft = globalDraftById.get(methodId);

                return {
                  symbolId: methodId,
                  displayName: targetDraft?.qualifiedName ?? `${varType}.${propName}`,
                };
              }
            }
          }

          return {
            symbolId: null,
            displayName: expr.getText(ctx.sourceFile).replace(/\s+/g, " ").trim(),
          };
        }

        return {
          symbolId: null,
          displayName: expr.getText(ctx.sourceFile).replace(/\s+/g, " ").trim(),
        };
      };

      // Walk AST of this symbol's body to extract all resolved CallEdges
      const visitCalls = (node: ts.Node): void => {
        if (
          node !== draft.body &&
          (ts.isFunctionExpression(node) ||
            ts.isArrowFunction(node) ||
            ts.isFunctionDeclaration(node) ||
            ts.isClassExpression(node))
        ) {
          return;
        }

        if (ts.isCallExpression(node) || ts.isNewExpression(node)) {
          const resolved = resolveCall(node);

          if (resolved?.symbolId) {
            const targetDraft = globalDraftById.get(resolved.symbolId);

            if (targetDraft) {
              const line =
                ctx.sourceFile.getLineAndCharacterOfPosition(node.getStart(ctx.sourceFile)).line +
                1;

              const isAsync = ts.isAwaitExpression(node.parent);
              const edgeId = makeCallEdgeId(draft.id, targetDraft.id, line, resolved.displayName);

              if (!callEdgeMap.has(edgeId)) {
                callEdgeMap.set(edgeId, {
                  id: edgeId,
                  fromSymbolId: draft.id,
                  toSymbolId: targetDraft.id,
                  fromModuleId: draft.moduleId,
                  toModuleId: targetDraft.moduleId,
                  callSiteName: resolved.displayName,
                  isCrossFile: draft.moduleId !== targetDraft.moduleId,
                  isAsync,
                  line,
                });
              }
            }
          }
        }

        ts.forEachChild(node, visitCalls);
      };

      visitCalls(draft.body);

      const cfg = buildControlFlowGraph({
        symbolId: draft.id,
        qualifiedName: draft.qualifiedName,
        parameters: draft.parameters,
        body: draft.body,
        sourceFile: ctx.sourceFile,
        filePath: draft.filePath,
        resolveCall,
      });

      symbols.push({
        id: draft.id,
        moduleId: draft.moduleId,
        name: draft.name,
        qualifiedName: draft.qualifiedName,
        kind: draft.kind,
        exported: draft.exported,
        isDefaultExport: draft.isDefaultExport,
        isAsync: draft.isAsync,
        parentSymbolId: draft.parentSymbolId,
        parameters: draft.parameters,
        returnType: draft.returnType,
        span: draft.span,
        hasControlFlow: true,
        cfg,
      });
    }
  }

  // 5. Final canonical sorting of modules, symbols, callEdges, components, diagnostics
  const detectedLanguages = new Set<string>();
  const modules: ModuleNode[] = [];

  for (const filePath of sortedPaths) {
    const ctx = contexts.get(filePath);

    if (!ctx) continue;
    const modLang = detectModuleLanguage(ctx.path);
    detectedLanguages.add(modLang);

    const modSymbolIds = ctx.symbolDrafts
      .slice()
      .sort((a, b) => a.span.startLine - b.span.startLine || compareStrings(a.id, b.id))
      .map((s) => s.id);

    const sortedImports = ctx.imports
      .slice()
      .sort(
        (a, b) => compareStrings(a.specifier, b.specifier) || a.span.startLine - b.span.startLine,
      );

    const sortedExports = ctx.exports
      .slice()
      .sort(
        (a, b) =>
          compareStrings(a.name, b.name) ||
          compareStrings(a.localName, b.localName) ||
          a.span.startLine - b.span.startLine,
      );

    modules.push({
      id: ctx.moduleId,
      path: ctx.path,
      directory: getDirectory(ctx.path),
      name: getBaseName(ctx.path),
      language: modLang,
      lineCount: ctx.lineCount,
      imports: sortedImports,
      exports: sortedExports,
      symbolIds: modSymbolIds,
    });
  }

  const jsxResult = extractJsxComponents(
    sortedPaths
      .map((filePath) => contexts.get(filePath))
      .filter((ctx): ctx is ParsedFileContext => ctx !== undefined)
      .map((ctx) => ({
        path: ctx.path,
        moduleId: ctx.moduleId,
        sourceFile: ctx.sourceFile,
        imports: ctx.imports,
        symbolIdByName: ctx.localSymbolsByName,
      })),
  );

  if (jsxResult.components.some((c) => c.framework === "react-native")) {
    detectedLanguages.add("react-native");
  }

  symbols.sort((a, b) => compareStrings(a.id, b.id));

  const callEdges = [...callEdgeMap.values()].sort(
    (a, b) =>
      compareStrings(a.fromSymbolId, b.fromSymbolId) ||
      compareStrings(a.toSymbolId, b.toSymbolId) ||
      a.line - b.line ||
      compareStrings(a.callSiteName, b.callSiteName),
  );

  diagnostics.sort(
    (a, b) =>
      compareStrings(a.file, b.file) || a.line - b.line || compareStrings(a.message, b.message),
  );

  const sortedLangs = [...detectedLanguages].sort(compareStrings);

  return {
    language: sortedLangs[0] ?? "typescript",
    languages: sortedLangs,
    modules,
    moduleEdges,
    symbols,
    callEdges,
    components: jsxResult.components,
    componentEdges: jsxResult.componentEdges,
    diagnostics,
  };
}
