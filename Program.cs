using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Text;

namespace TypeC2Wasm
{
    internal sealed class CompileException : Exception
    {
        public int Line { get; }
        public int Column { get; }
        public CompileException(string message, int line, int column)
            : base($"Line {line}, Col {column}: {message}")
        { Line = line; Column = column; }
    }

    internal sealed class Token
    {
        public string Kind = "";
        public string Text = "";
        public int Line, Col;
        public double Number;
        public bool IsFloat;
    }

    internal sealed class Lexer
    {
        private readonly string s;
        private int p, line = 1, col = 1;
        private readonly List<Token> tokens = new List<Token>();
        private static readonly HashSet<string> Keywords = new HashSet<string>(
            "int float double bool void if else while for break continue return true false".Split(' '));

        public Lexer(string source) { s = source; }

        private char Ch(int n = 0) => p + n < s.Length ? s[p + n] : '\0';
        private void Advance()
        {
            if (Ch() == '\n') { p++; line++; col = 1; }
            else { p++; col++; }
        }
        private void Add(string kind, string text, int l, int c, double number = 0, bool isFloat = false)
            => tokens.Add(new Token { Kind = kind, Text = text, Line = l, Col = c, Number = number, IsFloat = isFloat });

        public List<Token> Run()
        {
            while (p < s.Length)
            {
                char c = Ch();
                if (c == ' ' || c == '\t' || c == '\r') { Advance(); continue; }
                if (c == '\n') { Advance(); continue; }

                if (c == '/' && Ch(1) == '/')
                {
                    while (p < s.Length && Ch() != '\n') Advance();
                    continue;
                }
                if (c == '/' && Ch(1) == '*')
                {
                    int sl = line, sc = col; Advance(); Advance();
                    bool closed = false;
                    while (p < s.Length)
                    {
                        if (Ch() == '*' && Ch(1) == '/') { Advance(); Advance(); closed = true; break; }
                        Advance();
                    }
                    if (!closed) throw new CompileException("Unterminated block comment", sl, sc);
                    continue;
                }
                if (c == '"')
                {
                    int sl = line, sc = col; Advance();
                    StringBuilder b = new StringBuilder();
                    while (p < s.Length && Ch() != '"')
                    {
                        if (Ch() == '\n') throw new CompileException("Unterminated string literal", sl, sc);
                        if (Ch() == '\\')
                        {
                            Advance(); char e = Ch();
                            if (e == '\0') break;
                            switch (e)
                            {
                                case 'n': b.Append('\n'); break;
                                case 't': b.Append('\t'); break;
                                case 'r': b.Append('\r'); break;
                                case '\\': b.Append('\\'); break;
                                case '"': b.Append('"'); break;
                                case '0': b.Append('\0'); break;
                                default: b.Append(e); break;
                            }
                            Advance();
                        }
                        else { b.Append(Ch()); Advance(); }
                    }
                    if (Ch() != '"') throw new CompileException("Unterminated string literal", sl, sc);
                    Advance(); Add("STRING", b.ToString(), sl, sc); continue;
                }
                if (char.IsDigit(c))
                {
                    int sl = line, sc = col; StringBuilder b = new StringBuilder();
                    while (char.IsDigit(Ch())) { b.Append(Ch()); Advance(); }
                    bool fl = false;
                    if (Ch() == '.' && char.IsDigit(Ch(1)))
                    {
                        fl = true; b.Append('.'); Advance();
                        while (char.IsDigit(Ch())) { b.Append(Ch()); Advance(); }
                    }
                    string raw = b.ToString();
                    Add("NUMBER", raw, sl, sc, double.Parse(raw, CultureInfo.InvariantCulture), fl);
                    continue;
                }
                if (char.IsLetter(c) || c == '_')
                {
                    int sl = line, sc = col; StringBuilder b = new StringBuilder();
                    while (char.IsLetterOrDigit(Ch()) || Ch() == '_') { b.Append(Ch()); Advance(); }
                    string id = b.ToString();
                    Add(Keywords.Contains(id) ? "KW" : "IDENT", id, sl, sc); continue;
                }
                int l = line, cc = col;
                string two = new string(new[] { Ch(), Ch(1) });
                if (new[] { "==", "!=", "<=", ">=", "&&", "||", "++", "--", "+=", "-=", "*=", "/=" }.Contains(two))
                {
                    Add("OP", two, l, cc); Advance(); Advance(); continue;
                }
                if ("+-*/%<>=!(){}[],;".IndexOf(c) >= 0)
                {
                    Add("OP", c.ToString(), l, cc); Advance(); continue;
                }
                throw new CompileException($"Unexpected character '{c}'", line, col);
            }
            Add("EOF", "", line, col);
            return tokens;
        }
    }

    internal sealed class Node
    {
        public string Kind = "", Text = "", Op = "", Type = "";
        public int Line, Col;
        public double Number;
        public bool IsFloat, Prefix;
        public Node? A, B, C;
        public List<Node> Items = new List<Node>();
        public List<Param> Params = new List<Param>();
    }
    internal sealed class Param { public string Name = "", Type = ""; }
    internal sealed class Function
    {
        public string Name = "", ReturnType = "";
        public int Line, Col;
        public List<Param> Params = new List<Param>();
        public Node Body = new Node();
    }

    internal sealed class Parser
    {
        private readonly List<Token> ts; private int p;
        private Token T => ts[Math.Min(p, ts.Count - 1)];
        private Token Take() => ts[p++];
        private bool Is(string text) => T.Text == text;
        private bool Match(string text) { if (Is(text)) { p++; return true; } return false; }
        private Token Need(string text, string? message = null)
        {
            if (Is(text)) return Take();
            throw Err(message ?? $"Expected '{text}', got '{T.Text}'");
        }
        private CompileException Err(string msg) => new CompileException(msg, T.Line, T.Col);
        private static bool IsType(Token t) => t.Kind == "KW" &&
            new[] { "int", "float", "double", "bool", "void" }.Contains(t.Text);

        public Parser(List<Token> tokens) { ts = tokens; }
        public List<Function> Parse()
        {
            var fs = new List<Function>();
            while (T.Kind != "EOF") fs.Add(ParseFunction());
            return fs;
        }
        private Function ParseFunction()
        {
            if (!IsType(T)) throw Err($"Expected return type, got '{T.Text}'");
            string ret = Take().Text;
            if (T.Kind != "IDENT") throw Err("Expected function name");
            Token name = Take(); Need("(");
            var ps = new List<Param>();
            if (!Is(")"))
            {
                do
                {
                    if (!IsType(T) || Is("void")) throw Err($"Invalid parameter type '{T.Text}'");
                    string ty = Take().Text;
                    if (T.Kind != "IDENT") throw Err("Expected parameter name");
                    ps.Add(new Param { Type = ty, Name = Take().Text });
                } while (Match(","));
            }
            Need(")"); Node body = ParseBlock();
            return new Function { Name = name.Text, ReturnType = ret, Params = ps, Body = body, Line = name.Line, Col = name.Col };
        }
        private Node ParseBlock()
        {
            Token open = Need("{"); var n = new Node { Kind = "Block", Line = open.Line, Col = open.Col };
            while (!Is("}"))
            {
                if (T.Kind == "EOF") throw new CompileException("Unclosed block '{'", open.Line, open.Col);
                n.Items.Add(ParseStatement());
            }
            Need("}"); return n;
        }
        private Node ParseStatement()
        {
            Token t = T;
            if (Is("{")) return ParseBlock();
            if (IsType(T))
            {
                if (Is("void")) throw Err("Variables cannot have type 'void'");
                Node d = ParseVarDecl(); Need(";"); return d;
            }
            if (Match("return"))
            {
                Node n = new Node { Kind = "Return", Line = t.Line, Col = t.Col };
                if (!Is(";")) n.A = Expr(); Need(";"); return n;
            }
            if (Match("break")) { Need(";"); return new Node { Kind = "Break", Line = t.Line, Col = t.Col }; }
            if (Match("continue")) { Need(";"); return new Node { Kind = "Continue", Line = t.Line, Col = t.Col }; }
            if (Match("if"))
            {
                Need("("); Node cond = Expr(); Need(")");
                Node n = new Node { Kind = "If", A = cond, B = ParseStatement(), Line = t.Line, Col = t.Col };
                if (Match("else")) n.C = ParseStatement(); return n;
            }
            if (Match("while"))
            {
                Need("("); Node cond = Expr(); Need(")");
                return new Node { Kind = "While", A = cond, B = ParseStatement(), Line = t.Line, Col = t.Col };
            }
            if (Match("for"))
            {
                Need("("); Node? init = null, cond = null, step = null;
                if (!Is(";")) init = IsType(T) ? ParseVarDecl() : new Node { Kind = "ExprStmt", A = Expr() };
                Need(";"); if (!Is(";")) cond = Expr(); Need(";");
                if (!Is(")")) step = Expr(); Need(")");
                return new Node { Kind = "For", A = init, B = cond, C = step, Items = new List<Node> { ParseStatement() }, Line = t.Line, Col = t.Col };
            }
            Node e = Expr(); Need(";"); return new Node { Kind = "ExprStmt", A = e, Line = t.Line, Col = t.Col };
        }
        private Node ParseVarDecl()
        {
            Token t = Take(); if (T.Kind != "IDENT") throw Err("Expected variable name");
            string name = Take().Text; Node n = new Node { Kind = "VarDecl", Type = t.Text, Text = name, Line = t.Line, Col = t.Col };
            if (Match("=")) n.A = Expr(); return n;
        }
        private Node Expr() => Assign();
        private Node Assign()
        {
            Node l = Or();
            if (new[] { "=", "+=", "-=", "*=", "/=" }.Contains(T.Text))
            {
                Token op = Take(); if (l.Kind != "Var") throw new CompileException("Left-hand side of assignment must be a variable", op.Line, op.Col);
                return new Node { Kind = "Assign", Text = l.Text, Op = op.Text, A = Assign(), Line = op.Line, Col = op.Col };
            }
            return l;
        }
        private Node Binary(Func<Node> next, params string[] ops)
        {
            Node left = next();
            while (ops.Contains(T.Text)) { Token op = Take(); left = new Node { Kind = "Binary", Op = op.Text, A = left, B = next(), Line = op.Line, Col = op.Col }; }
            return left;
        }
        private Node Or() => Binary(And, "||");
        private Node And() => Binary(Equality, "&&");
        private Node Equality() => Binary(Relational, "==", "!=");
        private Node Relational() => Binary(Add, "<", "<=", ">", ">=");
        private Node Add() => Binary(Mul, "+", "-");
        private Node Mul() => Binary(Unary, "*", "/", "%");
        private Node Unary()
        {
            if (T.Text == "-" || T.Text == "!") { Token t = Take(); return new Node { Kind = "Unary", Op = t.Text, A = Unary(), Line = t.Line, Col = t.Col }; }
            if (T.Text == "++" || T.Text == "--") { Token t = Take(); Node v = Postfix(); if (v.Kind != "Var") throw new CompileException("Operand of ++/-- must be a variable", t.Line, t.Col); return new Node { Kind = "Update", Text = v.Text, Op = t.Text, Prefix = true, Line = t.Line, Col = t.Col }; }
            return Postfix();
        }
        private Node Postfix()
        {
            Node n = Primary();
            if (T.Text == "++" || T.Text == "--") { Token t = Take(); if (n.Kind != "Var") throw new CompileException("Operand of ++/-- must be a variable", t.Line, t.Col); return new Node { Kind = "Update", Text = n.Text, Op = t.Text, Prefix = false, Line = t.Line, Col = t.Col }; }
            return n;
        }
        private Node Primary()
        {
            Token t = T;
            if (t.Kind == "NUMBER") { Take(); return new Node { Kind = "Number", Number = t.Number, IsFloat = t.IsFloat, Line = t.Line, Col = t.Col }; }
            if (t.Kind == "STRING") { Take(); return new Node { Kind = "String", Text = t.Text, Line = t.Line, Col = t.Col }; }
            if (t.Text == "true" || t.Text == "false") { Take(); return new Node { Kind = "Bool", Number = t.Text == "true" ? 1 : 0, Line = t.Line, Col = t.Col }; }
            if (t.Kind == "IDENT")
            {
                Take();
                if (Match("("))
                {
                    var n = new Node { Kind = "Call", Text = t.Text, Line = t.Line, Col = t.Col };
                    if (!Is(")")) do { n.Items.Add(Expr()); } while (Match(","));
                    Need(")"); return n;
                }
                return new Node { Kind = "Var", Text = t.Text, Line = t.Line, Col = t.Col };
            }
            if (Match("(")) { Node n = Expr(); Need(")"); return n; }
            throw Err($"Unexpected token '{(T.Text == "" ? T.Kind : T.Text)}'");
        }
    }

    internal sealed class WasmCompiler
    {
        private static readonly Dictionary<string, byte> Val = new Dictionary<string, byte> { ["i32"] = 0x7f, ["f32"] = 0x7d, ["f64"] = 0x7c };
        private sealed class Sig { public List<string> P = new List<string>(); public List<string> R = new List<string>(); }
        private sealed class FnInfo { public int Index; public string Name = "", Return = ""; public List<Param> Params = new List<Param>(); }
        private sealed class Local { public string Name = "", Type = ""; }
        private sealed class Context
        {
            public Function Fn = null!; public FnInfo Info = null!;
            public List<Local> Locals = new List<Local>();
            public List<Dictionary<string, int>> Scopes = new List<Dictionary<string, int>>();
            public List<byte> Code = new List<byte>();
            public int LoopDepth;
            public Stack<int> BreakDepth = new Stack<int>();
            public Stack<int> ContinueDepth = new Stack<int>();
        }

        private readonly List<Function> functions;
        private readonly List<Sig> signatures = new List<Sig>();
        private readonly Dictionary<string, int> sigMap = new Dictionary<string, int>();
        private readonly Dictionary<string, FnInfo> fnMap = new Dictionary<string, FnInfo>();
        private readonly List<byte> data = new List<byte>();
        private readonly Dictionary<string, (int ptr, int len)> strings = new Dictionary<string, (int, int)>();
        private static readonly string[] ImportNames = { "print_i32", "print_f64", "print_str" };
        private static readonly Sig[] ImportSigs ={
            new Sig{P=new List<string>{"i32"}},
            new Sig{P=new List<string>{"f64"}},
            new Sig{P=new List<string>{"i32","i32"}}
        };

        public WasmCompiler(List<Function> fs) { functions = fs; }
        private static string? WType(string t) => t == "int" || t == "bool" ? "i32" : t == "float" ? "f32" : t == "double" ? "f64" : null;
        private static byte[] U(uint v) { var b = new List<byte>(); do { byte x = (byte)(v & 127); v >>= 7; if (v != 0) x |= 128; b.Add(x); } while (v != 0); return b.ToArray(); }
        private static byte[] S(int v) { var b = new List<byte>(); bool more = true; while (more) { byte x = (byte)(v & 127); v >>= 7; bool sign = (x & 64) != 0; more = !((v == 0 && !sign) || (v == -1 && sign)); if (more) x |= 128; b.Add(x); } return b.ToArray(); }
        private static void Add(List<byte> dst, params byte[] bytes) => dst.AddRange(bytes);
        private static void Add(List<byte> dst, IEnumerable<byte> bytes) => dst.AddRange(bytes);
        private static byte[] F32(double v) => BitConverter.GetBytes((float)v);
        private static byte[] F64(double v) => BitConverter.GetBytes(v);
        private static byte[] Str(string s) { byte[] b = Encoding.UTF8.GetBytes(s); var r = new List<byte>(U((uint)b.Length)); r.AddRange(b); return r.ToArray(); }
        private static byte[] Section(byte id, List<byte> p) { var r = new List<byte> { id }; r.AddRange(U((uint)p.Count)); r.AddRange(p); return r.ToArray(); }
        private int TypeIndex(List<string> p, List<string> r)
        {
            string key = string.Join(",", p) + "=>" + string.Join(",", r);
            if (sigMap.TryGetValue(key, out int n)) return n;
            n = signatures.Count; signatures.Add(new Sig { P = new List<string>(p), R = new List<string>(r) }); sigMap[key] = n; return n;
        }
        private static CompileException Error(Node n, string m) => new CompileException(m, n.Line, n.Col);
        private static bool IsFloat(string t) => t == "f32" || t == "f64";
        private static string Promote(string a, string b) => a == "f64" || b == "f64" ? "f64" : a == "f32" || b == "f32" ? "f32" : "i32";
        private static void EmitConst(Context c, int v) { c.Code.Add(0x41); Add(c.Code, S(v)); }
        private static void EmitConvert(Context c, string? from, string? to, Node n)
        {
            if (from == null || to == null || from == to) return;
            byte op;
            if (from == "i32" && to == "f64") op = 0xb7;
            else if (from == "i32" && to == "f32") op = 0xb2;
            else if (from == "f32" && to == "f64") op = 0xbb;
            else if (from == "f64" && to == "f32") op = 0xb6;
            else if (from == "f64" && to == "i32") op = 0xaa;
            else if (from == "f32" && to == "i32") op = 0xa8;
            else throw Error(n, $"Cannot convert '{from}' to '{to}'");
            c.Code.Add(op);
        }
        private int Alloc(Context c, string name, string type, Node n)
        {
            var scope = c.Scopes[c.Scopes.Count - 1];
            if (scope.ContainsKey(name)) throw Error(n, $"Variable '{name}' already declared in this scope");
            int idx = c.Locals.Count; c.Locals.Add(new Local { Name = name, Type = type }); scope[name] = idx; return idx;
        }
        private Local Resolve(Context c, string name, Node n, out int idx)
        {
            for (int i = c.Scopes.Count - 1; i >= 0; i--) if (c.Scopes[i].TryGetValue(name, out idx)) return c.Locals[idx];
            throw Error(n, $"Undefined variable '{name}'");
        }
        private string? Infer(Context c, Node n)
        {
            switch (n.Kind)
            {
                case "Number": return n.IsFloat ? "f64" : "i32";
                case "Bool": case "Update": return "i32";
                case "Var": Resolve(c, n.Text, n, out _); return c.Locals[ResolveIndex(c, n.Text, n)].Type;
                case "Assign": return c.Locals[ResolveIndex(c, n.Text, n)].Type;
                case "Unary": return n.Op == "!" ? "i32" : Infer(c, n.A!);
                case "Binary": return new[] { "&&", "||", "==", "!=", "<", "<=", ">", ">=" }.Contains(n.Op) ? "i32" : Promote(Infer(c, n.A!)!, Infer(c, n.B!)!);
                case "Call":
                    if (IsPrint(n.Text)) return null;
                    if (!fnMap.TryGetValue(n.Text, out var f)) throw Error(n, $"Undefined function '{n.Text}'");
                    return WType(f.Return);
                default: return "i32";
            }
        }
        private int ResolveIndex(Context c, string name, Node n) { Resolve(c, name, n, out int i); return i; }
        private static bool IsPrint(string s) => s == "printf" || s == "print" || s == "println";

        private void Arith(Context c, string op, string t, Node n)
        {
            byte b;
            if (t == "i32") { b = op switch { "+" => 0x6a, "-" => 0x6b, "*" => 0x6c, "/" => 0x6d, "%" => 0x6f, _ => throw Error(n, "Invalid integer operator") }; }
            else if (t == "f32") { if (op == "%") throw Error(n, "Modulo '%' is not supported on float/double"); b = op switch { "+" => 0x92, "-" => 0x93, "*" => 0x94, "/" => 0x95, _ => throw Error(n, "Invalid float operator") }; }
            else { if (op == "%") throw Error(n, "Modulo '%' is not supported on float/double"); b = op switch { "+" => 0xa0, "-" => 0xa1, "*" => 0xa2, "/" => 0xa3, _ => throw Error(n, "Invalid double operator") }; }
            c.Code.Add(b);
        }
        private void Compare(Context c, string op, string t)
        {
            byte b;
            if (t == "i32") b = op switch { "==" => 0x46, "!=" => 0x47, "<" => 0x48, ">" => 0x4a, "<=" => 0x4c, ">=" => 0x4e, _ => 0 };
            else if (t == "f32") b = op switch { "==" => 0x5b, "!=" => 0x5c, "<" => 0x5d, ">" => 0x5e, "<=" => 0x5f, ">=" => 0x60, _ => 0 };
            else b = op switch { "==" => 0x61, "!=" => 0x62, "<" => 0x63, ">" => 0x64, "<=" => 0x65, ">=" => 0x66, _ => 0 };
            c.Code.Add(b);
        }
        private void InternPrint(Context c, string s)
        {
            if (s.Length == 0) return;
            if (!strings.TryGetValue(s, out var v))
            {
                byte[] b = Encoding.UTF8.GetBytes(s); v = (1024 + data.Count, b.Length); data.AddRange(b); strings[s] = v;
            }
            EmitConst(c, v.ptr); EmitConst(c, v.len); c.Code.Add(0x10); Add(c.Code, U(2));
        }
        private void PrintValue(Context c, Node n)
        {
            if (n.Kind == "String") { InternPrint(c, n.Text); return; }
            string? t = Expr(c, n);
            if (t == "i32") { c.Code.Add(0x10); Add(c.Code, U(0)); }
            else if (t == "f32") { c.Code.Add(0xbb); c.Code.Add(0x10); Add(c.Code, U(1)); }
            else if (t == "f64") { c.Code.Add(0x10); Add(c.Code, U(1)); }
            else throw Error(n, "Cannot print a void expression");
        }
        private void PrintCall(Context c, Node n)
        {
            if (n.Text != "printf")
            {
                foreach (var a in n.Items) PrintValue(c, a);
                if (n.Text == "println") InternPrint(c, "\n");
                return;
            }
            if (n.Items.Count == 0 || n.Items[0].Kind != "String") throw Error(n, "First argument to printf() must be a format string literal");
            string fmt = n.Items[0].Text, chunk = ""; int ai = 1;
            for (int i = 0; i < fmt.Length; i++)
            {
                if (fmt[i] == '%' && i + 1 < fmt.Length)
                {
                    char spec = fmt[i + 1];
                    if (spec == '%') { chunk += "%"; i++; continue; }
                    if ("difg".Contains(spec))
                    {
                        InternPrint(c, chunk); chunk = "";
                        if (ai >= n.Items.Count) throw Error(n, $"Not enough arguments for printf format '%{spec}'");
                        Node a = n.Items[ai++];
                        if (spec == 'd' || spec == 'i') { string? t = Expr(c, a, "i32"); EmitConvert(c, t, "i32", a); c.Code.Add(0x10); Add(c.Code, U(0)); }
                        else { string? t = Expr(c, a, "f64"); EmitConvert(c, t, "f64", a); c.Code.Add(0x10); Add(c.Code, U(1)); }
                        i++; continue;
                    }
                }
                chunk += fmt[i];
            }
            InternPrint(c, chunk);
        }

        private string? Expr(Context c, Node n, string? expected = null)
        {
            switch (n.Kind)
            {
                case "Number":
                    if (n.IsFloat || expected == "f64") { c.Code.Add(0x44); Add(c.Code, F64(n.Number)); return "f64"; }
                    if (expected == "f32") { c.Code.Add(0x43); Add(c.Code, F32(n.Number)); return "f32"; }
                    EmitConst(c, (int)n.Number); return "i32";
                case "Bool": EmitConst(c, (int)n.Number); return "i32";
                case "String": throw Error(n, "String literals can only be used in printf/print/println");
                case "Var":
                    {
                        Local v = Resolve(c, n.Text, n, out int idx); c.Code.Add(0x20); Add(c.Code, U((uint)idx)); return v.Type;
                    }
                case "Assign":
                    {
                        Local v = Resolve(c, n.Text, n, out int idx);
                        if (n.Op != "=") { c.Code.Add(0x20); Add(c.Code, U((uint)idx)); }
                        string? rt = Expr(c, n.A, v.Type); EmitConvert(c, rt, v.Type, n);
                        if (n.Op != "=") Arith(c, n.Op.Substring(0, 1), v.Type, n);
                        c.Code.Add(0x22); Add(c.Code, U((uint)idx)); return v.Type;
                    }
                case "Update":
                    {
                        Local v = Resolve(c, n.Text, n, out int idx); if (v.Type != "i32") throw Error(n, "'++' and '--' are only supported on integer variables");
                        if (!n.Prefix) { c.Code.Add(0x20); Add(c.Code, U((uint)idx)); }
                        c.Code.Add(0x20); Add(c.Code, U((uint)idx)); EmitConst(c, n.Op == "++" ? 1 : -1); c.Code.Add(0x6a);
                        c.Code.Add(n.Prefix ? (byte)0x22 : (byte)0x21); Add(c.Code, U((uint)idx)); return "i32";
                    }
                case "Unary":
                    {
                        string? t = Expr(c, n.A, expected);
                        if (n.Op == "-") { if (t == "i32") { EmitConst(c, -1); c.Code.Add(0x6c); } else c.Code.Add(t == "f32" ? (byte)0x8c : (byte)0x9a); return t; }
                        if (t != "i32") EmitConvert(c, t, "i32", n); c.Code.Add(0x45); return "i32";
                    }
                case "Binary":
                    {
                        if (n.Op == "&&" || n.Op == "||")
                        {
                            string? lt = Expr(c, n.A); EmitConvert(c, lt, "i32", n); EmitConst(c, 0); c.Code.Add(0x47); c.Code.Add(0x04); c.Code.Add(0x7f);
                            if (n.Op == "&&") { string? rt = Expr(c, n.B); EmitConvert(c, rt, "i32", n); EmitConst(c, 0); c.Code.Add(0x47); c.Code.Add(0x05); EmitConst(c, 0); }
                            else { EmitConst(c, 1); c.Code.Add(0x05); string? rt = Expr(c, n.B); EmitConvert(c, rt, "i32", n); EmitConst(c, 0); c.Code.Add(0x47); }
                            c.Code.Add(0x0b); return "i32";
                        }
                        string common = Promote(Infer(c, n.A!)!, Infer(c, n.B!)!);
                        string? a = Expr(c, n.A, common); EmitConvert(c, a, common, n);
                        string? b = Expr(c, n.B, common); EmitConvert(c, b, common, n);
                        if (new[] { "+", "-", "*", "/", "%" }.Contains(n.Op)) Arith(c, n.Op, common, n); else Compare(c, n.Op, common);
                        return new[] { "+", "-", "*", "/", "%" }.Contains(n.Op) ? common : "i32";
                    }
                case "Call":
                    {
                        if (IsPrint(n.Text)) { PrintCall(c, n); return null; }
                        if (!fnMap.TryGetValue(n.Text, out var f)) throw Error(n, $"Undefined function '{n.Text}'");
                        if (n.Items.Count != f.Params.Count) throw Error(n, $"Function '{n.Text}' expects {f.Params.Count} argument(s), got {n.Items.Count}");
                        for (int i = 0; i < n.Items.Count; i++) { string target = WType(f.Params[i].Type)!; string? actual = Expr(c, n.Items[i], target); EmitConvert(c, actual, target, n.Items[i]); }
                        c.Code.Add(0x10); Add(c.Code, U((uint)f.Index)); return WType(f.Return);
                    }
            }
            throw Error(n, "Unsupported expression");
        }

        private void Stmt(Context c, Node n)
        {
            switch (n.Kind)
            {
                case "Block":
                    c.Scopes.Add(new Dictionary<string, int>());
                    foreach (var s in n.Items) Stmt(c, s);
                    c.Scopes.RemoveAt(c.Scopes.Count - 1); break;
                case "VarDecl":
                    {
                        string wt = WType(n.Type)!; int idx = Alloc(c, n.Text, wt, n);
                        if (n.A != null) { string? t = Expr(c, n.A, wt); EmitConvert(c, t, wt, n); }
                        else if (wt == "i32") EmitConst(c, 0);
                        else if (wt == "f32") { c.Code.Add(0x43); Add(c.Code, F32(0)); }
                        else { c.Code.Add(0x44); Add(c.Code, F64(0)); }
                        c.Code.Add(0x21); Add(c.Code, U((uint)idx)); break;
                    }
                case "ExprStmt": { if (n.A != null && Expr(c, n.A) != null) c.Code.Add(0x1a); break; }
                case "Return":
                    if (c.Info.Return == "void") { if (n.A != null) throw Error(n, "Void function cannot return a value"); }
                    else { if (n.A == null) throw Error(n, $"Function '{c.Fn.Name}' must return a value"); string wt = WType(c.Info.Return)!; string? t = Expr(c, n.A, wt); EmitConvert(c, t, wt, n); }
                    c.Code.Add(0x0f); break;
                case "If":
                    { string? t = Expr(c, n.A!); EmitConvert(c, t, "i32", n); c.Code.Add(0x04); c.Code.Add(0x40); Stmt(c, n.B!); if (n.C != null) { c.Code.Add(0x05); Stmt(c, n.C); } c.Code.Add(0x0b); break; }
                case "While":
                    c.Code.Add(0x02); c.Code.Add(0x40); // break block
                    c.Code.Add(0x03); c.Code.Add(0x40); // continue loop
                    c.BreakDepth.Push(1); c.ContinueDepth.Push(0);
                    { string? t = Expr(c, n.A!); EmitConvert(c, t, "i32", n); c.Code.Add(0x45); c.Code.Add(0x0d); Add(c.Code, U(1)); }
                    Stmt(c, n.B!); c.Code.Add(0x0c); Add(c.Code, U(0)); c.Code.Add(0x0b); c.Code.Add(0x0b);
                    c.BreakDepth.Pop(); c.ContinueDepth.Pop(); break;
                case "For":
                    c.Scopes.Add(new Dictionary<string, int>());
                    if (n.A != null) Stmt(c, n.A);
                    c.Code.Add(0x02); c.Code.Add(0x40); c.Code.Add(0x03); c.Code.Add(0x40);
                    // An inner block makes continue reach the increment expression.
                    c.Code.Add(0x02); c.Code.Add(0x40);
                    c.BreakDepth.Push(2); c.ContinueDepth.Push(0);
                    if (n.B != null) { string? t = Expr(c, n.B); EmitConvert(c, t, "i32", n); c.Code.Add(0x45); c.Code.Add(0x0d); Add(c.Code, U(2)); }
                    Stmt(c, n.Items[0]); c.Code.Add(0x0b);
                    if (n.C != null && Expr(c, n.C) != null) c.Code.Add(0x1a);
                    c.Code.Add(0x0c); Add(c.Code, U(0));
                    c.Code.Add(0x0b); c.Code.Add(0x0b);
                    c.BreakDepth.Pop(); c.ContinueDepth.Pop(); c.Scopes.RemoveAt(c.Scopes.Count - 1); break;
                case "Break":
                    if (c.BreakDepth.Count == 0) throw Error(n, "'break' used outside of loop");
                    c.Code.Add(0x0c); Add(c.Code, U((uint)c.BreakDepth.Peek())); break;
                case "Continue":
                    if (c.ContinueDepth.Count == 0) throw Error(n, "'continue' used outside of loop");
                    c.Code.Add(0x0c); Add(c.Code, U((uint)c.ContinueDepth.Peek())); break;
            }
        }

        public byte[] Compile()
        {
            for (int i = 0; i < functions.Count; i++)
            {
                Function f = functions[i];
                if (fnMap.ContainsKey(f.Name)) throw new CompileException($"Duplicate function '{f.Name}'", f.Line, f.Col);
                fnMap[f.Name] = new FnInfo { Index = 3 + i, Name = f.Name, Return = f.ReturnType, Params = f.Params };
            }
            if (!fnMap.ContainsKey("main")) throw new CompileException("Program must define a 'main()' entry function", 1, 1);
            if (fnMap["main"].Params.Count != 0) throw new CompileException("'main' must not have parameters", fnMap["main"].Index, 1);

            int[] importTypes = ImportSigs.Select(s => TypeIndex(s.P, s.R)).ToArray();
            int[] functionTypes = functions.Select(f => TypeIndex(f.Params.Select(p => WType(p.Type)!).ToList(), WType(f.ReturnType) == null ? new List<string>() : new List<string> { WType(f.ReturnType)! })).ToArray();
            var bodies = new List<byte[]>();

            foreach (Function f in functions)
            {
                FnInfo info = fnMap[f.Name];
                var c = new Context { Fn = f, Info = info };
                c.Scopes.Add(new Dictionary<string, int>());
                foreach (Param p in f.Params) { int idx = c.Locals.Count; c.Locals.Add(new Local { Name = p.Name, Type = WType(p.Type)! }); if (c.Scopes[0].ContainsKey(p.Name)) throw new CompileException($"Duplicate parameter '{p.Name}'", f.Line, f.Col); c.Scopes[0][p.Name] = idx; }
                foreach (Node s in f.Body.Items) Stmt(c, s);
                string? ret = WType(f.ReturnType);
                if (ret == "i32") EmitConst(c, 0);
                else if (ret == "f32") { c.Code.Add(0x43); Add(c.Code, F32(0)); }
                else if (ret == "f64") { c.Code.Add(0x44); Add(c.Code, F64(0)); }
                c.Code.Add(0x0b);

                var groups = new List<(string type, int count)>();
                foreach (Local l in c.Locals.Skip(f.Params.Count))
                {
                    if (groups.Count > 0 && groups[groups.Count - 1].type == l.Type) { var g = groups[groups.Count - 1]; groups[groups.Count - 1] = (g.type, g.count + 1); }
                    else groups.Add((l.Type, 1));
                }
                var body = new List<byte>(); body.AddRange(U((uint)groups.Count));
                foreach (var g in groups) { body.AddRange(U((uint)g.count)); body.Add(Val[g.type]); }
                body.AddRange(c.Code); var sized = new List<byte>(); sized.AddRange(U((uint)body.Count)); sized.AddRange(body); bodies.Add(sized.ToArray());
            }

            var module = new List<byte> { 0, 0x61, 0x73, 0x6d, 1, 0, 0, 0 };
            var typeP = new List<byte>(); typeP.AddRange(U((uint)signatures.Count));
            foreach (Sig s in signatures) { typeP.Add(0x60); typeP.AddRange(U((uint)s.P.Count)); foreach (string t in s.P) typeP.Add(Val[t]); typeP.AddRange(U((uint)s.R.Count)); foreach (string t in s.R) typeP.Add(Val[t]); }
            module.AddRange(Section(1, typeP));

            var impP = new List<byte>(); impP.AddRange(U(3));
            for (int i = 0; i < 3; i++) { impP.AddRange(Str("env")); impP.AddRange(Str(ImportNames[i])); impP.Add(0); impP.AddRange(U((uint)importTypes[i])); }
            module.AddRange(Section(2, impP));

            var fnP = new List<byte>(); fnP.AddRange(U((uint)functionTypes.Length)); foreach (int x in functionTypes) fnP.AddRange(U((uint)x)); module.AddRange(Section(3, fnP));
            module.AddRange(Section(5, new List<byte> { 1, 0, 1 }));

            var exP = new List<byte>(); exP.AddRange(U((uint)(functions.Count + 1)));
            exP.AddRange(Str("memory")); exP.Add(2); exP.AddRange(U(0));
            for (int i = 0; i < functions.Count; i++) { exP.AddRange(Str(functions[i].Name)); exP.Add(0); exP.AddRange(U((uint)(3 + i))); }
            module.AddRange(Section(7, exP));

            var codeP = new List<byte>(); codeP.AddRange(U((uint)bodies.Count)); foreach (byte[] b in bodies) codeP.AddRange(b); module.AddRange(Section(10, codeP));
            if (data.Count > 0) { var seg = new List<byte> { 1, 0, 0x41 }; seg.AddRange(S(1024)); seg.Add(0x0b); seg.AddRange(U((uint)data.Count)); seg.AddRange(data); module.AddRange(Section(11, seg)); }
            return module.ToArray();
        }
    }

    internal static class Program
    {
        private static void Main(string[] args)
        {
            Console.BackgroundColor=ConsoleColor.White;
            Console.ForegroundColor=ConsoleColor.Black;
            Console.Clear();
            Console.OutputEncoding = Encoding.UTF8;
            if (args.Length != 2)
            {
                Console.WriteLine("Type-C -> WebAssembly compiler");
                Console.WriteLine("Usage: TypeC2Wasm.exe <input.tc> <output.wasm>");
                Environment.ExitCode = 1; return;
            }
            string input = args[0], output = args[1];
            try
            {
                if (!File.Exists(input)) throw new FileNotFoundException("Input file not found", input);
                string source = File.ReadAllText(input, Encoding.UTF8);
                var tokens = new Lexer(source).Run();
                var functions = new Parser(tokens).Parse();
                byte[] wasm = new WasmCompiler(functions).Compile();
                string? dir = Path.GetDirectoryName(Path.GetFullPath(output));
                if (!string.IsNullOrEmpty(dir)) Directory.CreateDirectory(dir);
                File.WriteAllBytes(output, wasm);
                Console.WriteLine($"[TypeC2Wasm] Compiled {input}");
                Console.WriteLine($"[TypeC2Wasm] Output: {output}");
                Console.WriteLine($"[TypeC2Wasm] WebAssembly size: {wasm.Length} bytes");
                Console.WriteLine("[TypeC2Wasm] Compilation succeeded.");
            }
            catch (CompileException ex)
            {
                Console.Error.WriteLine("Compilation error: " + ex.Message);
                Environment.ExitCode = 1;
            }
            catch (Exception ex)
            {
                Console.Error.WriteLine("ERROR: " + ex.Message);
                Environment.ExitCode = 1;
            }
        }
    }
}
