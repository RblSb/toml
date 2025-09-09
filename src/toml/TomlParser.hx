package toml;

using StringTools;

@:using(toml.TomlParser.ValueTypeTools)
private enum ValueType {
	VInt(v:Int);
	VFloat(f:Float);
	VString(s:String);
	VBool(b:Bool);
	VArray(a:Array<ValueType>);
	VMap(m:Map<String, ValueType>);
	VDate(d:Date);
	VComment(s:String);
	VNull;
}

private enum TokenType {
	TBare(s:String);
	TString(s:String);
	TEquals;
	TComma;
	TDot;
	TLeftBracket;
	TRightBracket;
	TLeftBrace;
	TRightBrace;
	TNewline;
	TComment(s:String);
	TEof;
}

private class Lexer {
	final input:String;
	final inputLength:Int;
	var pos = 0;

	public var start(default, null) = 0;

	public function new(input:String) {
		this.input = input;
		this.inputLength = input.length;
	}

	inline function isNewline(char:Int):Bool {
		return char == "\n".code || char == "\r".code;
	}

	inline function isDigit(char:Int):Bool {
		return char >= "0".code && char <= "9".code;
	}

	function isNameChar(char:Int):Bool {
		return (char >= "A".code && char <= "Z".code)
			|| (char >= "a".code && char <= "z".code)
			|| char == "_".code
			|| char == "-".code
			|| char == "+".code;
	}

	public function next():TokenType {
		while (pos < inputLength) {
			start = pos;
			final char = input.fastCodeAt(pos++);
			switch char {
				case " ".code, "\t".code:
					continue;
				case "\r".code, "\n".code:
					if (char == "\r".code && pos < inputLength
						&& input.fastCodeAt(pos) == "\n".code) pos++;
					return TNewline;
				case "#".code:
					while (pos < inputLength && !isNewline(input.fastCodeAt(pos)))
						pos++;
					return TComment(input.substring(start + 1, pos));
				case '"'.code, "'".code:
					if (pos + 1 < inputLength && input.fastCodeAt(pos) == char
						&& input.fastCodeAt(pos + 1) == char) {
						return parseMultilineString(char);
					}
					return parseString(char);
				case "=".code:
					return TEquals;
				case ".".code:
					return TDot;
				case ",".code:
					return TComma;
				case "[".code:
					return TLeftBracket;
				case "]".code:
					return TRightBracket;
				case "{".code:
					return TLeftBrace;
				case "}".code:
					return TRightBrace;
			}

			// A bare token may be a key even if it looks like a number or a boolean.
			if (!isDigit(char) && !isNameChar(char)) continue;
			while (pos < inputLength) {
				final c = input.fastCodeAt(pos);
				if (c == ".".code) {
					// Keep decimal fractions together. addKey splits numeric dotted keys.
					if (pos + 1 >= inputLength || !isDigit(input.fastCodeAt(pos - 1))
						|| !isDigit(input.fastCodeAt(pos + 1))) break;
				} else if (!isDigit(c) && !isNameChar(c)) break;
				pos++;
			}
			return TBare(input.substring(start, pos));
		}
		start = pos;
		return TEof;
	}

	function parseString(quote:Int):TokenType {
		#if eval
		final end = input.indexOf(quote == '"'.code ? '"' : "'", pos);
		if (end >= 0) {
			final text = input.substring(pos, end);
			if (text.indexOf("\n") < 0 && text.indexOf("\r") < 0
				&& (quote == "'".code || text.indexOf("\\") < 0)) {
				pos = end + 1;
				return TString(text);
			}
		}
		#end
		var segment = pos;
		var value:StringBuf = null;

		while (pos < inputLength) {
			final char = input.fastCodeAt(pos);
			if (char == quote) {
				final tail = input.substring(segment, pos);
				pos++;
				if (value == null) return TString(tail);
				value.add(tail);
				return TString(value.toString());
			}
			if (isNewline(char)) break;
			if (char == "\\".code && quote == "\"".code) {
				value ??= new StringBuf();
				value.addSub(input, segment, pos - segment);
				parseEscape(value, false);
				segment = pos;
			} else {
				pos++;
			}
		}

		throw 'Unterminated string at position $start';
	}

	function parseMultilineString(quote:Int):TokenType {
		pos += 2; // skip remaining opening quotes
		final value = new StringBuf();

		// Trim one initial newline, including CRLF.
		if (pos < inputLength && input.fastCodeAt(pos) == "\r".code) pos++;
		if (pos < inputLength && input.fastCodeAt(pos) == "\n".code) pos++;

		while (pos + 2 < inputLength) {
			final char = input.fastCodeAt(pos);
			if (char == quote && input.fastCodeAt(pos + 1) == quote
				&& input.fastCodeAt(pos + 2) == quote) {
				pos += 3;
				// One or two extra quotes belong to the value.
				for (_ in 0...2) {
					if (pos >= inputLength || input.fastCodeAt(pos) != quote) break;
					value.addChar(quote);
					pos++;
				}
				return TString(value.toString());
			}

			if (char == "\r".code) {
				pos++;
				if (input.fastCodeAt(pos) == "\n".code) pos++;
				value.addChar("\n".code);
				continue;
			}
			if (char == "\\".code && quote == "\"".code) {
				parseEscape(value, true);
			} else {
				value.addChar(char);
				pos++;
			}
		}

		throw 'Unterminated multiline string at position $start';
	}

	function parseEscape(value:StringBuf, multiline:Bool):Void {
		pos++; // skip backslash
		if (pos >= inputLength) return;

		if (multiline) {
			var end = pos;
			var sawNewline = false;
			while (end < inputLength) {
				final char = input.fastCodeAt(end);
				if (isNewline(char)) sawNewline = true;
				else if (char != " ".code && char != "\t".code) break;
				end++;
			}
			if (sawNewline) {
				pos = end;
				return;
			}
		}

		final escaped = input.fastCodeAt(pos++);
		switch escaped {
			case "\n".code, "\r".code:
				throw 'Unexpected newline at position ${pos - 1}';
			case "b".code:
				value.addChar(8);
			case "t".code:
				value.addChar("\t".code);
			case "n".code:
				value.addChar("\n".code);
			case "f".code:
				value.addChar(12);
			case "r".code:
				value.addChar("\r".code);
			case "e".code:
				value.addChar(27);
			case "u".code, "U".code, "x".code:
				final length = escaped == "u".code ? 4 : escaped == "U".code ? 8 : 2;
				var code = 0;
				for (_ in 0...length) {
					if (pos >= inputLength) throw 'Incomplete Unicode escape at position $pos';
					final c = input.fastCodeAt(pos++);
					code <<= 4;
					if (isDigit(c)) code |= c - "0".code;
					else if (c >= "A".code && c <= "F".code) code |= c - "A".code + 10;
					else if (c >= "a".code && c <= "f".code) code |= c - "a".code + 10;
					else throw 'Invalid Unicode escape at position $pos';
				}
				if (code < 0 || code > 0x10FFFF || (code >= 0xD800 && code <= 0xDFFF)) {
					throw 'Invalid Unicode code point at position $pos';
				}
				value.addChar(code);
			case "\\".code, "\"".code, "'".code:
				value.addChar(escaped);
			default:
				value.addChar("\\".code);
				value.addChar(escaped);
		}
	}
}

class TomlParser {
	var lexer:Lexer;
	var current:TokenType;
	var lookahead:TokenType;
	var position = 0;

	public function new() {}

	public static function parse(text:String):TOMLSection {
		return new TomlParser().parseFromString(text);
	}

	public function parseFromString(text:String):TOMLSection {
		lexer = new Lexer(text);
		current = lexer.next();
		position = lexer.start;
		lookahead = lexer.next();

		final root = new TOMLSection("root");
		var currentSection = root;

		while (current != TEof) {
			switch current {
				case TLeftBracket:
					currentSection = parseTable(root);
				case TBare(_), TString(_):
					final section = readPath(currentSection);
					final quoted = current.match(TString(_));
					final key = readName();
					advance(); // consume =
					final value = parseValue();
					if (quoted) section.keys.set(key, value);
					else section.addKey(key, value);
				case TComment(s):
					currentSection.addComment(s);
					advance();
				default:
					advance();
			}
		}

		lexer = null;
		return root;
	}

	function readName():String {
		final name = switch current {
			case TBare(s), TString(s): s;
			default: throw 'Expected a name at position $position';
		}
		advance();
		return name;
	}

	function readSection(parent:TOMLSection, isArray = false):TOMLSection {
		final quoted = current.match(TString(_));
		final name = readName();
		if (quoted) return parent.getChild(name, true, isArray);
		return parent.getSectionByName(name, true, isArray);
	}

	function readPath(section:TOMLSection):TOMLSection {
		while (lookahead == TDot) {
			section = readSection(section);
			if (section.isTable) section = section.subSections[section.subSections.length - 1];
			advance(); // consume .
		}
		return section;
	}

	function parseTable(root:TOMLSection):TOMLSection {
		advance(); // consume [
		final isArray = current == TLeftBracket;
		if (isArray) advance();

		final section = readSection(readPath(root), isArray);
		advance(); // consume ]
		if (isArray) advance();
		return section;
	}

	function parseValue():ValueType {
		return switch advance() {
			case TString(s): VString(s);
			case TBare(s): parseBareValue(s);
			case TComment(s): VComment(s);
			case TLeftBracket: parseArray();
			case TLeftBrace: parseInlineTable();
			default: VNull;
		}
	}

	static function parseBareValue(s:String):ValueType {
		switch s {
			case "true":
				return VBool(true);
			case "false":
				return VBool(false);
			case "null":
				return VNull;
			case "inf", "+inf":
				return VFloat(Math.POSITIVE_INFINITY);
			case "-inf":
				return VFloat(Math.NEGATIVE_INFINITY);
			case "nan", "+nan", "-nan":
				return VFloat(Math.NaN);
		}

		if (s.length == 10 && s.fastCodeAt(4) == "-".code && ~/^\d{4}-\d{2}-\d{2}$/.match(s)) {
			return VDate(Date.fromString(s));
		}

		if (s.indexOf("_") >= 0) s = s.replace("_", "");
		if (s.indexOf(".") >= 0) return VFloat(Std.parseFloat(s));
		if (s.length > 2 && s.fastCodeAt(0) == "0".code) {
			switch s.fastCodeAt(1) {
				case "x".code:
					return VInt(Std.parseInt(s));
				case "b".code, "o".code:
					final shift = s.fastCodeAt(1) == "b".code ? 1 : 3;
					var n = 0;
					for (i in 2...s.length) n = (n << shift) | (s.fastCodeAt(i) - "0".code);
					return VInt(n);
			}
		}
		if (s.indexOf("e") >= 0 || s.indexOf("E") >= 0) {
			return VFloat(Std.parseFloat(s));
		}
		final n = Std.parseInt(s);
		return n == null ? VNull : VInt(n);
	}

	function nextEntry(end:TokenType):Bool {
		while (true) {
			switch current {
				case TNewline, TComment(_), TComma:
					advance();
				case TEof:
					return false;
				case token if (token == end):
					advance();
					return false;
				default:
					return true;
			}
		}
	}

	function parseArray():ValueType {
		final values = [];
		while (nextEntry(TRightBracket))
			values.push(parseValue());
		return VArray(values);
	}

	function parseInlineTable():ValueType {
		final map:Map<String, ValueType> = [];
		while (nextEntry(TRightBrace)) {
			var target = map;
			var key = readName();
			while (current == TDot) {
				advance();
				switch target.get(key) {
					case VMap(child):
						target = child;
					default:
						final child = new Map();
						target.set(key, VMap(child));
						target = child;
				}
				key = readName();
			}
			advance(); // consume =
			target.set(key, parseValue());
		}
		return VMap(map);
	}

	function advance():TokenType {
		final token = current;
		current = lookahead;
		position = lexer.start;
		lookahead = lexer.next();
		return token;
	}
}

class TOMLSection {
	static final quoteKey = ~/[^A-Za-z0-9_-]/;
	static final escapeChar = ~/["\\\x00-\x1F\x7F]/g;

	public final subSections:Array<TOMLSection> = [];
	public final keys:Map<String, ValueType> = [];
	public final comments:Array<String> = [];
	public var name:String;
	public var isTable = false;

	public function new(name:String) {
		this.name = name;
	}

	public function addKey(key:String, value:ValueType):Void {
		final dotPos = key.indexOf(".");
		if (dotPos != -1) {
			final prefix = key.substring(0, dotPos);
			final suffix = key.substring(dotPos + 1);
			final section = getSectionByName(prefix);
			section.addKey(suffix, value);
		} else {
			keys.set(key, value);
		}
	}

	public function addComment(comment:String):Void {
		comments.push(comment);
	}

	public function getSectionByName(name:String, doCreate = true, createAsTable = false):TOMLSection {
		final dot = name.indexOf(".");
		if (dot == -1) return getChild(name, doCreate, createAsTable);
		final child = getChild(name.substring(0, dot), doCreate, false);
		return child?.getSectionByName(name.substring(dot + 1), doCreate, createAsTable);
	}

	@:allow(toml)
	function getChild(name:String, doCreate:Bool, createAsTable:Bool):TOMLSection {
		var child:TOMLSection = null;
		for (section in subSections) {
			if (section.name != name) continue;
			child = section;
			break;
		}
		if (child == null) {
			if (!doCreate) return null;
			child = new TOMLSection(name);
			subSections.push(child);
		}
		if (!createAsTable) return child;
		child.isTable = true;
		final entry = new TOMLSection(name);
		child.subSections.push(entry);
		return entry;
	}

	public function getValue():Dynamic {
		if (isTable) return subSections.map(section -> section.getValue());

		final result = [for (key => value in keys) key => value.valueToDynamic()];
		for (section in subSections)
			result.set(section.name, section.getValue());
		return result;
	}

	public function prettyPrint():String {
		final output = new StringBuf();
		writeSection(output, name == "" || name == "root" ? "" : formatKey(name), false);
		return output.toString();
	}

	static inline function formatKey(key:String):String {
		return key == "" || quoteKey.match(key) ? quote(key) : key;
	}

	static function quote(s:String):String {
		if (escapeChar.match(s)) {
			s = escapeChar.map(s, r -> switch r.matched(0) {
				case '"': '\\"';
				case "\\": "\\\\";
				case "\n": "\\n";
				case "\r": "\\r";
				case "\t": "\\t";
				case c: "\\u" + StringTools.hex(c.fastCodeAt(0), 4);
			});
		}
		return '"' + s + '"';
	}

	static function formatFloat(f:Float):String {
		if (Math.isNaN(f)) return "nan";
		if (!Math.isFinite(f)) return f < 0 ? "-inf" : "inf";
		if (f == 0 && 1 / f < 0) return "-0.0";
		final s = Std.string(f);
		return s.indexOf(".") < 0 && s.indexOf("e") < 0 && s.indexOf("E") < 0 ? s + ".0" : s;
	}

	function writeSection(output:StringBuf, path:String, arrayEntry:Bool):Void {
		if (path != "") output.add(arrayEntry ? '[[$path]]\n' : '[$path]\n');
		for (comment in comments) output.add("#" + comment + "\n");

		for (key => value in keys) {
			switch value {
				case VComment(s):
					output.add("#" + s + "\n");
				default:
					output.add(formatKey(key));
					output.add(" = ");
					switch value {
						case VString(s) if (!escapeChar.match(s)):
							output.add('"');
							output.add(s);
							output.add('"');
						default:
							output.add(valueToString(value));
					}
					output.add("\n");
			}
		}

		for (section in subSections) {
			final key = formatKey(section.name);
			final childPath = path == "" ? key : path + "." + key;
			if (section.isTable) {
				for (entry in section.subSections) {
					output.add("\n");
					entry.writeSection(output, childPath, true);
				}
			} else {
				output.add("\n");
				section.writeSection(output, childPath, false);
			}
		}
	}

	function valueToString(value:ValueType):String {
		return switch value {
			case VInt(i): Std.string(i);
			case VFloat(f): formatFloat(f);
			case VString(s): quote(s);
			case VBool(b): b ? "true" : "false";
			case VDate(d): DateTools.format(d, "%Y-%m-%d");
			case VArray(a): "[" + a.map(valueToString).join(", ") + "]";
			case VMap(m):
				final pairs = [
					for (k => v in m) formatKey(k) + " = " + valueToString(v)
				];
				"{ " + pairs.join(", ") + " }";
			case VComment(s): "#" + s;
			case VNull: "null";
		}
	}
}

private class ValueTypeTools {
	public static function valueToDynamic(value:ValueType):Dynamic {
		return switch value {
			case VInt(i): i;
			case VFloat(f): f;
			case VString(s), VComment(s): s;
			case VBool(b): b;
			case VDate(d): d;
			case VArray(a): a.map(valueToDynamic);
			case VMap(m): [for (k => v in m) k => valueToDynamic(v)];
			case VNull, null: null;
		}
	}
}
