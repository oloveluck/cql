// Check.java — the bridge to ANTLR for tests/antlr-test.rkt. It decides nothing: it reads one
// file of texts (each ended by a line holding only the mark given as the second argument), runs
// on each the lexer and the parser ANTLR generated from the official cql.g4 (start rule
// `library`), and prints one line a text:
//
//   <n> <offset of the first text no lexer rule matches, or -> <the parser's syntax errors>
//       <where its first one is: the offending token's offset, `end` at the end of the text, or ->
//       <the farthest token the parser had looked at when it reported that error, the same way>
//       <tree> TAB <tokens>
//
// (ANTLR reports an error at the token where the rule it gave up began to look, which can stand
// before the token no alternative survived: the farthest token looked at is that one.)
//
// The tree is every rule context as (Name start stop child …): Name the context's class without
// `Context` (an alternative's label where it has one, else the rule's name), start and stop the
// character offsets of its first and last token (-1 -1 for a context of no token). Each token is
// TYPE:start:stop (a keyword or mark by its own text, with spaces written `_`). The Racket test
// compares.
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Paths;
import org.antlr.v4.runtime.*;
import org.antlr.v4.runtime.tree.*;

public class Check {
  static int firstLexError;
  static String firstSyntaxError, farthestThen;

  // a token stream that remembers the farthest token it was asked for
  static class Watched extends CommonTokenStream {
    int farthest = -1;
    Watched(TokenSource source) { super(source); }
    @Override public Token LT(int k) {
      Token t = super.LT(k);
      if (t != null && k > 0 && t.getTokenIndex() > farthest) farthest = t.getTokenIndex();
      return t;
    }
  }
  static String place(Token k) { return k.getType() == Token.EOF ? "end" : Integer.toString(k.getStartIndex()); }

  static void tree(ParseTree t, StringBuilder out) {
    if (t instanceof ParserRuleContext) {
      ParserRuleContext c = (ParserRuleContext) t;
      String name = c.getClass().getSimpleName();
      if (name.endsWith("Context")) name = name.substring(0, name.length() - 7);
      Token a = c.getStart(), b = c.getStop();
      boolean empty = a == null || b == null || b.getStopIndex() < a.getStartIndex() || a.getType() == Token.EOF;
      out.append('(').append(name).append(' ').append(empty ? -1 : a.getStartIndex()).append(' ').append(empty ? -1 : b.getStopIndex());
      for (int i = 0; i < t.getChildCount(); i++) { ParseTree k = t.getChild(i); if (k instanceof ParserRuleContext) { out.append(' '); tree(k, out); } }
      out.append(')');
    }
  }

  public static void main(String[] args) throws Exception {
    String all = new String(Files.readAllBytes(Paths.get(args[0])), StandardCharsets.UTF_8);
    String[] texts = all.split("\n" + java.util.regex.Pattern.quote(args[1]) + "\n", -1);
    StringBuilder out = new StringBuilder();
    for (int n = 0; n + 1 < texts.length; n++) {
      String text = texts[n];
      firstLexError = -1;
      cqlLexer lexer = new cqlLexer(CharStreams.fromString(text));
      lexer.removeErrorListeners();
      lexer.addErrorListener(new BaseErrorListener() {
        @Override public void syntaxError(Recognizer<?, ?> r, Object symbol, int line, int column, String message, RecognitionException e) {
          if (firstLexError < 0) firstLexError = ((Lexer) r)._tokenStartCharIndex;
        }
      });
      final Watched tokens = new Watched(lexer);
      cqlParser parser = new cqlParser(tokens);
      parser.removeErrorListeners();
      firstSyntaxError = "-"; farthestThen = "-";
      parser.addErrorListener(new BaseErrorListener() {
        @Override public void syntaxError(Recognizer<?, ?> r, Object symbol, int line, int column, String message, RecognitionException e) {
          if (firstSyntaxError.equals("-")) {
            firstSyntaxError = place((Token) symbol);
            farthestThen = tokens.farthest < 0 ? firstSyntaxError : place(tokens.get(tokens.farthest));
          }
        }
      });
      ParseTree t = parser.library();
      out.append(n).append(' ').append(firstLexError < 0 ? "-" : Integer.toString(firstLexError)).append(' ')
         .append(parser.getNumberOfSyntaxErrors()).append(' ').append(firstSyntaxError).append(' ').append(farthestThen).append(' ');
      tree(t, out);
      tokens.fill();
      out.append("\t");
      Vocabulary names = lexer.getVocabulary();
      for (Token k : tokens.getTokens()) {
        if (k.getType() == Token.EOF || k.getChannel() != Token.DEFAULT_CHANNEL) continue;
        String name = names.getSymbolicName(k.getType());
        out.append(' ').append(name != null ? name : k.getText().replace(' ', '_')).append(':').append(k.getStartIndex()).append(':').append(k.getStopIndex());
      }
      out.append('\n');
      if (out.length() > (1 << 20)) { System.out.print(out); out.setLength(0); }
    }
    System.out.print(out);
  }
}
