// Check.java — the bridge to ANTLR for tests/antlr-test.rkt. It decides nothing: for each text of
// the file it is given (the texts one after another, the character U+0001 between them; the n-th
// from 0) it runs the lexer and the parser ANTLR generated from
// parser/FSHLexer.g4 and parser/FSH.g4 (SUSHI's own grammar, as vendored) over the rule `doc` and
// prints one line,
//
//   <n> <offset of the first text no lexer rule matches, or -> <the parser's syntax errors>
//       <where its first one is: the offending token's offset, `end` at the end of the text, or ->
//       <tree> | <tokens>
//
// the tree as the rules' names nested as the parse nests them with each token by its kind's name,
// each token of the default channel as KIND:start:stop (offsets in characters). The Racket test
// compares.
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Paths;
import org.antlr.v4.runtime.*;
import org.antlr.v4.runtime.tree.*;

public class Check {
  static int firstLexError;
  static String firstSyntaxError;

  static void tree(ParseTree t, Parser p, Vocabulary names, StringBuilder out) {
    if (t instanceof ParserRuleContext) {
      out.append('(').append(p.getRuleNames()[((ParserRuleContext) t).getRuleIndex()]);
      for (int i = 0; i < t.getChildCount(); i++) { out.append(' '); tree(t.getChild(i), p, names, out); }
      out.append(')');
    } else if (t instanceof ErrorNode) {
      out.append("ERROR");
    } else if (t instanceof TerminalNode) {
      Token k = ((TerminalNode) t).getSymbol();
      out.append(k.getType() == Token.EOF ? "EOF" : names.getSymbolicName(k.getType()));
    }
  }

  public static void main(String[] args) throws Exception {
    String[] texts = new String(Files.readAllBytes(Paths.get(args[0])), StandardCharsets.UTF_8).split(String.valueOf((char) 1), -1);
    StringBuilder out = new StringBuilder();
    for (int n = 0; n < texts.length; n++) {
      String text = texts[n];
      firstLexError = -1;
      FSHLexer lexer = new FSHLexer(CharStreams.fromString(text));
      lexer.removeErrorListeners();
      lexer.addErrorListener(new BaseErrorListener() {
        @Override public void syntaxError(Recognizer<?, ?> r, Object symbol, int line, int column, String message, RecognitionException e) {
          if (firstLexError < 0) firstLexError = ((Lexer) r)._tokenStartCharIndex;
        }
      });
      CommonTokenStream tokens = new CommonTokenStream(lexer);
      FSHParser parser = new FSHParser(tokens);
      parser.removeErrorListeners();
      firstSyntaxError = "-";
      parser.addErrorListener(new BaseErrorListener() {
        @Override public void syntaxError(Recognizer<?, ?> r, Object symbol, int line, int column, String message, RecognitionException e) {
          if (firstSyntaxError.equals("-")) {
            Token k = (Token) symbol;
            firstSyntaxError = k.getType() == Token.EOF ? "end" : Integer.toString(k.getStartIndex());
          }
        }
      });
      ParseTree t = parser.doc();
      Vocabulary names = lexer.getVocabulary();
      out.append(n).append(' ').append(firstLexError < 0 ? "-" : Integer.toString(firstLexError)).append(' ')
         .append(parser.getNumberOfSyntaxErrors()).append(' ').append(firstSyntaxError).append(' ');
      tree(t, parser, names, out);
      out.append(" |");
      for (Token k : tokens.getTokens()) {
        if (k.getType() == Token.EOF || k.getChannel() != Token.DEFAULT_CHANNEL) continue;
        out.append(' ').append(names.getSymbolicName(k.getType())).append(':').append(k.getStartIndex()).append(':').append(k.getStopIndex());
      }
      out.append('\n');
    }
    System.out.write(out.toString().getBytes(StandardCharsets.UTF_8));
    System.out.flush();
  }
}
