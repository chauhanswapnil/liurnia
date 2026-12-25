use crate::position::{Diagnostic, Span};
use crate::token::{Token, TokenKind, TokenType};

pub struct Parser<'a> {
    tokens: &'a [Token],
    cursor: usize,
    diagnostics: Vec<Diagnostic>,
}

impl<'a> Parser<'a> {
    pub fn new(tokens: &'a [Token]) -> Self {
        Parser {
            tokens,
            cursor: 0,
            diagnostics: Vec::new(),
        }
    }

    // Placed right after the last token, so errors at the end of the file point there.
    fn eof_token(&self) -> Token {
        let span = match self.tokens.last() {
            Some(last) => Span::new_unchecked(last.span.end, last.span.end),
            None => Span::empty(),
        };
        Token {
            token_type: TokenType::Eof,
            span,
        }
    }

    pub fn peek_token(&self) -> Token {
        self.tokens
            .get(self.cursor)
            .cloned()
            .unwrap_or_else(|| self.eof_token())
    }

    pub fn peek(&self) -> TokenKind {
        match self.tokens.get(self.cursor) {
            Some(token) => (&token.token_type).into(),
            None => TokenKind::Eof,
        }
    }

    pub fn check(&self, match_token: TokenKind) -> bool {
        let token = self.peek();
        token == match_token
    }

    pub fn advance(&mut self) -> Token {
        let token = self.peek_token();
        if !self.is_eof() {
            self.cursor += 1;
        }
        token
    }

    pub fn expect(&mut self, expected: TokenKind) -> Result<Token, ()> {
        let token = self.advance();
        if TokenKind::from(&token.token_type) == expected {
            Ok(token)
        } else {
            self.error(
                &format!("Expected {} got {}", expected, token.token_type),
                token.span,
            );
            Err(())
        }
    }

    pub fn optionally(&mut self, expected: TokenKind) -> Result<bool, ()> {
        let token = self.peek();
        if token == expected {
            self.expect(expected)?;
            Ok(true)
        } else {
            Ok(false)
        }
    }

    pub fn is_eof(&self) -> bool {
        self.check(TokenKind::Eof)
    }

    pub fn diagnostics(&self) -> &[Diagnostic] {
        &self.diagnostics
    }

    pub fn error(&mut self, message: &str, span: Span) {
        self.diagnostics.push(Diagnostic {
            message: message.to_string(),
            span,
        });
    }
}

#[cfg(test)]
mod tests {
    use super::Parser;
    use crate::position::Span;
    use crate::token::TokenKind;
    use crate::tokenizer::tokenize_with_context;

    #[test]
    fn test_eof_error_points_after_last_token() {
        let tokens = tokenize_with_context("a\n  b\n\n");
        let mut parser = Parser::new(&tokens);
        parser.advance();
        parser.advance();
        assert!(parser.expect(TokenKind::Semicolon).is_err());
        assert_eq!(
            parser.diagnostics()[0].span,
            Span::easy_span_create((2, 3), (2, 3))
        );
    }

    #[test]
    fn test_eof_in_empty_input() {
        let parser = Parser::new(&[]);
        assert!(parser.is_eof());
        assert_eq!(parser.peek_token().span, Span::empty());
    }
}
