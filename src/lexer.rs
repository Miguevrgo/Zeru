use std::borrow::Cow;
use std::num::IntErrorKind;

use crate::errors::Span;
use crate::token::Token;

pub struct Lexer<'a> {
    src: &'a str,
    bytes: &'a [u8],
    offset: usize,
    base: usize,
    after_dot: bool,
    collect_comments: bool,
    pub comments: Vec<Span>,
    /// Each `/*` inside a block comment, which starts nothing, with where
    /// that comment ends.
    pub nested: Vec<(Span, usize)>,
    /// Where each line's first token starts, with its column.
    pub line_firsts: Vec<(usize, usize)>,
    line_start: Option<usize>,
}

impl<'a> Lexer<'a> {
    /// Lex a slice of a larger buffer, reporting spans as offsets into that
    /// buffer, so each file can be lexed on its own and still be located in
    /// the whole program.
    pub fn at(input: &'a str, start: usize) -> Self {
        Self {
            src: input,
            bytes: input.as_bytes(),
            offset: 0,
            base: start,
            after_dot: false,
            collect_comments: false,
            comments: Vec::new(),
            nested: Vec::new(),
            line_firsts: Vec::new(),
            line_start: Some(start),
        }
    }

    pub fn with_comments(input: &'a str, start: usize) -> Self {
        let mut lexer = Self::at(input, start);
        lexer.collect_comments = true;
        lexer
    }

    fn pos(&self) -> usize {
        self.base + self.offset
    }

    fn peek(&self) -> Option<u8> {
        self.bytes.get(self.offset).copied()
    }

    fn second(&self) -> Option<u8> {
        self.bytes.get(self.offset + 1).copied()
    }

    fn advance(&mut self) -> Option<u8> {
        let b = *self.bytes.get(self.offset)?;
        self.offset += 1;
        if b == b'\n' {
            self.line_start = Some(self.pos());
        }
        Some(b)
    }

    fn advance_char(&mut self) -> Option<char> {
        let ch = self.src[self.offset..].chars().next()?;
        self.offset += ch.len_utf8();
        if ch == '\n' {
            self.line_start = Some(self.pos());
        }
        Some(ch)
    }

    /// Skip whitespace and comments. `Err` carries where a block comment that
    /// never closes began.
    fn skip_whitespace(&mut self) -> Result<(), usize> {
        while let Some(b) = self.peek() {
            match b {
                b' ' | b'\t' | b'\n' | b'\r' => {
                    self.advance();
                }
                b'/' => match self.second() {
                    Some(b'/') => {
                        let start = self.pos();
                        self.offset += 2;
                        while self.peek().is_some_and(|c| c != b'\n') {
                            self.offset += 1;
                        }
                        if self.collect_comments {
                            self.comments.push(Span::new(start, self.pos()));
                        }
                    }
                    Some(b'*') => {
                        let start = self.pos();
                        self.offset += 2;
                        let mut inner = None;
                        loop {
                            let at = self.pos();
                            match self.advance() {
                                Some(b'*') if self.eat(b'/') => {
                                    if self.collect_comments {
                                        self.comments.push(Span::new(start, self.pos()));
                                    }
                                    if let Some(inner) = inner {
                                        self.nested.push((inner, self.pos()));
                                    }
                                    break;
                                }
                                Some(b'/') if self.peek() == Some(b'*') && inner.is_none() => {
                                    inner = Some(Span::new(at, at + 2));
                                }
                                Some(_) => {}
                                None => return Err(start),
                            }
                        }
                    }
                    _ => return Ok(()),
                },
                _ => return Ok(()),
            }
        }
        Ok(())
    }

    fn eat(&mut self, b: u8) -> bool {
        let next = self.peek() == Some(b);
        if next {
            self.advance();
        }
        next
    }

    fn match_next(&mut self, expected: u8, if_match: Token, default: Token) -> Token {
        if self.eat(expected) {
            if_match
        } else {
            default
        }
    }

    pub fn tokens(&mut self) -> Vec<(Token, Span)> {
        let mut tokens = Vec::with_capacity(self.bytes.len() / 5 + 1);
        loop {
            let next = self.next_token();
            let done = next.0 == Token::Eof;
            tokens.push(next);
            if done {
                return tokens;
            }
        }
    }

    fn next_token(&mut self) -> (Token, Span) {
        if let Err(start) = self.skip_whitespace() {
            let message = "Unterminated block comment".to_string();
            return (Token::Illegal(message), Span::new(start, start + 2));
        }

        let start_off = self.offset;
        let start_pos = self.pos();
        if let Some(line) = self.line_start.take() {
            self.line_firsts.push((start_pos, start_pos - line));
        }

        let Some(b) = self.advance() else {
            return (Token::Eof, Span::new(start_pos, start_pos + 1));
        };

        let token = match b {
            b'=' if self.eat(b'=') => Token::Eq,
            b'=' if self.eat(b'>') => Token::Arrow,
            b'=' => Token::Assign,
            b'!' => self.match_next(b'=', Token::NotEq, Token::Bang),
            b'+' if self.eat(b'%') => self.match_next(b'=', Token::PlusWrapEq, Token::PlusWrap),
            b'-' if self.eat(b'%') => self.match_next(b'=', Token::MinusWrapEq, Token::MinusWrap),
            b'*' if self.eat(b'%') => self.match_next(b'=', Token::StarWrapEq, Token::StarWrap),
            b'+' => self.match_next(b'=', Token::PlusEq, Token::Plus),
            b'-' => self.match_next(b'=', Token::MinusEq, Token::Minus),
            b'*' => self.match_next(b'=', Token::StarEq, Token::Star),
            b'/' => self.match_next(b'=', Token::SlashEq, Token::Slash),
            b'%' => self.match_next(b'=', Token::ModEq, Token::Mod),
            b'^' => self.match_next(b'=', Token::BitXorEq, Token::BitXor),
            b'&' if self.eat(b'=') => Token::BitAndEq,
            b'&' => self.match_next(b'&', Token::And, Token::BitAnd),
            b'|' if self.eat(b'=') => Token::BitOrEq,
            b'|' => self.match_next(b'|', Token::Or, Token::BitOr),
            b'<' if self.eat(b'=') => Token::Leq,
            b'<' if self.eat(b'<') => self.match_next(b'=', Token::BitLShiftEq, Token::ShiftLeft),
            b'<' => Token::Lt,
            b'>' if self.eat(b'=') => Token::Geq,
            b'>' if self.eat(b'>') => self.match_next(b'=', Token::BitRShiftEq, Token::ShiftRight),
            b'>' => Token::Gt,
            b'(' => Token::LParen,
            b')' => Token::RParen,
            b'{' => Token::LBrace,
            b'}' => Token::RBrace,
            b'[' => Token::LBracket,
            b']' => Token::RBracket,
            b':' => self.match_next(b':', Token::DoubleColon, Token::Colon),
            b';' => Token::Semicolon,
            b',' => Token::Comma,
            b'.' if self.eat(b'.') => self.match_next(b'=', Token::DotDotEq, Token::DotDot),
            b'.' => Token::Dot,
            b'?' => Token::Question,
            b'#' => match self.read_identifier(start_off) {
                Token::Identifier(word) => {
                    Token::Illegal(format!("Unexpected '{word}', expected '#test'"))
                }
                tests => tests,
            },

            b'"' => self.read_string(),
            b'\'' => self.read_char(),
            b'`' => self.read_raw_string(),

            b'a'..=b'z' | b'A'..=b'Z' | b'_' => self.read_identifier(start_off),
            b'0'..=b'9' if self.after_dot => {
                let digits = self.read_digits(start_off, |c| c.is_ascii_digit());
                Self::int_token(&digits, 10)
            }
            b'0'..=b'9' => self.read_number(start_off),

            _ => {
                self.offset = start_off;
                let ch = self.advance_char().unwrap();
                Token::Illegal(format!("Unexpected character '{ch}'"))
            }
        };
        self.after_dot = token == Token::Dot;
        (token, Span::new(start_pos, self.pos()))
    }

    fn read_identifier(&mut self, start_off: usize) -> Token {
        while self
            .peek()
            .is_some_and(|b| b.is_ascii_alphanumeric() || b == b'_')
        {
            self.offset += 1;
        }

        match &self.src[start_off..self.offset] {
            "fn" => Token::Fn,
            "var" => Token::Var,
            "const" => Token::Const,
            "if" => Token::If,
            "else" => Token::Else,
            "import" => Token::Import,
            "while" => Token::While,
            "return" => Token::Return,
            "for" => Token::For,
            "in" => Token::In,
            "break" => Token::Break,
            "continue" => Token::Continue,
            "as" => Token::As,
            "pub" => Token::Pub,
            "#test" => Token::Tests,
            "struct" => Token::Struct,
            "enum" => Token::Enum,
            "trait" => Token::Trait,
            "str" => Token::Str,
            "match" => Token::Match,
            "default" => Token::Default,
            "self" => Token::SelfTok,
            "true" => Token::True,
            "false" => Token::False,
            "asm" => Token::Asm,
            "volatile" => Token::Volatile,
            "None" => Token::None,

            word => Token::Identifier(word.to_string()),
        }
    }

    fn scan_digits(&mut self, is_digit: fn(u8) -> bool) -> bool {
        let mut has_sep = false;
        while let Some(b) = self.peek() {
            if is_digit(b) {
                self.offset += 1;
            } else if b == b'_' {
                has_sep = true;
                self.offset += 1;
            } else {
                break;
            }
        }
        has_sep
    }

    fn read_digits(&mut self, start_off: usize, is_digit: fn(u8) -> bool) -> Cow<'a, str> {
        let has_sep = self.scan_digits(is_digit);
        let raw = &self.src[start_off..self.offset];
        if !has_sep {
            Cow::Borrowed(raw)
        } else {
            Cow::Owned(raw.chars().filter(|&c| c != '_').collect())
        }
    }

    fn read_number(&mut self, start_off: usize) -> Token {
        if self.bytes[start_off] == b'0'
            && let Some(b) = self.peek()
        {
            let radix = match b {
                b'x' => 16,
                b'b' => 2,
                b'o' => 8,
                _ => 0,
            };
            if radix != 0 {
                self.offset += 1;
                let digits = self.read_digits(self.offset, |c| c.is_ascii_alphanumeric());
                return Self::int_token(&digits, radix);
            }
        }

        let decimal = |c: u8| c.is_ascii_digit();
        let mut has_sep = self.scan_digits(decimal);
        let mut float = false;
        if self.peek() == Some(b'.') && self.second().is_some_and(decimal) {
            self.offset += 1;
            has_sep |= self.scan_digits(decimal);
            float = true;
        }
        if matches!(self.peek(), Some(b'e' | b'E'))
            && self
                .second()
                .is_some_and(|c| c.is_ascii_digit() || c == b'-' || c == b'+')
        {
            self.offset += 1;
            if matches!(self.peek(), Some(b'-' | b'+')) {
                self.offset += 1;
            }
            has_sep |= self.scan_digits(decimal);
            float = true;
        }

        let raw = &self.src[start_off..self.offset];
        let literal: Cow<'a, str> = if !has_sep {
            Cow::Borrowed(raw)
        } else {
            Cow::Owned(raw.chars().filter(|&c| c != '_').collect())
        };

        if !float {
            return Self::int_token(&literal, 10);
        }
        match literal.parse::<f64>() {
            Ok(value) if value.is_finite() => Token::Float(value),
            Ok(_) => Token::Illegal(format!("Float literal '{literal}' is out of range")),
            Err(_) => Token::Illegal(format!("Malformed number '{literal}'")),
        }
    }

    /// An integer literal carries its magnitude: a minus sign is an operator,
    /// and the analyser decides whether the value suits its type.
    fn int_token(digits: &str, radix: u32) -> Token {
        match u64::from_str_radix(digits, radix) {
            Ok(value) => Token::Int(value),
            Err(e) if *e.kind() == IntErrorKind::PosOverflow => {
                Token::Illegal(format!("Integer literal '{digits}' is out of range"))
            }
            Err(_) if digits.is_empty() => {
                Token::Illegal(format!("Base {radix} literal has no digits"))
            }
            Err(_) => Token::Illegal(format!("Invalid digit in base {radix} literal '{digits}'")),
        }
    }

    fn read_string(&mut self) -> Token {
        let mut bytes = Vec::new();
        let mut problem = None;
        let mut chunk = self.offset;

        while let Some(b) = self.peek() {
            match b {
                b'"' => {
                    bytes.extend_from_slice(&self.bytes[chunk..self.offset]);
                    self.offset += 1;
                    return match problem {
                        Some(message) => Token::Illegal(message),
                        None => Token::StringLit(bytes),
                    };
                }
                b'\\' => {
                    bytes.extend_from_slice(&self.bytes[chunk..self.offset]);
                    self.offset += 1;
                    match self.read_escape() {
                        Ok(byte) => bytes.push(byte),
                        Err(message) => {
                            problem.get_or_insert(message);
                        }
                    }
                    chunk = self.offset;
                }
                _ => {
                    self.advance();
                }
            }
        }

        Token::Illegal("Unterminated String".to_string())
    }

    fn read_escape(&mut self) -> Result<u8, String> {
        Ok(match self.advance_char() {
            Some('n') => b'\n',
            Some('t') => b'\t',
            Some('r') => b'\r',
            Some('0') => 0,
            Some('"') => b'"',
            Some('\'') => b'\'',
            Some('\\') => b'\\',
            Some('x') => {
                let mut value = 0u32;
                for _ in 0..2 {
                    let Some(digit) = self.peek().and_then(|b| (b as char).to_digit(16)) else {
                        return Err("'\\x' takes two hex digits, as in '\\x41'".to_string());
                    };
                    self.offset += 1;
                    value = value * 16 + digit;
                }
                if value > 0x7F {
                    return Err(format!("'\\x{value:02X}' is not ASCII"));
                }
                value as u8
            }
            Some(c) => {
                return Err(format!(
                    "Unknown escape sequence '\\{c}', expected one of \\n \\t \\r \\0 \\x \\' \\\" \\\\"
                ));
            }
            None => return Err("Unterminated escape".to_string()),
        })
    }

    /// `'a'` or `'\n'`: the value of one ASCII character, typed like any
    /// other integer literal.
    fn read_char(&mut self) -> Token {
        let value = match self.advance_char() {
            Some('\\') => self.read_escape(),
            Some('\'') => return Token::Illegal("Empty character literal".to_string()),
            None => return Token::Illegal("Unterminated character literal".to_string()),
            Some(c) if c.is_ascii() => Ok(c as u8),
            Some(_) => Err("Non-ASCII character literal".to_string()),
        };
        if self.peek() != Some(b'\'') {
            while let Some(b) = self.peek().filter(|&b| b != b'\n') {
                self.advance();
                if b == b'\'' {
                    return Token::Illegal("A character literal holds one character".to_string());
                }
            }
            return Token::Illegal("Unterminated character literal".to_string());
        }
        self.offset += 1;
        value.map_or_else(Token::Illegal, |byte| Token::Int(u64::from(byte)))
    }

    fn read_raw_string(&mut self) -> Token {
        let start = self.offset;
        while let Some(b) = self.advance() {
            if b == b'`' {
                return Token::StringLit(self.bytes[start..self.offset - 1].to_vec());
            }
        }

        Token::Illegal("Unterminated raw string".to_string())
    }
}
