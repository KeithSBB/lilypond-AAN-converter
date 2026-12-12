\version "2.24.4"
\include "aaan-convert.ly"

% A text script other than a Stradella quality (M/maj, m/min, 7, d/dim/o)
% stays on the note.  It must not abort \aaan-convert, \aaan-text, or either
% extract.  Recognized marks still select the row.  An unterminated spanner
% or a LilyPond warning fails this file.
#(ly:set-option 'warning-as-error #t)

#(define (squash text)
   (string-join (string-tokenize text) " "))

#(define (lily-text music)
   (let ((port (open-output-string)))
     (display-lily-music music port)
     (squash (get-output-string port))))

#(define (assert-same title got want)
   (let ((got-text (lily-text got))
         (want-text (lily-text want)))
     (format #t "\n===== ~a =====\n~a\n" title got-text)
     (if (not (string=? got-text want-text))
         (ly:error "AAAN annotation mismatch: ~a\n got:  ~a\n want: ~a"
                   title got-text want-text))))

#(define (markup-strings value)
   (cond
    ((string? value) (list value))
    ((pair? value)
     (append (markup-strings (car value))
             (markup-strings (cdr value))))
    (else '())))

#(define (shown-text str)
   (string-concatenate (markup-strings (aaan-text str))))

#(define (expect-text actual expected)
   (if (equal? actual expected)
       (format #t "text OK ~s\n" expected)
       (ly:error "text mismatch: expected ~s, got ~s" expected actual)))

% c4 is below the middle line, so it is a bass note.  b4 is a chord button.
% 7sus2, rit., foo, accent, a parenthetical, and a markup are not rows.
% M, m, and d beside another script still select the row.
plain = \absolute {
  c4^"rit."
  c4_"foo"
  c4^"accent"
  b4^"accent"
  b4^"7sus2"
  b4^"M"^"solo"
  b4^"m"_"bar"
  <e, b>4^"rit."
  <e, b^"d"^"accent">4
  e,4_"_"
  f4^\markup { rit. }
  f4^"(Re7sus2)"
  <g, g^"M"^"fine">4
}

% English is the default.  \aaan-text leaves these words as written.
#(expect-text (shown-text "rit.") "rit.")
#(expect-text (shown-text "7sus2") "7sus2")
#(expect-text (shown-text "foo") "foo")
#(expect-text (shown-text "accent") "accent")

#(assert-same "english convert"
   #{ \aaan-convert \plain #}
   #{ \absolute {
        c4^"rit."
        c4_"foo"
        c4^"accent"
        <b dis' fis'>4^"accent"
        <b dis' fis'>4^"7sus2"
        <b dis' fis'>4^"M"^"solo"
        <b d' fis'>4^"m"_"bar"
        <e, b d' fis'>4^"rit."
        <e, b d' f'>4^"d"^"accent"
        e,4_"_"
        <a c' f'>4^\markup { rit. }
        <a c' f'>4^"(Re7sus2)"
        <g, g b d'>4^"M"^"fine"
      } #})

#(assert-same "english bass"
   #{ \aaan-extract-bass \plain #}
   #{ \absolute {
        c4^"rit." c4_"foo" c4^"accent"
        r4 r4 r4 r4
        e,4^"rit." e,4 e,4_"_"
        r4 r4 g,4
      } #})

#(assert-same "english chords"
   #{ \aaan-extract-chords \plain #}
   #{ \absolute {
        r4 r4 r4
        <b dis' fis'>4^"accent"
        <b dis' fis'>4^"7sus2"
        <b dis' fis'>4^"M"^"solo"
        <b d' fis'>4^"m"_"bar"
        <b d' fis'>4^"rit."
        <b d' f'>4^"d"^"accent"
        r4
        <a c' f'>4^\markup { rit. }
        <a c' f'>4^"(Re7sus2)"
        <g b d'>4^"M"^"fine"
      } #})

% Bound now, while the language is still English.  A \score is engraved
% after the whole file is read, which is after the Russian switch below.
englishScore = \aaan-convert \plain

\aaanLanguage #'russian

% Still not a dictionary word, so Russian mode leaves it alone.
#(expect-text (shown-text "rit.") "rit.")
#(expect-text (shown-text "7sus2") "7sus2")
#(expect-text (shown-text "foo") "foo")
#(expect-text (shown-text "Moderato") "Moderato")
#(expect-text (shown-text "Bayan") "Баян")

% A root bass immediately before each new chord avoids a cue, so the
% comparison is the spelled chord and its scripts.  _"_" becomes В.
% 7sus2 is not a row, so it is not replaced by a Russian letter.
russian = \absolute {
  c4^"rit."
  c4_"foo"
  c4^"accent"
  e,4_"_"
  b,4
  b4^"7sus2"
  b4^"M"^"solo"
  b,4
  b4^"m"_"bar"
  b,4
  <e, b^"d"^"accent">4
  f,4
  f4^\markup { rit. }
  f4^"(Re7sus2)"
  g,4
  <g, g>4^"7"^"fine"
}

#(assert-same "russian convert"
   #{ \aaan-convert \russian #}
   #{ \absolute {
        c4^"rit."
        c4_"foo"
        c4^"accent"
        e,4_"В"
        b,4
        <b dis' fis'>4^"7sus2"
        <b dis' fis'>4^"Б"^"solo"
        b,4
        <b d' fis'>4^"М"_"bar"
        b,4
        <e, b d' f'>4^"У"^"accent"
        f,4
        <a c' f'>4^\markup { rit. }
        <a c' f'>4^"(Re7sus2)"
        g,4
        <g, g b f'>4^"7"^"fine"
      } #})

% Extracts keep the source text in either language.  They do not translate.
#(assert-same "russian bass"
   #{ \aaan-extract-bass \plain #}
   #{ \absolute {
        c4^"rit." c4_"foo" c4^"accent"
        r4 r4 r4 r4
        e,4^"rit." e,4 e,4_"_"
        r4 r4 g,4
      } #})

#(assert-same "russian chords"
   #{ \aaan-extract-chords \plain #}
   #{ \absolute {
        r4 r4 r4
        <b dis' fis'>4^"accent"
        <b dis' fis'>4^"7sus2"
        <b dis' fis'>4^"M"^"solo"
        <b d' fis'>4^"m"_"bar"
        <b d' fis'>4^"rit."
        <b d' f'>4^"d"^"accent"
        r4
        <a c' f'>4^\markup { rit. }
        <a c' f'>4^"(Re7sus2)"
        <g b d'>4^"M"^"fine"
      } #})

russianScore = \aaan-convert \russian

\score {
  \new Staff { \clef bass \englishScore }
  \header { piece = "annotations" }
  \layout { }
}

\score {
  \new Staff { \clef bass \russianScore }
  \header { piece = "annotations, russian" }
  \layout { }
}
