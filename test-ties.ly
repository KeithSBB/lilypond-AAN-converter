\version "2.24.4"
\include "aaan-convert.ly"
\include "articulate.ly"

% Tied bass and chord notes must stay one attack.  ##t must not stamp
% MIDI staccato onto a tie or its continuation: \articulate treats that
% staccato as a re-attack and the tie plays as two notes.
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
         (ly:error "AAAN tie mismatch: ~a\n got:  ~a\n want: ~a"
                   title got-text want-text))))

bassTie = \absolute { f,1 ~ f,4 }
bassTieThen = \absolute { f,1 ~ f,4 e,4 }
chordTie = \absolute { a1~^"M" a4 }
bothTie = \absolute { <f, a>1~^"M" <f, a>4 }
chordBassTie = \absolute { <f,>1 ~ <f,>4 }
repeatTie = \absolute { f,1 ~ f,4 ~ f,4 }
acrossBar = \absolute { f,2 ~ | f,2 }

#(assert-same "bass tie"
   #{ \aaan-extract-bass \bassTie #}
   #{ \absolute { f,1 ~ f,4 } #})
#(assert-same "bass tie ##t"
   #{ \aaan-extract-bass ##t \bassTie #}
   #{ \absolute { f,1 ~ f,4 } #})
#(assert-same "bass tie then untied ##t"
   #{ \aaan-extract-bass ##t \bassTieThen #}
   #{ \absolute { f,1 ~ f,4 e,4-. } #})
#(assert-same "bass rest does not carry a tie ##t"
   #{ \aaan-extract-bass ##t \absolute { f,4 ~ f,4 r4 f,4 } #}
   #{ \absolute { f,4 ~ f,4 r4 f,4-. } #})
#(assert-same "repeated bass ties ##t"
   #{ \aaan-extract-bass ##t \repeatTie #}
   #{ \absolute { f,1 ~ f,4 ~ f,4 } #})
#(assert-same "tie across a bar ##t"
   #{ \aaan-extract-bass ##t \acrossBar #}
   #{ \absolute { f,2 ~ | f,2 } #})
#(assert-same "single-note chord tie ##t"
   #{ \aaan-extract-bass ##t \chordBassTie #}
   #{ \absolute { f,1 ~ f,4 } #})

#(assert-same "chord-row tie"
   #{ \aaan-extract-chords \chordTie #}
   #{ \absolute { <a cis' e'>1~^"M" <a cis' e'>4 } #})
#(assert-same "chord-row tie ##t"
   #{ \aaan-extract-chords ##t \chordTie #}
   #{ \absolute { <a cis' e'>1~^"M" <a cis' e'>4 } #})
#(assert-same "bass and chord together, bass ##t"
   #{ \aaan-extract-bass ##t \bothTie #}
   #{ \absolute { f,1 ~ f,4 } #})
#(assert-same "bass and chord together, chords ##t"
   #{ \aaan-extract-chords ##t \bothTie #}
   #{ \absolute { <a cis' e'>1~^"M" <a cis' e'>4 } #})

#(assert-same "convert keeps a bass tie"
   #{ \aaan-convert \bassTie #}
   #{ \absolute { f,1 ~ f,4 } #})
#(assert-same "convert keeps a chord tie"
   #{ \aaan-convert \chordTie #}
   #{ \absolute { <a cis' e'>1~^"M" <a cis' e'>4 } #})
#(assert-same "convert keeps bass and chord together"
   #{ \aaan-convert \bothTie #}
   #{ \absolute { <f, a cis' e'>1~^"M" <f, a cis' e'>4 } #})

#(assert-same "untied repeated bass still takes ##t"
   #{ \aaan-extract-bass ##t \absolute { f,4 f,4 } #}
   #{ \absolute { f,4-. f,4-. } #})
#(assert-same "simultaneous tie ##t"
   #{ \aaan-extract-bass ##t \absolute { << { f,1 ~ f,4 } \\ { e,4 e,4 e,4 e,4 e,4 } >> } #}
   #{ \absolute { << { f,1 ~ f,4 } \\ { e,4-. e,4-. e,4-. e,4-. e,4-. } >> } #})
#(assert-same "tie into the note after a volta ##t"
   #{ \aaan-extract-bass ##t \absolute { \repeat volta 2 { f,2 } \alternative { { f,2 ~ } { e,2 } } f,2 } #}
   #{ \absolute { \repeat volta 2 { f,2-. } \alternative { { f,2 ~ } { e,2-. } } f,2 } #})

\score {
  \new Staff { \clef bass \bassTie }
  \midi { }
}
\score {
  \new Staff { \clef bass \aaan-extract-bass \bassTie }
  \midi { }
}
\score {
  \new Staff { \clef bass \aaan-extract-bass ##t \bassTie }
  \midi { }
}
\score {
  \articulate << \new Staff { \clef bass \aaan-extract-bass ##t \bassTie } >>
  \midi { }
}
\score {
  \new Staff { \clef bass \aaan-extract-chords \chordTie }
  \midi { }
}
\score {
  \new Staff { \clef bass \aaan-extract-chords ##t \chordTie }
  \midi { }
}
\score {
  \articulate << \new Staff { \clef bass \aaan-extract-chords ##t \chordTie } >>
  \midi { }
}
\score {
  \new Staff { \clef bass \aaan-convert \bassTie }
  \midi { }
}
\score {
  \new Staff { \clef bass \aaan-extract-bass ##t \bothTie }
  \midi { }
}
\score {
  \articulate << \new Staff { \clef bass \aaan-extract-bass ##t \bothTie } >>
  \midi { }
}
\score {
  \new Staff { \clef bass \aaan-extract-chords ##t \bothTie }
  \midi { }
}
\score {
  \articulate << \new Staff { \clef bass \aaan-convert \bassTie } >>
  \midi { }
}
