The blocks with a file get its content, with their own indentation. The others
do not change:

  $ mkdir demos
  $ printf 'let a =\n\n  1\n' > demos/a.ml
  $ cat > widget.eliomi << EOF
  > (** Example:
  > 
  >     {@ocaml file=a.ml[
  >     old code
  >     ]}
  > 
  >     {[
  >       let b = 2
  >     ]} *)
  > EOF
  $ ../embed.exe show demos widget.eliomi
  (** Example:
  
      {@ocaml file=a.ml[
      let a =
  
        1
      ]}
  
      {[
        let b = 2
      ]} *)

An interface without demo has no rule:

  $ echo 'val x : int' > other.eliomi
  $ ../embed.exe rules widget.eliomi other.eliomi | grep diff
    (diff ../widget.eliomi widget.eliomi)))

A block without end:

  $ echo '{@ocaml file=a.ml[' > wrong.eliomi
  $ ../embed.exe show demos wrong.eliomi
  wrong.eliomi: no end after a.ml
  [1]
