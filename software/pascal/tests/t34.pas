(* t34 - paren-star comments, RANDOM, RANDOMIZE, VAL, console READLN
   of a STRING.  Expected output ends with "ALL OK" if every check passes.
   Edge cases: **, (, ) and } inside this comment must not end it. *)
PROGRAM T34;
VAR
  I, N, C, R, BAD : INTEGER;
  X : REAL;
  S : STRING;
BEGIN
  BAD := 0;
  RANDOMIZE;

  (* RANDOM(n) must stay in 0..n-1 *)
  FOR I := 1 TO 200 DO
  BEGIN
    R := RANDOM(6);
    IF (R < 0) OR (R > 5) THEN BAD := BAD + 1;
  END;
  IF RANDOM(0) <> 0 THEN BAD := BAD + 1;     (* n <= 0 gives 0 *)
  X := RANDOM;                               { REAL 0.00..0.99 }
  IF (X < 0.0) OR (X > 0.99) THEN BAD := BAD + 1;
  WRITELN('RANDOM ', BAD);

  (* VAL into INTEGER *)
  VAL('123', N, C);   IF (N <> 123) OR (C <> 0) THEN BAD := BAD + 1;
  VAL('  -42', N, C); IF (N <> -42) OR (C <> 0) THEN BAD := BAD + 1;
  VAL('+7', N, C);    IF (N <> 7) OR (C <> 0) THEN BAD := BAD + 1;
  VAL('12A', N, C);   IF C <> 3 THEN BAD := BAD + 1;
  VAL('', N, C);      IF C <> 1 THEN BAD := BAD + 1;
  VAL('-', N, C);     IF C <> 2 THEN BAD := BAD + 1;
  VAL('1.5', N, C);   IF C <> 2 THEN BAD := BAD + 1;
  WRITELN('VAL INT ', BAD);

  (* VAL into REAL *)
  VAL('1.5', X, C);   IF (X <> 1.50) OR (C <> 0) THEN BAD := BAD + 1;
  VAL('-2.25', X, C); IF (X <> -2.25) OR (C <> 0) THEN BAD := BAD + 1;
  VAL('3', X, C);     IF (X <> 3.00) OR (C <> 0) THEN BAD := BAD + 1;
  VAL('1.2.3', X, C); IF C <> 4 THEN BAD := BAD + 1;
  WRITELN('VAL REAL ', BAD);

  (* console string input feeding VAL *)
  WRITE('Type 99 and press RETURN: ');
  READLN(S);
  VAL(S, N, C);
  IF (N <> 99) OR (C <> 0) THEN BAD := BAD + 1;
  WRITELN('YOU TYPED ', S);

  IF BAD = 0 THEN WRITELN('ALL OK') ELSE WRITELN('FAILURES: ', BAD);
END.
