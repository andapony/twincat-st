{attribute 'no_explicit_call' := 'use the methods'}
FUNCTION_BLOCK FB_Editing EXTENDS FB_Base IMPLEMENTS I_Gadget
VAR_INPUT
	enable	: BOOL;	// run the sequence
END_VAR
VAR
	{attribute 'hide'}
	step		: INT;
	timer		: TON;
	levels		: ARRAY [0..3] OF REAL := [
		1.0, 2.0,
		3.0, 4.0];
	target		: POINTER TO REAL;
	a, b		: DINT;
END_VAR
VAR CONSTANT
	Delay	: TIME := T#5S;
END_VAR

{folder 'Api\Commands'}
{attribute 'hide'}
METHOD PUBLIC Spin : BOOL
VAR_INPUT
	times	: INT;
END_VAR
VAR
	i	: INT;
END_VAR
FOR i := 1 TO times BY 1 DO
	step := step + 1;
	IF step > 9
		AND enable
	THEN
		EXIT;
	END_IF
END_FOR
WHILE step > 0 DO
	step := step - 1;
END_WHILE
REPEAT
	step := step + 1;
UNTIL step >= times
END_REPEAT
Spin := TRUE;
END_METHOD

PROPERTY PUBLIC Count : INT
GET
VAR
END_VAR
Count := step;
END_GET
SET
VAR
END_VAR
step := Count;
END_SET
END_PROPERTY

METHOD Reset
// put everything back
(*@ body *)
step := 0;
END_METHOD

CASE step OF
	0:
		timer(IN := FALSE);
		IF enable THEN
			step := 10;
		ELSIF step < 0 THEN
			step := 0;
		ELSE
			step := 1;
		END_IF
	10, 20:
		timer(IN := TRUE,
			PT := Delay);
		IF timer.Q THEN
			step := 30;
		END_IF
	30:	Spin(times := 2);
		step := 0;
ELSE
	step := 0;
END_CASE
(* step (* nested *) IF THEN *)
Reset();
END_FUNCTION_BLOCK
