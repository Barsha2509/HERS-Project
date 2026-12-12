/* Simulated rows with the HERS variable names (n=90). */
data training1;
  call streaminit(2020);
  do i = 1 to 90;
    sbp = round(135 + 15*rand('normal'));
    bmi = round(30 + 5*rand('normal'), 0.1);
    african = (rand('uniform') < 0.2);
    logldl = 4.9 + 0.002*sbp - 0.004*bmi + 0.0001*sbp*bmi + 0.05*rand('normal');
    output;
  end;
run;

/* As written in the interaction step: the right-hand side is the new variable itself */
data as_written;
  set training1;
  sbpbmi = sbpbmi;
  bmiafrican = bmiafrican;
run;

proc reg data = as_written;
  model logldl = sbp bmi sbpbmi;
run;
quit;

proc reg data = as_written;
  model logldl = bmi african bmiafrican;
run;
quit;

/* Product terms, like the other interactions in the step */
data corrected;
  set training1;
  sbpbmi = sbp*bmi;
  bmiafrican = bmi*african;
run;

proc reg data = corrected;
  model logldl = sbp bmi sbpbmi;
run;
quit;

proc reg data = corrected;
  model logldl = bmi african bmiafrican;
run;
quit;
