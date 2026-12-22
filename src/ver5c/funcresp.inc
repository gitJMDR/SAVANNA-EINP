c funcresp.inc -- gate for the Michaelis-Menten (Holling Type II) form of the
c herbivore functional response in funcresp.f.
c
c   ifuncresp   member of the /simcon/ namelist.  0 (default, and the value an
c               absent namelist entry leaves) => the legacy Type I ramp, so
c               legacy decks and the off-state are BYTE-IDENTICAL.
c               2 => the four forage-class responses are computed in
c               Michaelis-Menten form instead.  Only the value 2 selects it;
c               any other value is legacy, so a deck typo cannot silently
c               change the science.
c
c WHY THIS EXISTS (notes/76 sec 8.4-8.5, notes/77).
c consume.prm's frkm values are the half-saturation constants of published
c intake-rate curves, and those curves are Michaelis-Menten:
c
c   Hudson & Frank 1987 (bison), fitting Y = 67.5X/(779+X), state the form
c   explicitly -- "R = A x B/(B50 + B)" -- and their B50 of 779 kg/ha is the
c   deck's frkm of 78 g/m2 exactly.  Wickstrom et al. 1984 (elk, 542 kg/ha =
c   the deck's 54) and Hudson & Watkins 1986 (elk, 385 green / 533 cured =
c   the deck's 38.5 / 53.3) fit the same family, and Fortin et al. 2002 name
c   it: "the Michaelis-Menten form of the functional response ... beta is the
c   half-saturation constant (in grams per square meter)".
c
c   R = A*B/(B50+B) IS the Type II branch at funcresp.f:27-32.  But the model
c   runs Type I, min(tfor/(2*frkm),1).  The 2* makes the two forms agree at
c   exactly ONE point, tfor = frkm; the EINP herds operate at tfor/frkm
c   1.5-1.9 (measured from intake.out's FrespD, notes/76 sec 8.1), where
c   Type I returns 0.77-0.95 against Type II's 0.61-0.66 -- the model
c   over-feeds every herd by 25-50 % at its own operating point.
c
c   So this is not a modelling preference between two defensible forms.  It
c   is using the deck's own parameters in the form the cited papers fitted
c   them in.  The frkm VALUES are correct and must not be re-tuned: the
c   hypothesis that they were mis-scaled (because funcresp.f:49 pools green +
c   standing dead + browse while a published Km is measured on green sward)
c   was tested against the papers and REFUTED -- every constant was measured
c   on total hand-plucked standing crop.  notes/76 sec 8.3 is withdrawn.
c
c WHY IT IS NOT "data itype/2/".
c The three branches in funcresp.f are not the same shape of code.  Type II
c and Type III are plain per-forage-class formulas, but the Type I branch
c also builds a POOLED response over green herb + standing dead + woody CAG
c and blends the class-specific responses toward it using a selectivity index
c (fselectg/fselectb, :64-81) -- how much more foraging effort goes to green
c herbage than green's share of the forage.  Flipping itype would change the
c functional form AND silently drop that blending, so any carrying-capacity
c difference measured that way would be uninterpretable.  This gate therefore
c switches ONLY the four class responses and leaves the blending shared and
c byte-identical between the two arms.
c
c EXPECTED EFFECT, so a surprise is recognisable as one.  The whole-run
c intake penalty measured by inverting FrespD is 18-27 %, which by the frkm
c elasticity (notes/76 sec 8.2) implies roughly 25-30 % off carrying
c capacity: North elk 65.7 -> ~47/km2, still ~4x Blyth & Hudson's field K of
c 8.5-15.  Type II is a well-justified correction, NOT a sufficient one --
c notes/73's coordinated re-parameterization remains the frame.  It should
c also shift the community balance toward bison, because elk (frkm 46) are
c over-fed 45 % against bison's 37 %, and that is the observed direction.
c
c Included by Init.f (read) and funcresp.f (use).
      integer ifuncresp
      common /funcrespi/ ifuncresp
