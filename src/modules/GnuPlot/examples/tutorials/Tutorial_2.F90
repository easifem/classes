!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Tutorial 2, three rows that share the time axis
!
! The program sets the rows and columns with multiplot, and the text of
! each panel with SetPanelLabel. The letters (a), (b), (c) are automatic.
! The file Tutorial_2.toml has the settings of the figure.
!
! Output: tutorial_2.pdf, 19 cm wide. gnuplot must be installed.
!
! The curves are the free vibration of a damped oscillator with a period
! of 1 s, u = exp(-xi * w * t) * cos(w * SQRT(1 - xi**2) * t).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GnuPlot_Class, ONLY: GnuPlot_
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 1000
REAL(DFP), PARAMETER :: xi(3) = [0.02_DFP, 0.05_DFP, 0.1_DFP]
CHARACTER(*), PARAMETER :: label(3) = ["damping 2% ", "damping 5% ", &
                                       "damping 10%"]
TYPE(GnuPlot_) :: obj
REAL(DFP) :: t(n), u(n), w
INTEGER(I4B) :: ii, jj

CALL e%SetQuietMode(math%yes)

w = 2.0_DFP * math%pi
DO ii = 1, n
  t(ii) = 10.0_DFP * REAL(ii - 1, DFP) / REAL(n - 1, DFP)
END DO

! Step 1: read the settings
CALL obj%ImportFromToml(tomlName="plot", filename="Tutorial_2.toml")

! Step 2: 3 rows and 1 column; only the last row has the time axis
CALL obj%Multiplot([3, 1], shareX=math%yes)

! Step 3: one Plot call for each panel
DO jj = 1, 3
  u = EXP(-xi(jj) * w * t) * COS(w * SQRT(1.0_DFP - xi(jj)**2) * t)
  CALL obj%SetPanelLabel(TRIM(label(jj)))
  CALL obj%Plot(x1=t, y1=u, ls1="notitle")
END DO
END PROGRAM main
