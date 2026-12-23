!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Tutorial 4, two by two panels with your own style
!
! The panels have separate axes, so the program sets the labels and the
! limits before each Plot call. The upper limits leave space for the
! legend, because the legend hides the curves behind it.
!
! The file Tutorial_4.toml starts from a preset and changes the fonts, the
! grid, the ticks and the curves.
!
! Output: tutorial_4.pdf, 14 cm wide. gnuplot must be installed.
!
! The curves are the response of a damped oscillator with a period of 1 s
! to a sudden constant load. The static displacement is 1 mm.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GnuPlot_Class, ONLY: GnuPlot_
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 500
REAL(DFP), PARAMETER :: xi(2) = [0.05_DFP, 0.2_DFP]
TYPE(GnuPlot_) :: obj
REAL(DFP) :: t(n), u(n, 2), v(n, 2), a(n, 2), decay(n), w, wd
INTEGER(I4B) :: ii, jj

CALL e%SetQuietMode(math%yes)

w = 2.0_DFP * math%pi
DO ii = 1, n
  t(ii) = 5.0_DFP * REAL(ii - 1, DFP) / REAL(n - 1, DFP)
END DO
DO jj = 1, 2
  wd = w * SQRT(1.0_DFP - xi(jj)**2)
  decay = EXP(-xi(jj) * w * t)
  u(:, jj) = 1.0_DFP - decay * (COS(wd * t) + xi(jj) * w / wd * SIN(wd * t))
  v(:, jj) = decay * w**2 / wd * SIN(wd * t)
  a(:, jj) = w**2 * (1.0_DFP - u(:, jj)) - 2.0_DFP * xi(jj) * w * v(:, jj)
END DO

CALL obj%ImportFromToml(tomlName="plot", filename="Tutorial_4.toml")
CALL obj%Multiplot([2, 2])

! The panels go from left to right, then to the next row
CALL obj%SetYLabel("u (mm)")
CALL obj%SetYLim([0.0_DFP, 2.5_DFP])
CALL obj%Plot(xv=t, ymat=u)

CALL obj%SetYLabel("v (mm/s)")
CALL obj%SetYLim([-6.0_DFP, 10.0_DFP])
CALL obj%Plot(xv=t, ymat=v)

CALL obj%SetYLabel("a (mm/s^2)")
CALL obj%SetYLim([-40.0_DFP, 60.0_DFP])
CALL obj%Plot(xv=t, ymat=a)

! The last panel shows the velocity against the displacement
CALL obj%SetXLabel("u (mm)")
CALL obj%SetYLabel("v (mm/s)")
CALL obj%SetYLim([-6.0_DFP, 10.0_DFP])
CALL obj%Plot(xmat=u, ymat=v)
END PROGRAM main
