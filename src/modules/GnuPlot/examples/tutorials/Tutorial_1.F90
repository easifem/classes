!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Tutorial 1, one plot with three curves
!
! The program computes the data. The file Tutorial_1.toml has all settings
! of the figure: the preset, the labels, the legend and the curve titles.
!
! Output: tutorial_1.pdf, 9 cm wide. gnuplot must be installed.
!
! The curves are hyperbolic stress-strain curves,
! q = qf * strain / (strain50 + strain).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GnuPlot_Class, ONLY: GnuPlot_
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 200
REAL(DFP), PARAMETER :: qf(3) = [80.0_DFP, 160.0_DFP, 240.0_DFP]
REAL(DFP), PARAMETER :: strain50(3) = [0.5_DFP, 0.6_DFP, 0.7_DFP]
TYPE(GnuPlot_) :: obj
REAL(DFP) :: strain(n), q(n, 3)
INTEGER(I4B) :: ii, jj

CALL e%SetQuietMode(math%yes)

! Step 1: the data, one column of q for each curve
DO ii = 1, n
  strain(ii) = 10.0_DFP * REAL(ii - 1, DFP) / REAL(n - 1, DFP)
END DO
DO jj = 1, 3
  q(:, jj) = qf(jj) * strain / (strain50(jj) + strain)
END DO

! Step 2: read the settings
CALL obj%ImportFromToml(tomlName="plot", filename="Tutorial_1.toml")

! Step 3: draw, one curve for each column of q
CALL obj%Plot(xv=strain, ymat=q)
END PROGRAM main
