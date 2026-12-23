!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Tutorial 3, three columns that share the depth axis
!
! The depth increases downwards: in Tutorial_3.toml the limits of the y
! axis are [10, 0].
!
! Output: tutorial_3.pdf, 19 cm wide. gnuplot must be installed.
!
! The curves are the excess pore pressure of a 10 m clay layer that
! drains at the top (Terzaghi), for three values of cv:
! u/u0 = SUM(2/M * SIN(M*z/H) * EXP(-M**2*cv*t/H**2)),
! M = (2*k + 1)*pi/2, k = 0, 1, 2, ...

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GnuPlot_Class, ONLY: GnuPlot_
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 200
REAL(DFP), PARAMETER :: height = 10.0_DFP
REAL(DFP), PARAMETER :: cv(3) = [2.0_DFP, 4.0_DFP, 6.0_DFP]
!! coefficient of consolidation, m^2/year
REAL(DFP), PARAMETER :: time(3) = [1.0_DFP, 2.0_DFP, 4.0_DFP]
!! years
CHARACTER(*), PARAMETER :: label(3) = ["c_v = 2", "c_v = 4", "c_v = 6"]
TYPE(GnuPlot_) :: obj
REAL(DFP) :: z(n), u(n, 3)
INTEGER(I4B) :: ii, jj

CALL e%SetQuietMode(math%yes)

DO ii = 1, n
  z(ii) = height * REAL(ii - 1, DFP) / REAL(n - 1, DFP)
END DO

CALL obj%ImportFromToml(tomlName="plot", filename="Tutorial_3.toml")

! 1 row and 3 columns; only the first column has the numbers of the depth
CALL obj%Multiplot([1, 3], shareY=math%yes)

DO jj = 1, 3
  DO ii = 1, 3
    u(:, ii) = PorePressure(cv(jj) * time(ii) / height**2)
  END DO
  CALL obj%SetPanelLabel(label(jj)//" m^2/year")
  CALL obj%Plot(x1=u(:, 1), y1=z, x2=u(:, 2), y2=z, x3=u(:, 3), y3=z)
END DO

CONTAINS

! Excess pore pressure at all depths, relative to its initial value
FUNCTION PorePressure(timeFactor) RESULT(ans)
  REAL(DFP), INTENT(IN) :: timeFactor
  !! cv * t / H**2
  REAL(DFP) :: ans(n)
  !! u / u0
  REAL(DFP) :: m
  INTEGER(I4B) :: kk

  ans = 0.0_DFP
  DO kk = 0, 50
    m = 0.5_DFP * REAL(2 * kk + 1, DFP) * math%pi
    ans = ans + 2.0_DFP / m * SIN(m * z / height) * EXP(-m**2 * timeFactor)
  END DO
END FUNCTION PorePressure

END PROGRAM main
