!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Tutorial 5, colour maps
!
! The presets paper_cmap_1 to paper_cmap_3 draw a colour map with contour.
! The file Tutorial_5.toml has the settings of two figures: the preset, the
! palette, the contour levels and the limits of the colour bar.
!
! Output: tutorial_5_stress.pdf, 9 cm wide, and tutorial_5_wave.pdf, 19 cm
! wide. gnuplot must be installed.
!
! Figure 1 is the vertical stress below a strip load of width 2*b,
! sz/q = (alpha + SIN(alpha) * COS(alpha + 2*delta)) / pi.
! Figure 2 is a wave that moves away from a source and decays,
! u = 10 * EXP(-r/6) * COS(pi*r/3 - phase).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GnuPlot_Class, ONLY: GnuPlot_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFile = "Tutorial_5.toml"
INTEGER(I4B), PARAMETER :: nx = 100, nz = 61
REAL(DFP), PARAMETER :: b = 1.0_DFP
TYPE(GnuPlot_) :: obj
REAL(DFP) :: x(nx), z(nz), val(nx, nz), delta, alpha, r
INTEGER(I4B) :: ii, jj, kk

CALL e%SetQuietMode(math%yes)

DO ii = 1, nx
  x(ii) = -6.0_DFP + 12.0_DFP * REAL(ii - 1, DFP) / REAL(nx - 1, DFP)
END DO
DO jj = 1, nz
  z(jj) = 6.0_DFP * REAL(jj - 1, DFP) / REAL(nz - 1, DFP)
END DO

! Figure 1: values that grow in one direction, palette lapaz
DO jj = 1, nz
  DO ii = 1, nx
    delta = ATAN2(x(ii) - b, z(jj))
    alpha = ATAN2(x(ii) + b, z(jj)) - delta
    val(ii, jj) = (alpha + SIN(alpha) * COS(alpha + 2.0_DFP * delta)) &
                  / math%pi
  END DO
END DO

CALL obj%ImportFromToml(tomlName="stress", filename=tomlFile)
CALL obj%Contour(x=x, y=z, z=val)
CALL obj%Reset()

! Figure 2: values around zero, palette vik, two times
CALL obj%ImportFromToml(tomlName="wave", filename=tomlFile)
CALL obj%Multiplot([1, 2], shareY=math%yes)

DO kk = 1, 2
  DO jj = 1, nz
    DO ii = 1, nx
      r = SQRT((x(ii) + 2.0_DFP)**2 + (z(jj) - 1.0_DFP)**2)
      val(ii, jj) = 10.0_DFP * EXP(-r / 6.0_DFP) * &
                    COS(math%pi * r / 3.0_DFP - math%pi * (kk - 1))
    END DO
  END DO
  IF (kk .EQ. 1) CALL obj%SetPanelLabel("t = 0")
  IF (kk .EQ. 2) CALL obj%SetPanelLabel("t = T/2")
  CALL obj%Contour(x=x, y=z, z=val)
END DO
END PROGRAM main
