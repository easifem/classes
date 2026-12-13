!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Values and derivatives of the start terms P_0 and P_{-1}
!
! The three-term recurrence starts from P_0 = 1 and P_{-1} = 0.
! P0 and Pm1 return these values; dP0 and dPm1 return their
! derivatives, which are 0. All four are elemental.
!
! AbstractOrthopol1D_ is abstract, so the test uses the child Jacobi1D_.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Jacobi1D_) :: obj
REAL(DFP), PARAMETER :: xs(3) = [-1.0_DFP, 0.25_DFP, 1.0_DFP]

CALL e%SetQuietMode(math%yes)

! Test 1: P0 is 1
BLOCK
  CALL OK(obj%P0(0.3_DFP) .EQ. 1.0_DFP, "P0 at one point is 1")
  CALL OK(ALL(obj%P0(xs) .EQ. 1.0_DFP), "P0 at several points is 1")
END BLOCK

! Test 2: Pm1 is 0
BLOCK
  CALL OK(obj%Pm1(0.3_DFP) .EQ. 0.0_DFP, "Pm1 at one point is 0")
  CALL OK(ALL(obj%Pm1(xs) .EQ. 0.0_DFP), "Pm1 at several points is 0")
END BLOCK

! Test 3: dP0 is 0
BLOCK
  CALL OK(obj%dP0(0.3_DFP) .EQ. 0.0_DFP, "dP0 at one point is 0")
  CALL OK(ALL(obj%dP0(xs) .EQ. 0.0_DFP), "dP0 at several points is 0")
END BLOCK

! Test 4: dPm1 is 0
BLOCK
  CALL OK(obj%dPm1(0.3_DFP) .EQ. 0.0_DFP, "dPm1 at one point is 0")
  CALL OK(ALL(obj%dPm1(xs) .EQ. 0.0_DFP), &
          "dPm1 at several points is 0")
END BLOCK

END PROGRAM main
