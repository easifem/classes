!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: GetCoeffScale writes nothing for order 0
!
! The polynomial of order 0 needs no recurrence coefficients, so coeff and
! scale have zero rows. Here they are empty sections of larger arrays.
! The larger arrays must keep their values after the call.
! The constructors use the same path to build T_0 = 1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_
USE ChebyshevFirst1D_Class, ONLY: ChebyshevFirst1D_Pointer
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: mark = -99.0_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: standard scaling
CALL CheckNoWrite(isMonic=.FALSE._LGT, isOrthonormal=.FALSE._LGT, &
                  label="default")

! Test 2: orthonormal scaling
CALL CheckNoWrite(isMonic=.FALSE._LGT, isOrthonormal=.TRUE._LGT, &
                  label="orthonormal")

! Test 3: monic scaling
CALL CheckNoWrite(isMonic=.TRUE._LGT, isOrthonormal=.FALSE._LGT, &
                  label="monic")

! Test 4: monic and orthonormal scaling
CALL CheckNoWrite(isMonic=.TRUE._LGT, isOrthonormal=.TRUE._LGT, &
                  label="monic and orthonormal")

! Test 5: the value constructor builds T_0 = 1
BLOCK
  TYPE(ChebyshevFirst1D_) :: obj
  obj = ChebyshevFirst1D(varname="x", n=0_I4B)
  CALL OK(obj%GetOrder() .EQ. 0, "ChebyshevFirst1D: order is 0")
  CALL OK(ABS(obj%Eval(0.3_DFP) - 1.0_DFP) .LT. tol, &
          "ChebyshevFirst1D: T_0(0.3) = 1")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 6: the pointer constructor builds T_0 = 1
BLOCK
  CLASS(ChebyshevFirst1D_), POINTER :: ptr
  ptr => ChebyshevFirst1D_Pointer(varname="x", n=0_I4B)
  CALL OK(ptr%GetOrder() .EQ. 0, "ChebyshevFirst1D_Pointer: order is 0")
  CALL OK(ABS(ptr%Eval(0.3_DFP) - 1.0_DFP) .LT. tol, &
          "ChebyshevFirst1D_Pointer: T_0(0.3) = 1")
  DEALLOCATE (ptr)
END BLOCK

CONTAINS

SUBROUTINE CheckNoWrite(isMonic, isOrthonormal, label)
  LOGICAL(LGT), INTENT(IN) :: isMonic
  LOGICAL(LGT), INTENT(IN) :: isOrthonormal
  CHARACTER(*), INTENT(IN) :: label

  TYPE(ChebyshevFirst1D_) :: obj
  REAL(DFP) :: coeff(3, 2), scale(3, 2)

  coeff = mark
  scale = mark
  CALL obj%GetCoeffScale(n=0_I4B, coeff=coeff(2:1, :), &
                         scale=scale(2:1, :), isMonic=isMonic, &
                         isOrthonormal=isOrthonormal)
  CALL OK(ALL(ABS(coeff - mark) .LT. tol), label//": coeff not written")
  CALL OK(ALL(ABS(scale - mark) .LT. tol), label//": scale not written")
END SUBROUTINE CheckNoWrite

END PROGRAM main
