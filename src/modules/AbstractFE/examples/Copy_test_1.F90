!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy a finite element with Copy and with assignment
!
! Copies an initiated linear triangle into a second object, changes the
! copy and checks that the source keeps its options. Then copies an
! uninitiated object and checks that the target is reset.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE
TYPE(TriangleH1LagrangeFE_) :: obj
TYPE(TriangleH1LagrangeFE_) :: other
TYPE(TriangleH1LagrangeFE_) :: empty
INTEGER(I4B) :: order, nsd, elemType

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[2_I4B])

! Test 1: Copy transfers isInit and the basis options
BLOCK
  CALL other%Copy(obj)
  CALL other%GetParam(order=order, nsd=nsd, elemType=elemType)
  CALL OK(other%isInit, "Copy: isInit")
  CALL OK(order .EQ. 1_I4B, "Copy: order")
  CALL OK(nsd .EQ. 2_I4B, "Copy: nsd")
  CALL OK(elemType .EQ. TypeElemNameOpt%Triangle, "Copy: elemType")
  CALL OK(other%GetBaseContinuity() .EQ. "H1", "Copy: continuity")
END BLOCK

! Test 2: the copy is independent of the source
BLOCK
  CALL other%SetParam(order=2_I4B)
  CALL obj%GetParam(order=order)
  CALL OK(order .EQ. 1_I4B, "Copy: source order unchanged")
END BLOCK

! Test 3: assignment uses Copy
BLOCK
  other = obj
  CALL other%GetParam(order=order)
  CALL OK(other%isInit .AND. order .EQ. 1_I4B, "assignment copies state")
END BLOCK

! Test 4: copying an uninitiated object resets isInit
BLOCK
  CALL other%Copy(empty)
  CALL OK(.NOT. other%isInit, "Copy of uninitiated object: isInit")
END BLOCK

CALL obj%DEALLOCATE()
CALL other%DEALLOCATE()
END PROGRAM main
