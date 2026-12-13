!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the broken-space flag of a finite element
!
! Initiates two linear triangles, one with the default space and one
! with isBrokenSpace=.TRUE., and checks GetIsBrokenSpace on each and
! on a copy.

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
TYPE(TriangleH1LagrangeFE_) :: broken
TYPE(TriangleH1LagrangeFE_) :: other

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[2_I4B])

CALL broken%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                     baseContinuity="H1", baseInterpolation="Lagrange", &
                     isBrokenSpace=.TRUE., order=1_I4B, &
                     ipType=TypeInterpolationOpt%Equidistance, &
                     quadratureIsHomogeneous=.TRUE., &
                     quadratureIsOrder=.TRUE., quadratureOrder=[2_I4B])

! Test 1: the default space is not broken
BLOCK
  CALL OK(.NOT. obj%GetIsBrokenSpace(), "default isBrokenSpace is false")
END BLOCK

! Test 2: isBrokenSpace given to Initiate is returned
BLOCK
  CALL OK(broken%GetIsBrokenSpace(), "isBrokenSpace=.TRUE. is stored")
END BLOCK

! Test 3: Copy transfers the flag
BLOCK
  CALL other%Copy(broken)
  CALL OK(other%GetIsBrokenSpace(), "Copy keeps isBrokenSpace")
END BLOCK

CALL obj%DEALLOCATE()
CALL broken%DEALLOCATE()
CALL other%DEALLOCATE()
END PROGRAM main
