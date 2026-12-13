!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a QuadratureOpt from parameters
!
! Initiate resets the object and then sets each parameter that is
! present. With isHomogeneous = .TRUE. the first entry of an array
! argument is used in all three directions. With isHomogeneous =
! .FALSE. the entries are used one per direction.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: homogeneous options with an order
BLOCK
  INTEGER(I4B) :: qt(3), order(3), nsd, topoType
  LOGICAL(LGT) :: isHomogeneous, isOrder, isNips

  CALL obj%Initiate(isHomogeneous=math%yes, &
                    quadratureType=[ipopt%GaussLegendreLobatto], &
                    order=[2], topoType=elemopt%line, nsd=1, xidim=1, &
                    refelemDomain="B")
  CALL obj%GetParam(isHomogeneous=isHomogeneous, quadratureType=qt, &
                    order=order, isOrder=isOrder, isNips=isNips, nsd=nsd, &
                    topoType=topoType)
  CALL OK(isHomogeneous, "Initiate: isHomogeneous")
  CALL OK(ALL(qt .EQ. ipopt%GaussLegendreLobatto), &
          "Initiate: quadratureType in all directions")
  CALL OK(ALL(order .EQ. 2), "Initiate: order in all directions")
  CALL OK(isOrder .AND. (.NOT. isNips), "Initiate: isOrder, not isNips")
  CALL OK(nsd .EQ. 1, "Initiate: nsd")
  CALL OK(topoType .EQ. elemopt%line, "Initiate: topoType")
END BLOCK

! Test 2: one value per direction with nips
BLOCK
  INTEGER(I4B) :: qt(3), nips(3)
  LOGICAL(LGT) :: isHomogeneous, isOrder, isNips

  CALL obj%Initiate(isHomogeneous=math%no, &
                    quadratureType=[ipopt%GaussLegendre, &
                                    ipopt%GaussLegendreLobatto], &
                    nips=[2, 3], topoType=elemopt%quadrangle, nsd=2, &
                    xidim=2)
  CALL obj%GetParam(isHomogeneous=isHomogeneous, quadratureType=qt, &
                    nips=nips, isOrder=isOrder, isNips=isNips)
  CALL OK(.NOT. isHomogeneous, "Initiate: not homogeneous")
  CALL OK(qt(1) .EQ. ipopt%GaussLegendre .AND. &
          qt(2) .EQ. ipopt%GaussLegendreLobatto, &
          "Initiate: quadratureType per direction")
  CALL OK(nips(1) .EQ. 2 .AND. nips(2) .EQ. 3, &
          "Initiate: nips per direction")
  CALL OK(isNips .AND. (.NOT. isOrder), "Initiate: isNips, not isOrder")
END BLOCK

! Test 3: Initiate again forgets the old values
BLOCK
  INTEGER(I4B) :: nips(3)
  CALL obj%Initiate(isHomogeneous=math%yes, order=[1])
  CALL obj%GetParam(nips=nips)
  CALL OK(ALL(nips .EQ. 0), "Initiate: old nips are reset")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
