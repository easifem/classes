!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a time FEDOF and check the default state
!
! After Deallocate the object is not initiated, the total DOF is zero,
! the FE pointer is null and the bases are back to "H1" and "LAGR".

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

TYPE(TimeFEDOF_) :: obj
CLASS(AbstractOneDimFE_), POINTER :: fe

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate( &
  order=2, baseContinuity="H1", baseInterpolation="Hierarchical", &
  feType=TypeFEVariableOpt%scalar, &
  quadratureType=TypeQuadratureOpt%gaussLegendre)

CALL obj%DEALLOCATE()

! Test 1: object is not initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "IsInitiated")
END BLOCK

! Test 2: DOF data are reset
BLOCK
  CALL OK(obj%GetTotalDOF() .EQ. 0, "GetTotalDOF")
  CALL OK(obj%GetCellOrder() .EQ. 0, "GetCellOrder")
END BLOCK

! Test 3: bases are back to their defaults
BLOCK
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", "GetBaseContinuity")
  CALL OK(obj%GetBaseInterpolation() .EQ. "LAGR", &
          "GetBaseInterpolation")
  CALL OK(.NOT. obj%IsLagrange(), "IsLagrange")
END BLOCK

! Test 4: FE pointer is null
BLOCK
  fe => obj%GetFEPointer()
  CALL OK(.NOT. ASSOCIATED(fe), "GetFEPointer")
END BLOCK

! Test 5: Deallocate on a deallocated object does nothing
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "second Deallocate")
END BLOCK

END PROGRAM main
