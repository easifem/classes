!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetField on an adaptor that is not initialized
!
! SetField copies the vertex values of a nodal vector field
! (VectorField_) or scalar field (ScalarField_) into the adaptor. It
! does nothing if catalyst is not initialized, so the fields are not
! read; empty fields are enough here. No field is added, and nFields
! stays 0. The results do not depend on USE_CATALYST.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CatalystAdaptor_Class, ONLY: CatalystAdaptor_
USE ExceptionHandler_Class, ONLY: e
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

TYPE(CatalystAdaptor_) :: obj
TYPE(VectorField_) :: u
TYPE(ScalarField_) :: p

CALL e%SetQuietMode(math%yes)

! Test 1: SetField with a vector field does nothing
BLOCK
  CALL obj%SetField(name="displacement", field=u)
  CALL OK(obj%nFields .EQ. 0, "SetField (vector): nFields is zero")
  CALL OK(.NOT. ALLOCATED(obj%fieldNames), &
          "SetField (vector): no field names")
END BLOCK

! Test 2: SetField with a scalar field does nothing
BLOCK
  CALL obj%SetField(name="pressure", field=p)
  CALL OK(obj%nFields .EQ. 0, "SetField (scalar): nFields is zero")
  CALL OK(.NOT. ALLOCATED(obj%fieldValue), &
          "SetField (scalar): no field values")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
