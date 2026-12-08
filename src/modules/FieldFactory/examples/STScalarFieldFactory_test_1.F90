!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: STScalarFieldFactory returns the field type of each engine
!
! NATIVE_SERIAL gives STScalarField_ and LIS_OMP gives
! STScalarFieldLis_. Regression test of easifem/classes#717.

PROGRAM main
USE FieldFactory, ONLY: STScalarFieldFactory
USE STScalarField_Class, ONLY: STScalarField_
USE STScalarFieldLis_Class, ONLY: STScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(STScalarField_), POINTER :: field
LOGICAL :: isok

field => STScalarFieldFactory("NATIVE_SERIAL")
isok = SAME_TYPE_AS(field, STScalarField_())
CALL OK(isok, "NATIVE_SERIAL gives STScalarField_")
DEALLOCATE (field)

field => STScalarFieldFactory("LIS_OMP")
isok = .FALSE.
SELECT TYPE (field)
TYPE IS (STScalarFieldLis_)
  isok = .TRUE.
END SELECT
CALL OK(isok, "LIS_OMP gives STScalarFieldLis_")
DEALLOCATE (field)

END PROGRAM main
