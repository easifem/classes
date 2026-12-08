!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: STVectorFieldFactory returns the field type of each engine
!
! NATIVE_SERIAL gives STVectorField_ and LIS_OMP gives
! STVectorFieldLis_. Regression test of easifem/classes#717.

PROGRAM main
USE FieldFactory, ONLY: STVectorFieldFactory
USE STVectorField_Class, ONLY: STVectorField_
USE STVectorFieldLis_Class, ONLY: STVectorFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(STVectorField_), POINTER :: field
LOGICAL :: isok

field => STVectorFieldFactory("NATIVE_SERIAL")
isok = SAME_TYPE_AS(field, STVectorField_())
CALL OK(isok, "NATIVE_SERIAL gives STVectorField_")
DEALLOCATE (field)

field => STVectorFieldFactory("LIS_OMP")
isok = .FALSE.
SELECT TYPE (field)
TYPE IS (STVectorFieldLis_)
  isok = .TRUE.
END SELECT
CALL OK(isok, "LIS_OMP gives STVectorFieldLis_")
DEALLOCATE (field)

END PROGRAM main
