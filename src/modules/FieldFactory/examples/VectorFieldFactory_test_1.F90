!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: VectorFieldFactory returns the field type of each engine
!
! NATIVE_SERIAL gives VectorField_ and LIS_OMP gives
! VectorFieldLis_. Regression test of easifem/classes#717.

PROGRAM main
USE FieldFactory, ONLY: VectorFieldFactory
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
USE VectorFieldLis_Class, ONLY: VectorFieldLis_
IMPLICIT NONE

CLASS(VectorField_), POINTER :: field
LOGICAL :: isok

field => VectorFieldFactory("NATIVE_SERIAL")
isok = SAME_TYPE_AS(field, VectorField_())
CALL OK(isok, "NATIVE_SERIAL gives VectorField_")
DEALLOCATE (field)

field => VectorFieldFactory("LIS_OMP")
isok = .FALSE.
SELECT TYPE (field)
TYPE IS (VectorFieldLis_)
  isok = .TRUE.
END SELECT
CALL OK(isok, "LIS_OMP gives VectorFieldLis_")
DEALLOCATE (field)

END PROGRAM main
