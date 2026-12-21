!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Initiate a field by copying the common data of another field
!
! AbstractFieldInitiate with obj2 copies the data of AbstractField_
! from obj2 to obj: isInit, name, engine, fieldType, comm, myRank,
! numProcs, global_n, local_n, is and ie. lis_ptr is not copied, because
! the LIS object belongs to obj2. obj2 must be initiated and obj must not
! be. ScalarField_ is the concrete field.

PROGRAM main
USE AbstractField_Class, ONLY: AbstractFieldDeallocate
USE AbstractField_Class, ONLY: AbstractFieldInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldOpt_Class, ONLY: TypeField => TypeFieldOpt
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ScalarField_) :: x, y

CALL e%SetQuietMode(math%yes)

CALL AbstractFieldInitiate(obj=x, name="u", engine="NATIVE_SERIAL", &
                           fieldType=TypeField%constant, comm=2, &
                           local_n=5, global_n=7)

! Test 1: y gets the common data of x
BLOCK
  x%lis_ptr = 25
  CALL AbstractFieldInitiate(obj=y, obj2=x)
  CALL OK(y%IsInitiated(), "Initiate copy: IsInitiated")
  CALL OK(y%GetName() .EQ. "u", "Initiate copy: name")
  CALL OK(y%GetEngineName() .EQ. "NATIVE_SERIAL", "Initiate copy: engine")
  CALL OK(y%GetFieldType() .EQ. TypeField%constant, &
          "Initiate copy: fieldType")
  CALL OK(y%IsConstant(), "Initiate copy: IsConstant")
  CALL OK(y%GetComm() .EQ. 2, "Initiate copy: comm")
  CALL OK(y%GetLocal_n() .EQ. 5, "Initiate copy: local_n")
  CALL OK(y%GetGlobal_n() .EQ. 7, "Initiate copy: global_n")
  CALL OK(y%lis_ptr .EQ. 0, "Initiate copy: lis_ptr is not copied")
  CALL OK(x%lis_ptr .EQ. 25, "Initiate copy: lis_ptr of obj2 is kept")
END BLOCK

! Test 2: the copy is independent of the source
BLOCK
  CALL y%SetName("v")
  CALL OK(x%GetName() .EQ. "u", "Initiate copy: source name kept")
  CALL OK(y%GetName() .EQ. "v", "Initiate copy: copy renamed")
END BLOCK

CALL AbstractFieldDeallocate(x)
CALL AbstractFieldDeallocate(y)
END PROGRAM main
