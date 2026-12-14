!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Initiate the data common to all fields
!
! AbstractFieldInitiate with name and engine sets the data of
! AbstractField_ that all fields share. A ScalarField_ is used as the
! concrete field; no mesh or FEDOF is needed for this data. The
! optional arguments fieldType, comm, local_n and global_n default to
! TypeField%normal and zero.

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

! Test 1: a new field is not initiated
BLOCK
  CALL OK(.NOT. x%IsInitiated(), "Initiate: not initiated before")
END BLOCK

! Test 2: only name and engine, the other data takes the defaults
BLOCK
  CALL AbstractFieldInitiate(obj=x, name="u", engine="NATIVE_SERIAL")
  CALL OK(x%IsInitiated(), "Initiate: IsInitiated")
  CALL OK(x%GetName() .EQ. "u", "Initiate: name")
  CALL OK(x%GetEngineName() .EQ. "NATIVE_SERIAL", "Initiate: engine")
  CALL OK(x%GetFieldType() .EQ. TypeField%normal, &
          "Initiate: default fieldType")
  CALL OK(x%GetComm() .EQ. 0, "Initiate: default comm")
  CALL OK(x%GetLocal_n() .EQ. 0, "Initiate: default local_n")
  CALL OK(x%GetGlobal_n() .EQ. 0, "Initiate: default global_n")
  CALL OK(x%GetMyRank() .EQ. 0, "Initiate: myRank is not changed")
END BLOCK

! Test 3: all optional arguments are given
BLOCK
  CALL AbstractFieldInitiate(obj=y, name="p", engine="NATIVE_SERIAL", &
                             fieldType=TypeField%constant, comm=3, &
                             local_n=8, global_n=10)
  CALL OK(y%GetName() .EQ. "p", "Initiate options: name")
  CALL OK(y%GetFieldType() .EQ. TypeField%constant, &
          "Initiate options: fieldType")
  CALL OK(y%GetComm() .EQ. 3, "Initiate options: comm")
  CALL OK(y%GetLocal_n() .EQ. 8, "Initiate options: local_n")
  CALL OK(y%GetGlobal_n() .EQ. 10, "Initiate options: global_n")
END BLOCK

! Test 4: a second call on an initiated field replaces the data
BLOCK
  CALL AbstractFieldInitiate(obj=y, name="q", engine="NATIVE_OMP")
  CALL OK(y%GetName() .EQ. "q", "Initiate again: name")
  CALL OK(y%GetEngineName() .EQ. "NATIVE_OMP", "Initiate again: engine")
  CALL OK(y%GetFieldType() .EQ. TypeField%normal, &
          "Initiate again: fieldType back to default")
  CALL OK(y%GetLocal_n() .EQ. 0, "Initiate again: local_n back to 0")
END BLOCK

CALL AbstractFieldDeallocate(x)
CALL AbstractFieldDeallocate(y)
END PROGRAM main
