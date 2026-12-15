!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Padding of string attributes
!
! Scalar and rank-1 string attributes are stored as fixed-length strings
! with the padding H5T_STR_NULLPAD, like string datasets.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE HDF5, ONLY: H5ACLOSE_F
  USE HDF5, ONLY: H5AGET_TYPE_F
  USE HDF5, ONLY: H5AOPEN_BY_NAME_F
  USE HDF5, ONLY: H5T_STR_NULLPAD_F
  USE HDF5, ONLY: H5TCLOSE_F
  USE HDF5, ONLY: H5TGET_STRPAD_F
  USE HDF5, ONLY: HID_T
  USE HDF5File_Class, ONLY: HDF5File_
  USE String_Class, ONLY: String
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "WriteAttribute_test_6.h5"
  TYPE(HDF5File_) :: obj
  TYPE(String) :: names(2), unit, found

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  unit = "meter"
  names(1) = "x"
  names(2) = "xyz"

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL obj%WRITE(dsetname="/x", vals=1.0_DFP)
  CALL obj%WriteAttribute(obj_name="/x", attr_name="unit", attr_val=unit)
  CALL obj%WriteAttribute(obj_name="/x", attr_name="note", attr_val="abc")
  CALL obj%WriteAttribute(obj_name="/x", attr_name="names", attr_val=names)
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()

  ! Test 1: all string attributes have the same padding
  BLOCK
    CALL OK(StrPad("unit") .EQ. H5T_STR_NULLPAD_F, "padding: String")
    CALL OK(StrPad("note") .EQ. H5T_STR_NULLPAD_F, "padding: character")
    CALL OK(StrPad("names") .EQ. H5T_STR_NULLPAD_F, "padding: rank 1")
  END BLOCK

  ! Test 2: the value is read back
  BLOCK
    CALL obj%ReadAttribute(obj_name="/x", attr_name="unit", attr_val=found)
    CALL OK(found%chars() .EQ. "meter", "value of the String attribute")
  END BLOCK

  CALL obj%DEALLOCATE()

CONTAINS

  ! Padding of the string attribute attr_name of the dataset /x
  FUNCTION StrPad(attr_name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: attr_name
    INTEGER :: ans
    INTEGER(HID_T) :: attr_id, atype
    INTEGER :: ierr
    CALL H5AOPEN_BY_NAME_F(obj%file_id, "/x", attr_name, attr_id, ierr)
    CALL H5AGET_TYPE_F(attr_id, atype, ierr)
    CALL H5TGET_STRPAD_F(atype, ans, ierr)
    CALL H5TCLOSE_F(atype, ierr)
    CALL H5ACLOSE_F(attr_id, ierr)
  END FUNCTION StrPad

END PROGRAM main
