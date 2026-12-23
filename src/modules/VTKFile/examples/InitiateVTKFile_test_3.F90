!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Initiate an ImageData file with a real origin and spacing
!
! The origin and the spacing of ImageData are reals, so a grid can have
! the spacing 0.1 and a negative origin. Without the two arguments the
! origin is 0 and the spacing is 1.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_IMAGEDATA
USE VTKFile_Class, ONLY: VTKFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: file1 = "./InitiateVTKFile_test_3a.vti"
CHARACTER(*), PARAMETER :: file2 = "./InitiateVTKFile_test_3b.vti"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(VTKFile_) :: obj
CHARACTER(:), ALLOCATABLE :: aval
REAL(DFP) :: found(3)

CALL e%SetQuietMode(math%yes)

! Test 1: origin and spacing that are not whole numbers
BLOCK
  REAL(DFP), PARAMETER :: origin(3) = [-0.5_DFP, 0.0_DFP, 1.25_DFP]
  REAL(DFP), PARAMETER :: spacing(3) = [0.1_DFP, 0.2_DFP, 1.0E-3_DFP]

  CALL obj%InitiateVTKFile(filename=file1, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=VTK_IMAGEDATA, &
                           WholeExtent=[0, 4, 0, 4, 0, 2], &
                           Origin=origin, SPACING=spacing)
  CALL obj%CLOSE()

  aval = AttrValue(file1, "Origin")
  READ (aval, *) found
  CALL OK(ALL(ABS(found - origin) .LT. tol), &
          "InitiateVTKFile: real Origin")
  CALL OK(aval .EQ. TRIM(ADJUSTL(aval)) .AND. &
          LEN(aval) .EQ. LEN_TRIM(aval), &
          "InitiateVTKFile: no blanks around Origin")

  aval = AttrValue(file1, "Spacing")
  READ (aval, *) found
  CALL OK(ALL(ABS(found - spacing) .LT. tol), &
          "InitiateVTKFile: real Spacing")
  CALL OK(aval .EQ. TRIM(ADJUSTL(aval)) .AND. &
          LEN(aval) .EQ. LEN_TRIM(aval), &
          "InitiateVTKFile: no blanks around Spacing")

  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

! Test 2: default origin and spacing
BLOCK
  CALL obj%InitiateVTKFile(filename=file2, mode="NEW", &
                           dataFormat=VTK_ASCII, &
                           dataStructureType=VTK_IMAGEDATA, &
                           WholeExtent=[0, 4, 0, 4, 0, 2])
  CALL obj%CLOSE()

  aval = AttrValue(file2, "Origin")
  READ (aval, *) found
  CALL OK(ALL(ABS(found) .LT. tol), "InitiateVTKFile: default Origin")

  aval = AttrValue(file2, "Spacing")
  READ (aval, *) found
  CALL OK(ALL(ABS(found - 1.0_DFP) .LT. tol), &
          "InitiateVTKFile: default Spacing")

  CALL obj%DEALLOCATE(delete=math%yes)
END BLOCK

IF (ALLOCATED(aval)) DEALLOCATE (aval)

CONTAINS

! Return the value of an attribute of the ImageData tag, without the
! quotes. The result is empty if the tag or the attribute is missing.
FUNCTION AttrValue(fname, name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: name
  !! attribute name
  CHARACTER(:), ALLOCATABLE :: ans
  !! attribute value
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat, i1, i2

  ans = ""
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, "<ImageData ") .GT. 0) EXIT readLoop
  END DO readLoop
  CLOSE (unitNo)
  IF (iostat .NE. 0) RETURN

  i1 = INDEX(aline, " "//name//'="')
  IF (i1 .EQ. 0) RETURN
  i1 = i1 + LEN(name) + 3
  i2 = INDEX(aline(i1:), '"')
  ans = aline(i1:i1 + i2 - 2)
END FUNCTION AttrValue

END PROGRAM main
