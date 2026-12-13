!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Display a LIS scalar field
!
! Display writes whether the LIS vector is available. If it is, the
! values of the LIS vector are copied into realVec and the node field
! is displayed. An empty field only writes that the LIS vector is not
! available. Here the output goes to a scratch file, which is read
! back. Display does not change the values of the field.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ScalarFieldLis_test.toml"
CHARACTER(*), PARAMETER :: key = "ScalarFieldLis_ is available:"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: u, empty
REAL(DFP) :: src(6), found(6)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

src = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
CALL u%SetMultiple(istart=1, iend=6, stride=1, VALUE=src)

! Test 1: an initiated field writes "available: TRUE" and its data
BLOCK
  INTEGER(I4B) :: unitno, nlines
  LOGICAL(LGT) :: found_key

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE", &
        form="FORMATTED")
  CALL u%Display(msg="u", unitno=unitno)
  CALL ReadBack(unitno, key//" TRUE", nlines, found_key)
  CLOSE (unitno)

  CALL OK(found_key, "Display: availability line")
  CALL OK(nlines .GT. 1, "Display: node field data")
END BLOCK

! Test 2: Display does not change the values
BLOCK
  CALL u%GetMultiple(istart=1, iend=6, stride=1, VALUE=found, &
                     tsize=tsize)
  CALL OK(ALL(ABS(found - src) .LT. tol), "Display: values unchanged")
END BLOCK

! Test 3: an empty field writes only the availability
BLOCK
  INTEGER(I4B) :: unitno, nlines
  LOGICAL(LGT) :: found_key

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE", &
        form="FORMATTED")
  CALL empty%Display(msg="empty", unitno=unitno)
  CALL ReadBack(unitno, key//" FALSE", nlines, found_key)
  CLOSE (unitno)

  CALL OK(found_key, "Display empty: not available")
  CALL OK(nlines .EQ. 1, "Display empty: one line")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()

CONTAINS

! Count the lines of the file and look for the line with text
SUBROUTINE ReadBack(unitno, text, nlines, found_key)
  INTEGER(I4B), INTENT(IN) :: unitno
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B), INTENT(OUT) :: nlines
  LOGICAL(LGT), INTENT(OUT) :: found_key
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: ios

  REWIND (unitno)
  nlines = 0
  found_key = .FALSE.
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    nlines = nlines + 1
    IF (INDEX(line, text) .GT. 0) found_key = .TRUE.
  END DO readloop
END SUBROUTINE ReadBack

END PROGRAM main
