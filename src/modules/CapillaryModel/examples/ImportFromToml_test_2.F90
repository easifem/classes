!> author: Shion Shimizu
! date: 2026-12-20
! summary: Import capillary models from a toml file
!
! The input is ImportFromToml_test_1.toml, with the tables [gardner] and
! [vgm]. ImportFromToml with tomlName reads the file, either by its name
! or as an open TxtFile_, and gives the same model as ImportFromToml
! with the sub-table tomlName: same name, number of parameters,
! parameter values and parameter names.
!
! printToml = .TRUE. prints the table. The display unit is set to a text
! file, so that the test can read the printed table.
!
! In a debug build, a missing table raises one error and leaves the
! model unchanged. A release build does not check it, so the test calls
! it only in a debug build.

PROGRAM main
USE AbstractCapillaryModel_Class, ONLY: AbstractCapillaryModel_
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE ExceptionHandler_Class, ONLY: e
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
#endif
USE GardnerModel_Class, ONLY: GardnerModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
USE TxtFile_Class, ONLY: TxtFile_
USE VanGenuchtenMualemModel_Class, ONLY: VanGenuchtenMualemModel_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
TYPE(GardnerModel_) :: gref
TYPE(VanGenuchtenMualemModel_) :: vref
LOGICAL(LGT) :: isPrinted

CALL e%SetQuietMode(math%yes)

! Reference models, read with the table version
CALL GetValue(table=table, filename=tomlFileName)
node => NULL()
CALL toml_get(table, "gardner", node)
CALL gref%ImportFromToml(table=node)
node => NULL()
CALL toml_get(table, "vgm", node)
CALL vref%ImportFromToml(table=node)
node => NULL()
DEALLOCATE (table)

CALL OK(gref%GetTotalParameters() .EQ. 4, "reference Gardner: 4 params")
CALL OK(vref%GetTotalParameters() .EQ. 5, "reference VGM: 5 params")

! Test 1: Gardner model from the file name
BLOCK
  TYPE(GardnerModel_) :: obj
  CALL obj%ImportFromToml(tomlName="gardner", filename=tomlFileName)
  CALL CheckSame(obj, gref, "Gardner, filename")
END BLOCK

! Test 2: van Genuchten-Mualem model from the file name
BLOCK
  TYPE(VanGenuchtenMualemModel_) :: obj
  CALL obj%ImportFromToml(tomlName="vgm", filename=tomlFileName)
  CALL CheckSame(obj, vref, "VGM, filename")
END BLOCK

! Test 3: Gardner model from an open file
BLOCK
  TYPE(GardnerModel_) :: obj
  TYPE(TxtFile_) :: afile
  CALL afile%Initiate(filename=tomlFileName, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL obj%ImportFromToml(tomlName="gardner", afile=afile)
  CALL afile%DEALLOCATE()
  CALL CheckSame(obj, gref, "Gardner, afile")
END BLOCK

! Test 4: printToml = .TRUE. prints the table
CALL ImportAndCapture(isPrinted, printToml=math%yes)
CALL OK(isPrinted, "printToml = .TRUE. prints the table")

! Test 5: printToml = .FALSE. prints nothing
CALL ImportAndCapture(isPrinted, printToml=math%no)
CALL OK(.NOT. isPrinted, "printToml = .FALSE. prints nothing")

! Test 6: nothing is printed without printToml
CALL ImportAndCapture(isPrinted)
CALL OK(.NOT. isPrinted, "no printToml prints nothing")

#ifdef DEBUG_VER
! Test 7: a missing table raises one error in a debug build
BLOCK
  TYPE(GardnerModel_) :: obj
  INTEGER(I4B) :: nerr
  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%ImportFromToml(tomlName="nothere", filename=tomlFileName)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL e%SetStopOnError(math%yes)
  CALL OK(nerr .EQ. 1, "missing table: one error in debug")
  CALL OK(obj%GetTotalParameters() .EQ. 0, "missing table: model empty")
END BLOCK
#endif

CALL gref%DEALLOCATE()
CALL vref%DEALLOCATE()

CONTAINS

! Checks that obj is the same model as ref
SUBROUTINE CheckSame(obj, ref, label)
  CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: obj
  !! model read from the file
  CLASS(AbstractCapillaryModel_), INTENT(INOUT) :: ref
  !! model read from the table
  CHARACTER(*), INTENT(IN) :: label
  !! label of the checks
  INTEGER(I4B) :: n

  n = ref%GetTotalParameters()
  CALL OK(TRIM(obj%name) .EQ. TRIM(ref%name), label//": name")
  CALL OK(obj%GetTotalParameters() .EQ. n, label//": GetTotalParameters")
  IF (obj%GetTotalParameters() .NE. n) RETURN
  CALL OK(ALL(ABS(obj%params(1:n) - ref%params(1:n)) .LT. tol), &
          label//": params")
  CALL OK(ALL(obj%paramNames(1:n) .EQ. ref%paramNames(1:n)), &
          label//": paramNames")
END SUBROUTINE CheckSame

! Imports a Gardner model from the file and looks for a key in the output
SUBROUTINE ImportAndCapture(isFound, printToml)
  LOGICAL(LGT), INTENT(OUT) :: isFound
  !! true if the output has the key smax
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
  !! passed to ImportFromToml
  CHARACTER(*), PARAMETER :: fname = "./ImportFromToml_test_2_out.txt"
  TYPE(GardnerModel_) :: obj
  TYPE(TxtFile_) :: afile
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: ii

  CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL setDisplayProfile(DisplayProfileTerminal, unit=afile%GetUnitNo())

  CALL obj%ImportFromToml(tomlName="gardner", filename=tomlFileName, &
                          printToml=printToml)

  CALL setDisplayProfile(DisplayProfileTerminal)
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)

  isFound = .FALSE.
  IF (.NOT. ALLOCATED(lines)) RETURN
  DO ii = 1, SIZE(lines)
    IF (INDEX(lines(ii)%chars(), "smax") .GT. 0) isFound = .TRUE.
  END DO
END SUBROUTINE ImportAndCapture

END PROGRAM main
