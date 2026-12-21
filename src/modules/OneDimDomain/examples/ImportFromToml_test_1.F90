!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a OneDimDomain from a table of a TOML file
!
! ImportFromToml(tomlName, filename) opens the TOML file, finds the
! table tomlName and reads its keys domain, totalElements and
! elemLength. The file ImportFromToml_test_1.toml has three tables:
!
! [onedimDomain1]
! domain = [0.0, 2.0]
! totalElements = 4
!
! [onedimDomain2]
! domain = [0.0, 2.0]
! elemLength = 0.25
!
! [onedimDomain3]
! domain = [0.0, 2.0]
! totalElements = 4
! elemLength = [0.5, 0.25, 0.75, 0.5]
!
! Write the domain ends as reals (0.0, not 0).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: domain and totalElements give uniform elements
BLOCK
  TYPE(OneDimDomain_) :: obj
  REAL(DFP) :: dom(2)

  CALL obj%ImportFromToml(tomlName="onedimDomain1", filename=filename)
  dom = obj%GetDomain()
  CALL OK(ALL(ABS(dom - [0.0_DFP, 2.0_DFP]) .LT. tol), &
          "ImportFromToml: [onedimDomain1] domain")
  CALL OK(obj%GetTotalElements() .EQ. 4, &
          "ImportFromToml: [onedimDomain1] totalElements")
  CALL OK(ABS(obj%GetElemLength(globalElement=1) - 0.5_DFP) .LT. tol, &
          "ImportFromToml: [onedimDomain1] elemLength")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: domain and one elemLength give uniform elements
BLOCK
  TYPE(OneDimDomain_) :: obj

  CALL obj%ImportFromToml(tomlName="onedimDomain2", filename=filename)
  CALL OK(obj%GetTotalElements() .EQ. 8, &
          "ImportFromToml: [onedimDomain2] totalElements")
  CALL OK(obj%GetTotalNodes() .EQ. 9, &
          "ImportFromToml: [onedimDomain2] totalNodes")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=9) - 2.0_DFP) .LT. tol, &
          "ImportFromToml: [onedimDomain2] last node")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: domain, totalElements and a list give one length per element
BLOCK
  TYPE(OneDimDomain_) :: obj

  CALL obj%ImportFromToml(tomlName="onedimDomain3", filename=filename, &
                          printToml=math%yes)
  CALL OK(obj%GetTotalElements() .EQ. 4, &
          "ImportFromToml: [onedimDomain3] totalElements")
  CALL OK(ABS(obj%GetElemLength(globalElement=2) - 0.25_DFP) .LT. tol, &
          "ImportFromToml: [onedimDomain3] elemLength(2)")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=3) - 0.75_DFP) .LT. tol, &
          "ImportFromToml: [onedimDomain3] node 3")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=5) - 2.0_DFP) .LT. tol, &
          "ImportFromToml: [onedimDomain3] last node")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
