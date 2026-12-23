SELECT CASE (LowerCase(TRIM(ADJUSTL(paletteName))))
CASE ('set1')
  pltname = 'set1'
  palette(1:maxcolors) = ["#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", &
                          "#FF7F00", "#FFFF33", "#A65628", "#F781BF"]
CASE ('set2')
  pltname = 'set2'
  palette(1:maxcolors) = ["#66C2A5", "#FC8D62", "#8DA0CB", "#E78AC3", &
                          "#A6D854", "#FFD92F", "#E5C494", "#B3B3B3"]
CASE ('set3')
  pltname = 'set3'
  palette(1:maxcolors) = ["#8DD3C7", "#FFFFB3", "#BEBADA", "#FB8072", &
                          "#80B1D3", "#FDB462", "#B3DE69", "#FCCDE5"]
CASE ('palette1')
  pltname = 'palette1'
  palette(1:maxcolors) = ["#FBB4AE", "#B3CDE3", "#CCEBC5", "#DECBE4", &
                          "#FED9A6", "#FFFFCC", "#E5D8BD", "#FDDAEC"]
CASE ('palette2')
  pltname = 'palette2'
  palette(1:maxcolors) = ["#B3E2CD", "#FDCDAC", "#CDB5E8", "#F4CAE4", &
                          "#D6F5C9", "#FFF2AE", "#F1E2CC", "#CCCCCC"]
CASE ('paired')
  pltname = 'paired'
  palette(1:maxcolors) = ["#A6CEE3", "#1F78B4", "#B2DF8A", "#33A02C", &
                          "#FB9A99", "#E31A1C", "#FDBF6F", "#FF7F00"]
CASE ('dark2')
  pltname = 'dark2'
  palette(1:maxcolors) = ["#1B9E77", "#D95F02", "#7570B3", "#E7298A", &
                          "#66A61E", "#E6AB02", "#A6761D", "#666666"]
CASE ('accent')
  pltname = 'accent'
  palette(1:maxcolors) = ["#7FC97F", "#BEAED4", "#FDC086", "#FFFF99", &
                          "#386CB0", "#F0027F", "#BF5B17", "#666666"]
CASE ('jet')
  maxcolors = 9
  pltname = 'jet'
  palette(1:maxcolors) = ['#000090', '#000fff', '#0090ff', '#0fffee', &
                        '#90ff70', '#ffee00', '#ff7000', '#ee0000', '#7f0000']
! The next palettes are the Scientific colour maps 9.0.0 of F. Crameri,
! doi:10.5281/zenodo.1243862. Copyright (c) 2026, Fabio Crameri, MIT License.
! Each one has 17 of the 256 colours at equal steps; gnuplot interpolates.
CASE ('lapaz')
  maxcolors = 17
  pltname = 'lapaz'
  palette(1:maxcolors) = &
    ["#1F0B57", "#23266D", "#253C80", "#27518F", "#2A659A", "#2D76A0", &
     "#3486A2", "#4093A1", "#549F9D", "#6BA695", "#85AB8B", "#9EAE83", &
     "#B8B481", "#D5C090", "#EDD2AF", "#FAE3D3", "#FFF1F0"]
CASE ('batlow')
  maxcolors = 17
  pltname = 'batlow'
  palette(1:maxcolors) = &
    ["#011959", "#0D315D", "#114360", "#175262", "#226061", "#356A59", &
     "#4D734D", "#677B3E", "#828231", "#9F892B", "#BE9035", "#DB954B", &
     "#F19D6B", "#FCA890", "#FDB4B4", "#FCBFD6", "#FACCFA"]
CASE ('vik')
  maxcolors = 17
  pltname = 'vik'
  palette(1:maxcolors) = &
    ["#020A27", "#192C4A", "#2C4968", "#3F6685", "#5181A0", "#739DB6", &
     "#9FBCCD", "#CFDDE6", "#F7F5F4", "#E8D6CD", "#D3B1A1", "#BF8F77", &
     "#A97156", "#8C5844", "#6C3D31", "#49201C", "#270408"]
CASE ('roma')
  maxcolors = 17
  pltname = 'roma'
  palette(1:maxcolors) = &
    ["#7E1700", "#8F3C0C", "#9D5818", "#A97223", "#B68C32", "#C4AA4A", &
     "#D0CA72", "#D1E2A1", "#C0EAC3", "#A2E5D4", "#79D2D7", "#53B8D1", &
     "#399DC7", "#2B84BC", "#226AB1", "#194FA5", "#033198"]

CASE default
  PRINT *, modName//": color_palettes: wrong palette name"
  PRINT *, 'gnuplot default palette will be used!'
  paletteScript = ' ' ! empty palette is returned!
  RETURN
END SELECT
