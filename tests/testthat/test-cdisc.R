test_that("CDISC Define-XML round-trip preserves domains, codelists, units, ranges, and USUBJID link", {
  skip_if_not_installed("xml2")
  tmp_in <- tempfile(fileext = ".xml")
  tmp_out <- tempfile(fileext = ".xml")
  on.exit(unlink(c(tmp_in, tmp_out)), add = TRUE)

  xml_text <- paste(
    '<?xml version="1.0" encoding="UTF-8"?>',
    '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3"',
    '     xmlns:def="http://www.cdisc.org/ns/def/v2.1"',
    '     ODMVersion="1.3.2" FileType="Snapshot" FileOID="WF.TEST">',
    '  <Study OID="STUDY.01">',
    '    <GlobalVariables>',
    '      <StudyName>Phase 2 Trial</StudyName>',
    '    </GlobalVariables>',
    '    <MetaDataVersion OID="MDV.01" Name="Demo Study" def:DefineVersion="2.1.0">',
    '      <BasicDefinitions>',
    '        <MeasurementUnit OID="MU.YR" Name="Years">',
    '          <Symbol><TranslatedText xml:lang="en">years</TranslatedText></Symbol>',
    '        </MeasurementUnit>',
    '      </BasicDefinitions>',
    '      <ItemGroupDef OID="IG.DM" Name="DM" Domain="DM" Repeating="No" Purpose="Tabulation">',
    '        <ItemRef ItemOID="IT.DM.USUBJID" OrderNumber="1" Mandatory="Yes" KeySequence="1"/>',
    '        <ItemRef ItemOID="IT.DM.AGE" OrderNumber="2" Mandatory="Yes"/>',
    '        <ItemRef ItemOID="IT.DM.SEX" OrderNumber="3" Mandatory="Yes"/>',
    '      </ItemGroupDef>',
    '      <ItemGroupDef OID="IG.AE" Name="AE" Domain="AE" Repeating="Yes" Purpose="Tabulation">',
    '        <ItemRef ItemOID="IT.AE.USUBJID" OrderNumber="1" Mandatory="Yes"/>',
    '        <ItemRef ItemOID="IT.AE.AESEV" OrderNumber="2" Mandatory="No"/>',
    '      </ItemGroupDef>',
    '      <ItemDef OID="IT.DM.USUBJID" Name="USUBJID" DataType="text" Length="20">',
    '        <Description><TranslatedText xml:lang="en">Unique Subject ID</TranslatedText></Description>',
    '      </ItemDef>',
    '      <ItemDef OID="IT.DM.AGE" Name="AGE" DataType="integer" Length="3">',
    '        <Description>',
    '          <TranslatedText xml:lang="en">Age</TranslatedText>',
    '          <TranslatedText xml:lang="fr">Age (ans)</TranslatedText>',
    '        </Description>',
    '        <MeasurementUnitRef MeasurementUnitOID="MU.YR"/>',
    '        <RangeCheck Comparator="GE"><CheckValue>18</CheckValue></RangeCheck>',
    '        <RangeCheck Comparator="LE"><CheckValue>85</CheckValue></RangeCheck>',
    '        <def:Origin Type="Collected" Source="Investigator"/>',
    '      </ItemDef>',
    '      <ItemDef OID="IT.DM.SEX" Name="SEX" DataType="text" Length="1">',
    '        <Description><TranslatedText xml:lang="en">Sex</TranslatedText></Description>',
    '        <CodeListRef CodeListOID="CL.SEX"/>',
    '      </ItemDef>',
    '      <ItemDef OID="IT.AE.USUBJID" Name="USUBJID" DataType="text" Length="20">',
    '        <Description><TranslatedText xml:lang="en">Unique Subject ID</TranslatedText></Description>',
    '      </ItemDef>',
    '      <ItemDef OID="IT.AE.AESEV" Name="AESEV" DataType="text" Length="10">',
    '        <Description><TranslatedText xml:lang="en">Severity</TranslatedText></Description>',
    '        <CodeListRef CodeListOID="CL.SEV"/>',
    '      </ItemDef>',
    '      <CodeList OID="CL.SEX" Name="SEX" DataType="text">',
    '        <CodeListItem CodedValue="F" OrderNumber="1">',
    '          <Decode><TranslatedText xml:lang="en">Female</TranslatedText><TranslatedText xml:lang="fr">Femme</TranslatedText></Decode>',
    '          <Alias Context="nci:ExtCodeID" Name="C16576"/>',
    '        </CodeListItem>',
    '        <CodeListItem CodedValue="M" OrderNumber="2">',
    '          <Decode><TranslatedText xml:lang="en">Male</TranslatedText><TranslatedText xml:lang="fr">Homme</TranslatedText></Decode>',
    '        </CodeListItem>',
    '      </CodeList>',
    '      <CodeList OID="CL.SEV" Name="AESEV" DataType="text">',
    '        <EnumeratedItem CodedValue="MILD" OrderNumber="1"/>',
    '        <EnumeratedItem CodedValue="SEVERE" OrderNumber="2"/>',
    '      </CodeList>',
    '    </MetaDataVersion>',
    '  </Study>',
    '</ODM>',
    sep = "\n"
  )
  writeLines(xml_text, tmp_in)

  d <- read_dict(tmp_in, format = "cdisc")
  expect_true(is_wireframe_dict(d))
  expect_equal(dict_meta(d)$source_format, "cdisc")
  expect_equal(dict_meta(d)$title, "Phase 2 Trial")
  expect_true(validate_dict(d, error = FALSE)$valid)
  expect_equal(unique(d$table), c("DM", "AE"))

  # Automatic USUBJID DM -> AE relationship
  rels <- dict_meta(d)$relationships
  expect_equal(nrow(rels), 1L)
  expect_equal(rels$parent_table, "DM")
  expect_equal(rels$child_table, "AE")

  age_idx <- which(d$table == "DM" & d$name == "AGE")
  expect_equal(d$type[age_idx], "integer")
  expect_equal(d$units[age_idx], "years")
  expect_equal(d$min[age_idx], "18")
  expect_equal(d$max[age_idx], "85")
  expect_equal(d$label_fr[age_idx], "Age (ans)")
  expect_equal(d$ext[[age_idx]]$cdisc_origin_type, "Collected")

  sex_opts <- d$options[[which(d$table == "DM" & d$name == "SEX")]]
  expect_equal(sex_opts$option_label_fr, c("Femme", "Homme"))
  expect_equal(sex_opts$cdisc_alias[1L], "C16576")

  sev_opts <- d$options[[which(d$table == "AE" & d$name == "AESEV")]]
  expect_equal(sev_opts$option_code, c("MILD", "SEVERE"))

  # Round-trip write & re-read
  write_dict(d, tmp_out, format = "cdisc")
  d2 <- read_dict(tmp_out, format = "cdisc")
  expect_true(validate_dict(d2, error = FALSE)$valid)
  expect_equal(d2$name, d$name)
  expect_equal(d2$units[d2$name == "AGE"], "years")
  expect_equal(d2$min[d2$name == "AGE"], "18")
  expect_equal(d2$max[d2$name == "AGE"], "85")
  expect_equal(d2$options[[which(d2$name == "SEX")]]$cdisc_alias[1L], "C16576")
  expect_equal(nrow(dict_meta(d2)$relationships), 1L)

  # Simulate multi-table trial data
  sim <- gen_data(d2, n = 15, seed = 3)
  expect_true(all(sim$DM$AGE >= 18 & sim$DM$AGE <= 85))
  expect_true(all(sim$AE$USUBJID %in% sim$DM$USUBJID))
})

test_that("CDISC regressions: missing Mandatory/Comparator, NA meta, primary label, integer codelist, en-US tag", {
  skip_if_not_installed("xml2")
  tmp_def <- tempfile(fileext = ".xml")
  tmp_na <- tempfile(fileext = ".xml")
  tmp_lbl <- tempfile(fileext = ".xml")
  on.exit(unlink(c(tmp_def, tmp_na, tmp_lbl)), add = TRUE)

  # Missing Mandatory & Comparator do not crash; codelist integer DataType & en-US tag survive round-trip
  xml_min <- paste(
    '<ODM xmlns="http://www.cdisc.org/ns/odm/v1.3" ODMVersion="1.3.2" FileType="Snapshot" FileOID="F1">',
    '  <Study OID="S1"><MetaDataVersion OID="M1" Name="Min Study">',
    '    <ItemGroupDef OID="IG.DM">',
    '      <ItemRef ItemOID="IT.GRADE"/>',
    '    </ItemGroupDef>',
    '    <ItemDef OID="IT.GRADE" Name="GRADE" DataType="integer">',
    '      <Description><TranslatedText xml:lang="en-US">Severity Grade</TranslatedText></Description>',
    '      <CodeListRef CodeListOID="CL.GRADE"/>',
    '      <RangeCheck><CheckValue>1</CheckValue></RangeCheck>',
    '    </ItemDef>',
    '    <CodeList OID="CL.GRADE" DataType="integer">',
    '      <CodeListItem CodedValue="1"><Decode><TranslatedText xml:lang="en-US">Mild</TranslatedText></Decode></CodeListItem>',
    '    </CodeList>',
    '  </MetaDataVersion></Study>',
    '</ODM>',
    sep = "\n"
  )
  writeLines(xml_min, tmp_def)
  d_min <- read_dict(tmp_def, format = "cdisc")
  expect_true(validate_dict(d_min, error = FALSE)$valid)
  expect_true(is.na(d_min$required[1L]))
  expect_equal(d_min$ext[[1L]]$cdisc_data_type, "integer")

  write_dict(d_min, tmp_na, format = "cdisc")
  raw_min <- paste(readLines(tmp_na, warn = FALSE), collapse = "\n")
  expect_true(grepl('DataType="integer"', raw_min, fixed = TRUE))
  expect_true(grepl('xml:lang="en-US"', raw_min, fixed = TRUE))
  expect_true(grepl('OID="CL.GRADE"', raw_min, fixed = TRUE))

  # Default NA title/id never writes literal "NA"; label + label_fr without label_en preserves primary label
  d_bare <- new_wireframe_dict(tibble::tibble(
    name = "age",
    type = "integer",
    label = "Age",
    label_fr = "Age (ans)"
  ))
  write_dict(d_bare, tmp_lbl, format = "define_xml")
  raw_lbl <- paste(readLines(tmp_lbl, warn = FALSE), collapse = "\n")
  expect_false(grepl(">NA<", raw_lbl, fixed = TRUE))
  expect_false(grepl('="NA"', raw_lbl, fixed = TRUE))
  d_lbl2 <- read_dict(tmp_lbl, format = "cdisc")
  expect_equal(d_lbl2$label, "Age")
  expect_equal(d_lbl2$label_fr, "Age (ans)")
})
