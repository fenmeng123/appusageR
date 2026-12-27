test_that("bundled dictionary exposes its approved version and raw identity contract", {
  env <- new.env(parent = emptyenv())
  utils::data("app_category_dictionary", package = "appusageR", envir = env)
  dict <- env$app_category_dictionary
  provenance <- attr(dict, "dictionary_provenance")
  expect_identical(class(dict), "data.frame")
  expect_true(all(vapply(dict, is.character, logical(1))))
  expect_identical(provenance$dictionary_version, "2.2.9")
  expect_identical(dictionary_metadata(read_app_category_dictionary())$dictionary_version,
                   provenance$dictionary_version)
  expect_identical(provenance$parent_mapping_version, "2.2.8")
  expect_identical(provenance$parent_release_review$dictionary_version, "2.2.8")
  expect_identical(provenance$base_release_review$legacy_dictionary_version, "v261019")
  expect_identical(provenance$legacy_parent_mapping_version, "v261019")
  expect_identical(provenance$redistribution_license, "GPL-3")
  expect_identical(nrow(dict), 28088L)
  expect_identical(names(dict), c("App_Name", "App_Name_Repaired", "App_UUID",
                                 "Level_1_Category", "Level_2_Category"))
  expect_identical(sum(is.na(dict$App_Name_Repaired[seq_len(11849L)])), 11003L)
  expect_identical(dict$App_UUID[[11844]], "com.perol.\u5b89    \u5168    \u670d    \u52a1    ")
})

test_that("unresolved identities remain distinct from identified tools", {
  env <- new.env(parent = emptyenv())
  utils::data("app_category_dictionary", package = "appusageR", envir = env)
  dict <- env$app_category_dictionary
  provenance <- attr(dict, "dictionary_provenance")
  expect_identical(provenance$approved_high_confidence_identities, 1360L)
  expect_identical(provenance$approved_medium_confidence_identities, 6555L)
  expect_identical(provenance$maintainer_assigned_functional_identities, 33L)
  expect_identical(provenance$user_assigned_residual_identities, 2396L)
  expect_identical(provenance$remaining_residual_rows, 2467L)
  expect_identical(provenance$reclassified_rows_this_release, 166L)
  expect_identical(provenance$reclassified_identities_this_release, 166L)
  expect_identical(provenance$fully_reclassified_identities_this_release, 166L)
  expect_identical(provenance$reviewed_functional_identities_this_release, 166L)
  expect_identical(provenance$reviewed_functional_identities_cumulative, 3774L)
  expect_identical(provenance$corrected_functional_rows_this_release, 0L)
  expect_identical(provenance$repaired_names_this_release, 0L)
  expect_identical(provenance$cleared_repaired_names_this_release, 0L)
  expect_identical(provenance$reviewed_residual_rows_this_release, 2011L)
  expect_identical(provenance$reviewed_functional_rows_this_release, 0L)
  expect_identical(provenance$functional_level_1_count, 14L)
  expect_identical(provenance$functional_level_2_count, 31L)
  residual <- dict$Level_2_Category == "Unclassified"
  expect_identical(sum(residual), 2467L)
  expect_false(any(dict$Level_1_Category == "Others"))
  expect_identical(provenance$residual_level_1, "Utilities and Tools")
  expect_true(all(dict$Level_1_Category[residual] == provenance$residual_level_1))
  expect_identical(length(unique(dict$Level_1_Category)), 14L)
  expect_identical(length(unique(dict$Level_2_Category[!residual])), 31L)
  expect_identical(length(unique(tolower(trimws(dict$App_UUID[residual])))), 2396L)
  app <- dict[which(residual)[[1L]], , drop = FALSE]
  out <- add_app_categories(data.frame(package_name = app$App_UUID,
                                     app_name = app$App_Name), dict)
  expect_identical(out$app_category_match_status, "matched")
  expect_identical(out$Level_1_Category, "Utilities and Tools")
  expect_identical(out$Level_2_Category, "Unclassified")
})

test_that("joint package and name matches reproduce both dictionary levels", {
  env <- new.env(parent = emptyenv())
  utils::data("app_category_dictionary", package = "appusageR", envir = env)
  dict <- env$app_category_dictionary
  for (field in c("App_Name", "App_Name_Repaired")) {
    keep <- !is.na(dict[[field]]) & nzchar(dict[[field]])
    out <- add_app_categories(data.frame(
      package_name = dict$App_UUID[keep], app_name = dict[[field]][keep]
    ))
    expect_true(all(out$app_category_match_status == "matched"))
    expect_identical(out$Level_1_Category, dict$Level_1_Category[keep])
    expect_identical(out$Level_2_Category, dict$Level_2_Category[keep])
  }
})

test_that("corrected app names agree with exact package and name-only matches", {
  env <- new.env(parent = emptyenv())
  utils::data("app_category_dictionary", package = "appusageR", envir = env)
  dict <- env$app_category_dictionary
  keys <- c("com.xs.onliney", "com.zol.android", "com.zzol.huawei")
  labels <- c("\u50cf\u7d20\u8054\u673a", "\u4e2d\u5173\u6751\u5728\u7ebf", "\u5de8\u517d\u6218\u573a")
  i <- match(keys, dict$App_UUID)
  expect_identical(dict$App_Name[i], c(keys[1], labels[2], keys[3]))
  expect_identical(dict$App_Name_Repaired[i], c(labels[1], NA_character_, labels[3]))
  inputs <- data.frame(
    package_name = c(keys, rep(NA_character_, 4L)),
    app_name = c(dict$App_Name[i], labels, "\u756a\u8304\u7545\u542c")
  )
  out <- add_app_categories(inputs, dict)
  expect_true(all(out$app_category_match_status == "matched"))
  expect_identical(out$Level_1_Category, c(
    rep(c("Video Gaming", "Information Seeking", "Video Gaming"), 2L),
    "Music and Audio"
  ))
  expect_identical(out$Level_2_Category, c(
    rep(c("Gaming Support", "News and Magazines", "Gameplay"), 2L),
    "Podcasts and Audiobooks"
  ))
})

test_that("OnePlus community and hotspot settings have distinct name and package matches", {
  env <- new.env(parent = emptyenv())
  utils::data("app_category_dictionary", package = "appusageR", envir = env)
  dict <- env$app_category_dictionary
  keys <- c("com.oneplus.bbs", "com.oneplus.wifiapsettings")
  labels <- c("\u4e00\u52a0\u793e\u533a", "\u4e00\u52a0 Wi-Fi \u70ed\u70b9\u8bbe\u7f6e")
  i <- match(keys, dict$App_UUID)
  expect_identical(dict$App_Name[i], c(labels[1], keys[2]))
  expect_identical(dict$App_Name_Repaired[i[2]], labels[2])
  inputs <- data.frame(
    package_name = c(keys, keys, NA_character_, NA_character_),
    app_name = c(dict$App_Name[i], NA_character_, NA_character_, labels)
  )
  out <- add_app_categories(inputs, dict)
  expect_true(all(out$app_category_match_status == "matched"))
  expect_false(any(out$app_category_name_disagreement[1:2]))
  expect_identical(out$Level_1_Category,
                   rep(c("Social Networking", "Utilities and Tools"), 3L))
  expect_identical(out$Level_2_Category,
                   rep(c("Social Networks", "System Utilities"), 3L))
})

test_that("reviewed names resolve to the same categories as their original packages", {
  env <- new.env(parent = emptyenv())
  utils::data("app_category_dictionary", package = "appusageR", envir = env)
  dict <- env$app_category_dictionary
  keys <- c(
    "cn.gov.pbc.dcep", "com.android.mh.d1690001597213125317",
    "com.join.android.app.mgsim.wufun", "com.tzxda.mojgdzj",
    "icelamp.ConverCnToPinyin", "com.lsj.market",
    "com.huawei.featurelayer.sharedfeature.map", "com.huawei.maps.app"
  )
  labels <- c(
    "\u6570\u5b57\u4eba\u6c11\u5e01", "\u840c\u841d\u793e", "\u609f\u996d\u6e38\u620f\u5385", "\u8611\u83c7\u89c6\u9891",
    "\u6c49\u5b57\u8f6c\u62fc\u97f3", "\u8001\u53f8\u673a\u8f6f\u4ef6\u5e93", "\u534e\u4e3a\u5730\u56fe\u670d\u52a1", "\u82b1\u74e3\u5730\u56fe"
  )
  cleared <- c("com.cnmb.cn.bnbd.slf", "com.wufan.test2019084257488477",
               "ihwrfq.wnwocx.ekdrbp")
  expect_identical(dict$App_UUID[match(cleared, dict$App_UUID)], cleared)
  expect_identical(dict$App_Name_Repaired[match(cleared, dict$App_UUID)],
                   rep(NA_character_, 3L))
  expect_identical(dict$App_Name_Repaired[match("com.shixin.lsjrjk", dict$App_UUID)],
                   labels[6])
  expect_identical(dict$App_Name_Repaired[match(keys[8], dict$App_UUID)], labels[8])
  inputs <- data.frame(package_name = c(keys, rep(NA_character_, length(keys))),
                       app_name = rep(labels, 2L))
  out <- add_app_categories(inputs, dict)
  expect_true(all(out$app_category_match_status == "matched"))
  expect_false(any(out$app_category_name_disagreement[seq_along(keys)]))
  expected <- c("Shopping Services", "Comic Viewing", "Gaming Support",
                "Video Streaming", "Books and Reference",
                "Nongaming Software Libraries", "System Utilities",
                "Travel and Mobility")
  expect_identical(out$Level_2_Category, rep(expected, 2L))
  expect_identical(out$Level_1_Category, rep(c(
    "Shopping and Lifestyle", "Recreational Reading", "Video Gaming",
    "Video Streaming", "Education and Business", "Utilities and Tools",
    "Utilities and Tools", "Shopping and Lifestyle"
  ), 2L))
})

test_that("bundled labels implement author overrides and have consistent parents", {
  env <- new.env(parent = emptyenv())
  utils::data("app_category_dictionary", package = "appusageR", envir = env)
  dict <- env$app_category_dictionary
  prepared <- as_app_category_dictionary(dict)
  expect_identical(attr(prepared, "app_category_diagnostics")$n_app_uuid_conflicts, 15L)
  expected_reused <- c(
    "com.bz.jzapp",
    "com.example.app",
    "com.example.myapplication",
    "com.hihonor.recordassistant",
    "com.hswl.cargo_owner.cargo_owner",
    "com.hyc",
    "com.netease.skz",
    "com.samsung.android.onetouch",
    "com.shuixia.videoplay",
    "com.szxinlianyun.yunjx.dagge",
    "com.unitytechnologies.com.unity.template.urpblank",
    "com.westingware.jzjx.student",
    "com.yueg.mfpthpk",
    "com.yulore.framework",
    "com.yunkun.yksd"
  )
  expect_setequal(names(attr(prepared, "app_category_candidates")), expected_reused)
  unknown <- add_app_categories(data.frame(package_name = expected_reused,
    app_name = NA_character_), prepared)
  expect_true(all(unknown$app_category_match_status == "conflict"))
  expect_true(all(is.na(unknown$Level_2_Category)))
  parents <- split(dict$Level_1_Category, dict$Level_2_Category)
  expect_true(all(vapply(parents, function(x) length(unique(x)) == 1L, logical(1))))
  out <- add_app_categories(data.frame(
    package_name = c("com.vivo.wallet", "com.xyn.wskai", "com.vortex"),
    app_name = "synthetic name"
  ), dict)
  expect_identical(out$app_category_match_status, rep("matched", 3))
  expect_identical(out$Level_1_Category, c("Utilities and Tools", "Video Gaming", "Utilities and Tools"))
  expect_identical(out$Level_2_Category, c("System Utilities", "Gaming Support", "System Utilities"))
})

test_that("maintainer decisions resolve the two reused keys for every name", {
  dict <- read_app_category_dictionary()
  keys <- c("com.feilun.main", "cn.i4.mobile")
  expected <- c("Other Tools", "System Utilities")
  for (i in seq_along(keys)) {
    aliases <- dict[dict$App_UUID == keys[i], , drop = FALSE]
    expect_equal(nrow(aliases), 3L)
    expect_true(all(aliases$Level_1_Category == "Utilities and Tools"))
    expect_true(all(aliases$Level_2_Category == expected[i]))
    out <- add_app_categories(data.frame(
      package_name = toupper(keys[i]),
      app_name = c(NA_character_, "unknown", aliases$App_Name)
    ), dict)
    expect_true(all(out$app_category_match_status == "matched"))
    expect_true(all(out$Level_2_Category == expected[i]))
  }
})
