test_that("bundled dictionary exposes its approved version and raw identity contract", {
  env <- new.env(parent = emptyenv())
  utils::data("app_category_dictionary", package = "appusageR", envir = env)
  dict <- env$app_category_dictionary
  provenance <- attr(dict, "dictionary_provenance")
  expect_identical(class(dict), "data.frame")
  expect_true(all(vapply(dict, is.character, logical(1))))
  expect_identical(provenance$dictionary_version, "2.1.0")
  expect_identical(dictionary_metadata(read_app_category_dictionary())$dictionary_version,
                   provenance$dictionary_version)
  expect_identical(provenance$parent_mapping_version, "2.0.5")
  expect_identical(provenance$parent_release_review$dictionary_version, "2.0.5")
  expect_identical(provenance$base_release_review$legacy_dictionary_version, "v261019")
  expect_identical(provenance$legacy_parent_mapping_version, "v261019")
  expect_identical(provenance$redistribution_license, "GPL-3")
  expect_identical(nrow(dict), 28088L)
  expect_identical(names(dict), c("App_Name", "App_Name_Repaired", "App_UUID",
                                 "Level_1_Category", "Level_2_Category"))
  expect_identical(sum(is.na(dict$App_Name_Repaired[seq_len(11849L)])), 10994L)
  expect_identical(dict$App_UUID[[11844]], "com.perol.\u5b89    \u5168    \u670d    \u52a1    ")
})

test_that("bundled extension keeps provisional residuals separate from functional claims", {
  env <- new.env(parent = emptyenv())
  utils::data("app_category_dictionary", package = "appusageR", envir = env)
  dict <- env$app_category_dictionary
  provenance <- attr(dict, "dictionary_provenance")
  expect_identical(provenance$approved_high_confidence_identities, 1356L)
  expect_identical(provenance$approved_medium_confidence_identities, 6554L)
  expect_identical(provenance$user_assigned_residual_identities, 6208L)
  expect_identical(provenance$reclassified_rows_this_release, 2101L)
  expect_identical(provenance$reclassified_identities_this_release, 1955L)
  expect_identical(provenance$functional_level_1_count, 14L)
  expect_identical(provenance$functional_level_2_count, 31L)
  residual <- dict$Level_1_Category == "Others"
  expect_identical(sum(residual), 6693L)
  expect_true(all(dict$Level_2_Category[residual] == "Unclassified"))
  app <- dict[which(residual)[[1L]], , drop = FALSE]
  out <- add_app_categories(data.frame(package_name = app$App_UUID,
                                     app_name = app$App_Name), dict)
  expect_identical(out$Level_1_Category, "Others")
  expect_identical(out$Level_2_Category, "Unclassified")
})

test_that("bundled labels implement author overrides and have consistent parents", {
  env <- new.env(parent = emptyenv())
  utils::data("app_category_dictionary", package = "appusageR", envir = env)
  dict <- env$app_category_dictionary
  prepared <- as_app_category_dictionary(dict)
  expect_identical(attr(prepared, "app_category_diagnostics")$n_app_uuid_conflicts, 40L)
  expected_reused <- c("cn.i4.mobile", "com.cangerspkyq.crsq", "com.dualspace.multispace.android", "com.feilun.main", "com.fingersoft.hcr2.cn.noncmcc.honor", "com.freeme.secureguard", "com.funny.syzs", "com.gaqiujun.moment", "com.gf.mkcncn.hwyad.honor", "com.github.tvbox.osc", "com.glkj.lhcx.oppo.nearme.gamecenter", "com.hihonor.recordassistant", "com.hswl.cargo_owner.cargo_owner", "com.htwoplayers.srjjc.honor", "com.jigongbao.jgbapp", "com.kaiyu.guangying", "com.leiting.dragonraider.apia", "com.mapp", "com.mdz.dotask", "com.national.farminfo.check", "com.netease.lglr_1", "com.netease.lrs.honor", "com.oplus.rom", "com.oppo.usagedump", "com.outfit7.mytalkingtom2.honor", "com.plantsvszombies3.mengxing.honor", "com.qileyx.ddz.honor", "com.samsung.android.onetouch", "com.supercell.clashofclans.ewan.m4399", "com.szxinlianyun.yunjx.dagge", "com.tomato.tv", "com.tuyoo.doudizhu.android3d.honor", "com.unitytechnologies.com.unity.template.urpblank", "com.westingware.jzjx.student", "com.xiaomi.joyose", "com.yhhy.whrhx.honor", "com.yjgame.fistfight.huawei", "com.yunkun.yksd", "com.zengame.zjscmj.honor", "com.zhezhi.yuduo")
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
