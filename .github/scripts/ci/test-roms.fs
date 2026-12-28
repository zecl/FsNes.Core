/// CI が取る試験 ROM の一覧。取るスクリプト（fetch-test-roms.fsx）と、置かれているかを見る試験（TestRomPresenceTests.fs）の両方が読む
module TestRoms

type Source =
    | Pinned of rel: string * url: string * sha256: string
    /// 書庫の中の .nes を、フォルダを外して dir に並べる
    | SevenZip of dir: string * url: string * sha256: string
    /// folders の中の .nes だけを dir に並べる
    | Zip of dir: string * url: string * sha256: string * folders: string list

/// https://github.com/christopherpow/nes-test-roms の、固定したコミット
let private nesTestRoms =
    "https://raw.githubusercontent.com/christopherpow/nes-test-roms/95d8f621ae55cee0d09b91519a8989ae0e64753b"

let private from (path: string) (dir: string) (files: (string * string) list) =
    files
    |> List.map (fun (f, sha) -> Pinned($"{dir}/{f}", $"{nesTestRoms}/{path}/{f}", sha))

let private same (dir: string) (files: (string * string) list) = from dir dir files

let private nes (roms: (string * string) list) =
    roms |> List.map (fun (n, sha) -> n + ".nes", sha)

let nestest =
    [ Pinned(
          "nestest.nes",
          $"{nesTestRoms}/other/nestest.nes",
          "f67d55fd6b3cf0bad1cc85f1df0d739c65b53e79cecb7fea8f77ec0eadab0004"
      )
      Pinned(
          "nestest.log",
          $"{nesTestRoms}/other/nestest.log",
          "442c4dd5539c7e88b3fd73c7b732a7eadbd22b47c2cd9e58397ef147f64f6f8f"
      ) ]

let full =
    List.concat
        [ nestest
          same
              "vbl_nmi_timing"
              [ ("1.frame_basics.nes", "719bf4b4ea9022aad4216b159f59846ea57f98c8bddc5069b70286f5b810e998")
                ("2.vbl_timing.nes", "39231f002784b62e5d0ab67735855198b6b62c6c6ef06b0549333cd818879fb2")
                ("3.even_odd_frames.nes", "268d5e305ab73a29ff524906f92db7da1944763ea3de464e14a44c5b4199049e")
                ("4.vbl_clear_timing.nes", "8552a65de49b677cdf7fd419f5ac51f96766786e1e1442f6f9d62c87f4c15c2c")
                ("5.nmi_suppression.nes", "059c8df6a9b41a95e827608f1c0edb496b763e0c2b861f22614f5f228f1e10aa")
                ("6.nmi_disable.nes", "4573dcff3c57351b0e6ce76d86334586ba3d1cd6d4f9ec014887e94912f543cf")
                ("7.nmi_timing.nes", "26a2475828ef9ebd6178129f530a8aaa6f9f1ddd493616f1524d8323d6e56a4c")
                ("readme.txt", "6a43a95b216268539c58f97f8a8ccd8bcd81790dde01ac13964b8f5745e761e8") ]
          same "oam_read" [ ("oam_read.nes", "f298973dabeb61ca35007445f7a615f77e87703c958c870986af83b1aabde926") ]
          same "oam_stress" [ ("oam_stress.nes", "95882d72a7acabe928fd277e3b3e0372f21ef3d41e36d7d8fb17fc017a356f70") ]
          from
              "sprite_hit_tests_2005.10.05"
              "sprite_hit_tests"
              [ ("01.basics.nes", "51819e8e502bd88fe3b7244198a074dbeef2e848f66c587be04b04f1f0d4bb52")
                ("02.alignment.nes", "125bbb3ce1e67370f1f4559c2ad3221e52a3e98880b9789400292b5f3a8b39e6")
                ("03.corners.nes", "9dd57776bc6267fe6183c5521d67cbe3fccc6662ae545eb2c419949bf39644d3")
                ("04.flip.nes", "5f7142bddb51b7577f93fa22f9f668efebbeea00346d7255089e1863acb9d46a")
                ("05.left_clip.nes", "69b329658c17b953f149c2f0de77eb272089df22c815bd2fd3d6f43206791c13")
                ("06.right_edge.nes", "8e6653fcb869e06873e29e5e4423122ea72ba0bf38f3ba9e39f471420db759a4")
                ("07.screen_bottom.nes", "05849956f80267838c5b6556310266b794078a4300841cbb36339fd141905a0b")
                ("08.double_height.nes", "127fd966b6b32d6d88a53c5f59d7e938827783c9ad056091f119be1c4ab21c71")
                ("09.timing_basics.nes", "311698c717e50150edd0b5fd0016c41de686463205c20efb5630d6adb90859fd")
                ("10.timing_order.nes", "0f36bc07bfe51c416e3cc1a5231053572aa6b15aa60e6d2fd0568be49b6dc2e9")
                ("11.edge_timing.nes", "5a7c121f6e76617be88a0a7035c0e402293be5c685c95b97190a8d70835736ab") ]
          same
              "sprite_overflow_tests"
              [ ("1.Basics.nes", "1a6782f63ccb3a3dd1aa6a24272036c9c3aa232c2d1ff0b21e872741a3ee4fe2")
                ("2.Details.nes", "6405a7ff1042fe7a50d9bfe521e43460a3251799425bd3e1863b29b67e7cd587")
                ("3.Timing.nes", "2252ec8fc35932b408f409ef9b6863edf084aa871fc10ad180b0ac4c2468ef8c")
                ("4.Obscure.nes", "aebf2199344321465ae0d8dcd81f6c528c7f661f31f1814711365b4e573a8263")
                ("5.Emulator.nes", "cf994454219696de82794f0b84f2bd63458444d12a1171c85bba8697ab94acb4") ]
          same
              "mmc3_test"
              [ ("1-clocking.nes", "57c77c66edde8c45e17bda02691dd3c7fd0b270c1ec024dff4e11a7778dfaa37")
                ("2-details.nes", "89e1f16514aafeee90b5ab849dd73dbf1456dbd363ec2e3b798461125a33068a")
                ("3-A12_clocking.nes", "dc6779b3d64e27b8d3b2b6dee7a1b528b9b6401ac0e6a9a1d5ab928dcd8ad6bb")
                ("4-scanline_timing.nes", "0474550dbf811bf1acda2178bf355edd5c100088479a09d881f84994c1690b82")
                ("5-MMC3.nes", "f714089b5d056a50d63854a8d13359914d20d6144d8b25e48f880116ae73d8fd")
                ("6-MMC6.nes", "e6bdbadf46cc4bf7b26e496ecab44e60a8b1279c1b9cf16df090c9832adf6943") ]
          from
              "mmc3_test_2/rom_singles"
              "mmc3_test_2"
              [ ("1-clocking.nes", "b06d8a97f0ca672be92c841d6af7d1e650696e86e9cc0cf6eeb90d67a6ab499b")
                ("2-details.nes", "e7af16c764b119e60effb7b1cfeec3dd8e2e657041283693cdbbeedb4081f1e3")
                ("3-A12_clocking.nes", "b375f15b9f9d372c8084b9c50928be9e41a3ac48be831ce82d203c18891433ad")
                ("4-scanline_timing.nes", "14a220b9d1272acc7a820ab38e9762a7cdf2d54c65e753be87f23dfcaf1bb845")
                ("5-MMC3.nes", "e0824123d60b83868dac1189b28250f8e10376a01be468a5a74aa59937cb32ca")
                ("6-MMC3_alt.nes", "56698b6918453d161a8d4e51f66e363d6966b054939c8176c53c401a6b55269b") ]
          from
              "apu_test/rom_singles"
              "apu_test"
              [ ("1-len_ctr.nes", "aacf86c1d773badd11392e54506a43a06a3dd0b67a4c255909d1daf770a4a1e2")
                ("2-len_table.nes", "c002ff1483b4dfb36a6eb004d49739cd58a2dff16e0bac167d5a7c12235caeeb")
                ("3-irq_flag.nes", "dd888551665937391a2d691b1f96d1858316dbfce4951306146e9e396367f079")
                ("4-jitter.nes", "bff573d72d0f134fe307f0bb8b968b8d2ffdb85e8aadad9c152839068d6db32a")
                ("5-len_timing.nes", "4d88f8cc0b21303dc151af4d0f4169d79284634a73082d7ea1ae5cfafedd1e46")
                ("6-irq_flag_timing.nes", "fc1daff82dd1a49c7c1242392ffbf1c6f44fb70156868582117f2a844cc4dffd")
                ("7-dmc_basics.nes", "547324867ee0ba2aa11401001d8d1288530aa4e0ecaaac1667ce79980a388ec1")
                ("8-dmc_rates.nes", "5d9a79a505b37fa277cacc95a362f7e2a56e59ace7a698213d78432cc06a8867") ]
          from
              "blargg_apu_2005.07.30"
              "blargg_apu_2005"
              [ ("01.len_ctr.nes", "e1e3a29ab5369ab84a6f5f2f426c64bde86b9a1d26a906739d43fbf624bb8829")
                ("02.len_table.nes", "63cc6a57fae3da5e30df9520d02b723c5b93789e8a6eef6793f876345b245b51")
                ("03.irq_flag.nes", "6f71c7e3de4b6c00da92c20a86c1c2095196a55dc201ee3286004ecf33a08c2f")
                ("04.clock_jitter.nes", "46fa69b26fe8c24dc1d0b5908f90ab0141972eeb607bd563d28f53d6f4543fe6")
                ("05.len_timing_mode0.nes", "606802d6849ccfcf74e907a8512c03a50d443752d1f616e62a242a1fa7eca0ff")
                ("06.len_timing_mode1.nes", "0f34e26d56ad235d8d6d63565ed4728fbd0b9b8590a4fd4048eaf64283b429d4")
                ("07.irq_flag_timing.nes", "851c9698941d51da34b4bfbc9644aa08ee41b39c6c814cc9b8412c204ea68085")
                ("08.irq_timing.nes", "0a20a2b9ca9a8e78d65b500b161294c889399f0ff048edd104b07b15255946ca")
                ("09.reset_timing.nes", "bb04f8328a51abb2d17e6e5362b8375f3cbfbf0641733d068b22f23e7dc588e6")
                ("10.len_halt_timing.nes", "cbdaa9a5cf9c19ba2360d3349a47922eec25a3e610374d963c422f2b67c57ac9")
                ("11.len_reload_timing.nes", "40e633285a4a8710780bfd80d346dee62406f4be161eb75615f469cd9e84e132") ]
          same
              "apu_reset"
              [ ("4015_cleared.nes", "ef83bc2831f0ddb9e563ac5cbcfa21b129f092911ef42adabae7d47b3e990d95")
                ("4017_timing.nes", "0e6072c6dcee98fb73dc7f3af2e48face78be300e8510515ed48dc75d15c1f13")
                ("4017_written.nes", "022bd3b45a733179d9a0a9bf0311d09ca81419d7e7434e6f559e42650b39616b")
                ("irq_flag_cleared.nes", "e2435b213bf21065b7c9c645359500c1c860a7395d12d051232ab14dad1b0bb5")
                ("len_ctrs_enabled.nes", "e05546cbfaa1414d9193b0212084b324ea6b13130af5f171a34c9e574f5ac373")
                ("works_immediately.nes", "c750113762ee375319b1bfbf65c457875dbb194649d7e7b3594fba38eb8eefa1") ]
          from
              "dmc_dma_during_read4"
              "dmc_dma"
              [ ("dma_4016_read.nes", "c6af72e11c197b449129921a9992db2351d9121bb593b3d0ab71895b646b0ebe")
                ("dma_2007_read.nes", "a2e0fa3f6f155cbe0b8c9517b2f6a57f1fd68f13711c11d6d2fe5676c522d7b2")
                ("dma_2007_write.nes", "54c75d491c685fb4cfff281bcf3e199a41e95f6c523e2b0607d67ba039f19f84")
                ("double_2007_read.nes", "779e6e7db863a7405a3dda8723b8517a23d271e78ce4802970fb0a7d3039ce6b")
                ("read_write_2007.nes", "bc5281ca3f12a6d0ac9fe1a5e727ecc3cac5fc6a47f45ac130d644f0dbd522cf") ]
          same
              "read_joy3"
              [ ("count_errors.nes", "3cfa68394b8202d5fb84b8b0bea9994de70ed7b12ce2f70117edb1e4332cf2ea")
                ("count_errors_fast.nes", "6f2899711449e126e0804898c28bc97f993d7802cece30c12e60ee12bd3b0d6e")
                ("test_buttons.nes", "15f53317fd2adf8454256fdafb4ea6c5fb27940166adcdadd17e9e6fb94fdfac")
                ("thorough_test.nes", "e59de3d542043acd1dbca1e499ea9987b581f8be168ba88603e6e90826f87cf9") ]
          same
              "apu_mixer"
              [ ("square.nes", "b16e333a2d3698201fc45c21375507a80981928562d3b10f865e23da3922696a")
                ("triangle.nes", "3756d4be75126ab51b40e013e60a125e0f6f198307dcfb9612cd4477f6762279")
                ("noise.nes", "47b637cc911dc4416f55891c67976780e0985b6729b339a3f1db277ef6bd4910")
                ("dmc.nes", "036e7a3222f56e7a823b693bae0243e6c8c7ae032defbbd15c8631da468d6ea7") ]
          same
              "sprdma_and_dmc_dma"
              [ ("sprdma_and_dmc_dma.nes", "db3199bc1b0bdc07a316b3ab999d8fd8bb361456d2154e364c132cb06a26a10f")
                ("sprdma_and_dmc_dma_512.nes", "3789f5134b0561b4344e3f4ce08b4d2a416f67435e083917a80d87fdb9d3583c") ]
          from
              "instr_test-v5"
              "instr_test_v5"
              [ ("official_only.nes", "589b8835deb5cbc69618dac193a3dbd675540f7f2794e2d2a92e97beb8abc3cb")
                ("all_instrs.nes", "353870c157242e3d428ef7387109deaee0d2e158bdb432ab9aae4e657072c785") ]
          from
              "instr_test-v3"
              "instr_test_v3"
              [ ("official_only.nes", "5f331a713ff60c496e9d0173332dd37365080c62158ffc71ba2d9f8bbdc62c99")
                ("all_instrs.nes", "0c276c84b578ac43b7bce7f611c29a4d77e8d06b2336b362ae4024a67fefbe02") ]
          from
              "instr_test-v3/rom_singles"
              "instr_test_v3/rom_singles"
              (nes
                  [ ("01-implied", "3093a51eb7f5c7c6af138ab74486e79df2488e6a0814e67e415ae67e1975a367")
                    ("02-immediate", "5ce057d05b17f7a1548cbb13c80a22a9e9ed46e715f228110fb3c169f98210c8")
                    ("03-zero_page", "cf6b1f841b593a58e80d607dee25d2826cb2a26e39ff4eb082f21cde7946f96e")
                    ("04-zp_xy", "248fc480302c9d97aaff693e50fc6658eb3dfc38e17374b91a6b47fcd84d784a")
                    ("05-absolute", "eb396171be156bdb82caa1f447d883fac95f6e037d25b28c6c1970469caf981b")
                    ("06-abs_xy", "9267bde58135ac34b959b0b299f4ac7a65a66813edce2266d9d5532b162afa3f")
                    ("07-ind_x", "9640c36982ad8021a69725926adb410370ac630738d2cfce37f9c143d6ee4c19")
                    ("08-ind_y", "2154f645e4d58defef3e7023b7456a8d367b381f192a32fcc6a1d7e36c39546e")
                    ("09-branches", "1ac05f2864cb72824269e3352d2591ad9cadab8d294bbc883a5ba1c29bd6c1d0")
                    ("10-stack", "16c523a892125d3e496c976c1b5ce239b01a630316c57d47999f11d6dd831883")
                    ("11-jmp_jsr", "903e341e4e460f8e4633e6bd1d169a865d34008d533fa2561319d88f24d38171")
                    ("12-rts", "e6e08c5169adf685188ddef5f36a5b433c628ab2e818a329f9537e3de3fffb69")
                    ("13-rti", "5a834bae00aede3ee9e066338207ca4cbf5d91131fe069f1bf498b8be757dd0e")
                    ("14-brk", "f803978b90094bda7e7e7194ae7dcb814167733c0baa1e35a6985ee23f650c66")
                    ("15-special", "7b2f490c2fadf0e2ff6e1582c857e6a75e7c90405fce2b7131d74f9ab73de45d") ])
          same
              "nes_instr_test/rom_singles"
              (nes
                  [ ("01-implied", "7b2c08954fc82a0cd1796b02ec79afed598d951356921a3a09b47906781ce5f2")
                    ("02-immediate", "514f9114a1fe95c2baa086a84a962ae83947997517003da849e336838e841399")
                    ("03-zero_page", "1454d1b3b6ba0d3781b9136ba70173590388216790dcbe6f234f6b5507ebfbaf")
                    ("04-zp_xy", "e36cba0e33f8b659b7e07911b1e411c5ca8070e7149560ae64e6614e3d5d004a")
                    ("05-absolute", "d72284f5e2a0b495f50a6207b424bd59b5a1d7bc651ac48a04c761e85442dfb0")
                    ("06-abs_xy", "f02d67978b30a693e9d6ebd8a31b9f5dbdf92c180366458e18197024a1e9c108")
                    ("07-ind_x", "1b1d89c04ccd7fa938315c6e98dc35d7b943514ed97f501ea6aa1b8091d99597")
                    ("08-ind_y", "6e458dbb0f78dd5adcdef20a92a911e58804554478994432fc83e70616296a61")
                    ("09-branches", "6d675caa8f29a9c695f616b82b6c7cb968fc7e2ca6282035e7255fe42085c8ff")
                    ("10-stack", "799160a3c982702638b41f5a115bc4286a036ac3f233184dd302aefe1afea6b5")
                    ("11-special", "1abc8c2164ff09fbaf11e3e302f5783ddef6dea037ba65694fdfd8c5fc8a9966") ])
          same
              "blargg_nes_cpu_test5"
              [ ("cpu.nes", "782b97d45ade98f642893341277bf161d6ff0f973fd0de0de3753d844e931940")
                ("official.nes", "5b412b3940abe3f9ed562b86b93cf660688bee95eba927c4dacd53c9da89fe9a") ]
          same
              "cpu_interrupts_v2/rom_singles"
              [ ("1-cli_latency.nes", "e402d36118f77dcbbe8ddca90c15fc76a46bcb30b25cb028c383e4a621de5fc0")
                ("2-nmi_and_brk.nes", "6e6bf6205930afcfebdc213c583df53986a688a8b36f8856b805ef4c1853e6eb")
                ("3-nmi_and_irq.nes", "3008a9524d174a8aca562ff0361eba81da53e38cf1ebb5125322fe151f14d945")
                ("4-irq_and_dma.nes", "6d7b4c1947ada64679af56cf0c227286b2408afe1747dfaa4dc7363d57ff87f6")
                ("5-branch_delays_irq.nes", "f9e10b4a24d8f3cd3e51fb7457c72858aab96a6467fdbbd806d0661c2d32fdc7") ]
          same
              "cpu_interrupts_v2"
              [ ("cpu_interrupts.nes", "ccbac4e824eb96ecfe8b82d331a083be186eb6776aa57e25c52251eaf7df9c4f") ]
          same
              "cpu_dummy_reads"
              [ ("cpu_dummy_reads.nes", "db4f91b80c5fbc123e7dcb420fb7fea9b8a18613edf4de7f3d1e3ed95e3117c9") ]
          same
              "cpu_dummy_writes"
              [ ("cpu_dummy_writes_oam.nes", "7c1d71a38b2e873d0874add8b823ff39b99151bb29f50096d8021787020c566c")
                ("cpu_dummy_writes_ppumem.nes", "f59ac329f4872277ccbeff9dd595b901d861af8d53e8a43dcca93bb86752a6b3") ]
          same
              "cpu_reset"
              [ ("ram_after_reset.nes", "f1802a5618aaaa0c4d592caa45b0b13c54082af93fc311bda0c27bceacbc7c7f")
                ("registers.nes", "a30f33fb6c9f56012fba38dc85ddc3dccc06bfc0b25fef7711b63f8207279715") ]
          same
              "cpu_exec_space"
              [ ("test_cpu_exec_space_apu.nes", "9036b3d64b7f4e0ac7d44ed85eafb4b2f93ffd2ca2ddecc19f1e0d2bec3574fe")
                ("test_cpu_exec_space_ppuio.nes", "9f7f24d420033e032f5da0e1eb721cce1d843e032b31973acddb0255ef479251") ]
          same
              "ppu_open_bus"
              [ ("ppu_open_bus.nes", "d4208a3ff6340532dd0fced7f9d408d5b6585853a0ddc9c1f64ee1722ef08e67") ]
          same
              "cpu_timing_test6"
              [ ("cpu_timing_test.nes", "6ab4fe8af23b12ca0dfccfc030de3d4069bf2498e3ef20ddcf1ca75555065b85") ]
          same
              "branch_timing_tests"
              [ ("1.Branch_Basics.nes", "7b69e3044eaeb86317147a900d1f4a467b666f59d375ec1ba6658233f23786cd")
                ("2.Backward_Branch.nes", "f7966e9b86b04b4adb987439a442e926e9cfe6bb71436dd5dd56f41f9eb029a4")
                ("3.Forward_Branch.nes", "d0fbc6b1899bc948172c45f37a981eb0dade212d7e807cc56efedae93d6f9c9b") ]
          // demo_pal は PAL 用なので取らない
          same "nmi_sync" [ ("demo_ntsc.nes", "6f630cf1b37fea5c34d62800855a5384e8bacd578aba3131752f1fb777b4638a") ]
          // 実機の録音は取らない。値だけを試験に書いている
          same "volume_tests" [ ("volumes.nes", "36c4628d400212adb61bc08f2f7b32c522e4c2d3ae949d35304ea4b12fed0df8") ]
          same
              "dmc_tests"
              [ ("status.nes", "ef18582e0625dfe522bdf2f8b0b16cd221c630940fbc97c52c8cf23832ce92bd")
                ("status_irq.nes", "81013c38721e966f037969aae7c66a5f904fc706f96437910b93f7262cb77a70")
                ("buffer_retained.nes", "32aaccfa2fda811d1127feeaf4dcf36cf1803cca866800c71815dfb86254daae")
                ("latency.nes", "346c182ce408280a4fb14513f18ae519b135136a250ed3738abc295a6a1b2208") ]
          same
              "dpcmletterbox"
              [ ("dpcmletterbox.nes", "dbf91829a13baa8ab672fb6846be7c5ca8f5e2826ef939c189e261ed9ba43729") ]
          same "scanline" [ ("scanline.nes", "cde711acf138fa8287c7173f2d4862ae17f898d76ca282b12511dbeec1c264ff") ]
          same "scrolltest" [ ("scroll.nes", "04ebe8b768ffc31fc1fa18a21f2e1884d0d3df2588f5efee53e881a339874db7") ]
          same "exram" [ ("mmc5exram.nes", "8297cfb986a8393ffbd47549b120d16fac53c1bf96da4f26ceb9ff30ecca50d2") ]
          same "mmc5test_v2" [ ("mmc5test.nes", "f18f60a27cae9c00b51782caa3b77cf96a11e1c45e4323a9815474728e5b2980") ]
          same "MMC1_A12" [ ("mmc1_a12.nes", "42f622a8f3c5d352cdffdad7e2fdbc982c9ef97cf83e98ac71230df86cc85fc1") ]
          same "m22chrbankingtest" [ ("0-127.nes", "4d380f263bc5c7571e8607811e3947c3939d5f58fc80aee6bc1bc49bf29ce05c") ]
          same
              "nrom368"
              [ ("test1.nes", "f81f312e248dd174e2172e29c7d4cc1300f7536eb40af5a82f25dc8b09c94327")
                ("fail368.nes", "add79b68cad5aa849afbe7b34ce33ef160ae43e1b29287d0d5be1fdf524b24ce") ]
          same
              "full_palette"
              [ ("full_palette.nes", "7924ba0a808fb1b7029fab5b3fcfe08c8a318a9bdae2948258ffdcbb8d99b657")
                ("full_palette_smooth.nes", "cf3dccb3e149d6edfd53d1d020bce988973c732f51e5cfbedac1c69fedec495f")
                ("flowing_palette.nes", "bcac93cba22243da0625e82126c4c12bf529b20b57dcc626d8cb0776df5156f0") ]
          same "tvpassfail" [ ("tv.nes", "ef6f28af4f9f893f696be477540373d912cc1b873146ba90273d099988d8e0cc") ]
          same
              "ppu_read_buffer"
              [ ("test_ppu_read_buffer.nes", "230a52fc557c098eba163801d1b6bbf9f57fe8c5ff79a3f968c804dedb1290ba") ]
          same
              "mmc3_irq_tests"
              [ ("1.Clocking.nes", "699d0644bd2b6ff4c9ba598c9609f4a3da536594b6363585b2caf82cf337ac88")
                ("2.Details.nes", "0af95238b69806c072c28aed0fa8ad812157dfee928a6c9cea8d5420268baade")
                ("3.A12_clocking.nes", "3b936e1079f12bdc5e55aa82def017ddc76fd79e3879ff0478d41ca718302e7c")
                ("4.Scanline_timing.nes", "3369e8f73a96ec97918c6c9440804a369a19256c57df91e62881555f21528894")
                ("5.MMC3_rev_A.nes", "6b662c2d08ee4094d89b6d1ddde330e47f81929fb642dc217b6e4c33f8926944")
                ("6.MMC3_rev_B.nes", "d8a2af42cdafe8046b36109e6f6ff71ca0d7f5d62c7d5953e0aa1d1828a86088") ]
          from
              "blargg_ppu_tests_2005.09.15b"
              "blargg_ppu_tests_2005"
              [ ("palette_ram.nes", "11c1de16c67795b247169819a34b9d4dd46165478d6de19d7cd6e7311e906a80")
                ("power_up_palette.nes", "4a02958db36d1e1affb6e6b80d556e4a6840847cc42027d2c875fbe917db9f49")
                ("sprite_ram.nes", "81275795ea64dfe22f05e35ef3316e6cf84eba40fc9538fc637a08bf263a3110")
                ("vbl_clear_time.nes", "1a1d3ae8062ce0d4f1f3eafa35bf3c3e5df94fe198e7630a09678a60b03b73a0")
                ("vram_access.nes", "a0cde2a3c98d9f62afcba62d4e8f4f4228574ff96ce96fbfdc777e1393c16ee6") ]
          same
              "ppu_vbl_nmi/rom_singles"
              (nes
                  [ ("01-vbl_basics", "06aea5af4edab4e3141c939cd5ac9936f8758203b25dcaf84ae1a09db49e024a")
                    ("02-vbl_set_time", "dd98856130078844e3aa4bd95a9be8ab501ea84c089f1d8ad49a1b20af4b3a80")
                    ("03-vbl_clear_time", "787fdaa4dd6c5b6df5f4308fb6d55b57e2c2f69bd5ecdf8ad5c69735db4fcc72")
                    ("04-nmi_control", "84722c75b896c47c8642f83220230fe14f0a31e55e26ecb83c400e6a26d91b32")
                    ("05-nmi_timing", "72e515d689d7404ae5779b8c9c4c7b3563a755a94bd44864516f1b03df044482")
                    ("06-suppression", "811dd5997bbf48c2e5687ab06845f17ea76b2be472786596c334137582cc72aa")
                    ("07-nmi_on_timing", "1ed154363660b5775b112ae63ce9bb4e400ebde2afef4d0ac12fc433efda3702")
                    ("08-nmi_off_timing", "1d2a4093091c8e58a7f99d6a3531bbc6346b52cfc59bcb17ca04c1f2376cf2fc")
                    ("09-even_odd_frames", "1ac04283021ddd9294cc74ee709c55e20a350dc4815c15a8a93b3654837e858d")
                    ("10-even_odd_timing", "7217d2d172ce11ad45c4da40c2f22201cf0eb758bc2cd8dd39d2cf0a7d4ca83e") ])
          same
              "instr_timing/rom_singles"
              [ ("1-instr_timing.nes", "e260068839fe3d0402376e97e4ee15f5790ee77c701fd0700bba057527910222")
                ("2-branch_timing.nes", "0afaa393f375844ab98834c1ecba7fa6d8c44880c8b6e738936d0f04a84c8538") ]
          same
              "instr_timing"
              [ ("instr_timing.nes", "3d1bca14266f1e25b75a34ddd29c9df1ce9c6d990c8663a218f72e7861660fb0") ]
          same "instr_misc" [ ("instr_misc.nes", "b6762e20a285216304dfd2b5e1f192459354b23a5e48b2f5f9fb7cb0dac51243") ]
          [ // MIT License
            Pinned(
                "accuracycoin/AccuracyCoin.nes",
                "https://raw.githubusercontent.com/100thCoin/AccuracyCoin/49387b0f0658c1aa338b506f6b7f7714ca1e0548/AccuracyCoin.nes",
                "9f621216162b5fb3c399376f22fed1cc08975ca781782dd6637cbe944f0fac59"
            )
            // README に、自由に再配布・改変してよいとある。拡張音源と APU の大きさの比
            Pinned(
                "nes_audio_tests/db_vrc6a.nes",
                "https://raw.githubusercontent.com/bbbradsmith/nes-audio-tests/99ef107f3f3ffe19f72937507ca0820a4f5c34cd/build/db_vrc6a.nes",
                "b3df3f9b8bf5c76a33dde96d57158e09ee96452235cccf62f1c3b4ed6fc95952"
            )
            Pinned(
                "nes_audio_tests/db_vrc6b.nes",
                "https://raw.githubusercontent.com/bbbradsmith/nes-audio-tests/99ef107f3f3ffe19f72937507ca0820a4f5c34cd/build/db_vrc6b.nes",
                "dc65c718e8b065c5e3bfda5dcf2ea2c912f0731d5ca60793e673582e6e8dfe6e"
            )
            Pinned(
                "nes_audio_tests/db_vrc7.nes",
                "https://raw.githubusercontent.com/bbbradsmith/nes-audio-tests/99ef107f3f3ffe19f72937507ca0820a4f5c34cd/build/db_vrc7.nes",
                "2a696df7df29c2a35586e8af7c8746bb03f8ac624b11f43396de900818ea544d"
            )
            Pinned(
                "nes_audio_tests/db_n163.nes",
                "https://raw.githubusercontent.com/bbbradsmith/nes-audio-tests/99ef107f3f3ffe19f72937507ca0820a4f5c34cd/build/db_n163.nes",
                "45ba1ee1bc1038e9329514e85e564e012b10a12c8704a33c416a63d95e988efd"
            )
            Pinned(
                "nes_audio_tests/db_5b.nes",
                "https://raw.githubusercontent.com/bbbradsmith/nes-audio-tests/99ef107f3f3ffe19f72937507ca0820a4f5c34cd/build/db_5b.nes",
                "3469cecd0340c375583de68c6835376f363af9a5c8cbd3c9dc3122cc15d4c38f"
            )
            Pinned(
                "nes_audio_tests/db_mmc5.nes",
                "https://raw.githubusercontent.com/bbbradsmith/nes-audio-tests/99ef107f3f3ffe19f72937507ca0820a4f5c34cd/build/db_mmc5.nes",
                "ba89a5e50fb870dbda8bedc558b717ed33aa334796a3d7c6623820eb7960fa84"
            )
            // 作者は Aaron Bottegal（3GenGames）
            Pinned(
                "PaddleTest3/PaddleTest.nes",
                $"{nesTestRoms}/PaddleTest3/PaddleTest.nes",
                "3b4ab0f028e6e977a2e8856aa273e2d3452b8bb761ab7aad5a3f95d30fef6a02"
            )
            // 作者は blargg。配布元は個人のサイトでコミットが無いので、sha256 だけで固定する
            Pinned(
                "full_nes_palette/full_nes_palette.nes",
                "https://www.slack.net/~ant/nes-hacks/full_nes_palette.nes",
                "715494583c17c3884923e47032374da12f0a8aac3b5e68dc59a29fd02f005033"
            )
            // zlib License。マッパーごとの 40 本
            SevenZip(
                "holy_mapperel",
                "https://github.com/pinobatch/holy-mapperel/releases/download/v0.02/holy-mapperel-bin-0.02.7z",
                "70f85671e21f293599baebb662faeb06a4c04e9c9ceb283d96d4197f09e4ce7a"
            )
            Zip(
                "little_things",
                "https://github.com/pinobatch/little-things-nes/releases/download/v20.10/little-things-nes-20.10.zip",
                "5742a8f220ef0bafd2cd9ed436c4a5faa9f17bb25b08a6fc26001a3cd31679be",
                [ "bntest"; "fme7acktest"; "fme7ramtest"; "test28"; "test78" ]
            ) ] ]
