(define-module (r0man guix packages rust-crates)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix download)
  #:use-module (guix git-download)
  #:use-module (guix build-system cargo)
  #:use-module ((r0man guix packages rust-sources) #:prefix package:)
  #:export (lookup-cargo-inputs))

;;;
;;; This file is managed by 'guix import'.  Do NOT add definitions manually.
;;;
;;; Rust libraries fetched from crates.io and non-workspace development
;;; snapshots.  Snippets are shared with (gnu packages rust-crates) in Guix.
;;;

(define qqqq-separator 'begin-of-crates)

(define rust-ab-glyph-0.2.32
  (crate-source "ab_glyph" "0.2.32"
                "1hkc7y8yjd261d5cm9771dawnwc26rgdlniv3jysb3n3f9s4bh01"))

(define rust-ab-glyph-rasterizer-0.1.10
  (crate-source "ab_glyph_rasterizer" "0.1.10"
                "065n6bj7kqk6f12336lm87fqmvf4lxg7rkg2j56nix228jmgnvrn"))

(define rust-accesskit-0.25.2
  (crate-source "accesskit" "0.25.2"
                "1gjin3fwx41nyp84x5y88lwzvwnr92yx5llyqxl5bzf550fkv22f"))

(define rust-accesskit-android-0.9.1
  (crate-source "accesskit_android" "0.9.1"
                "1ma51ba8mnilmv1rdf98nnpff7yh7f53hgzfrv1x0813l8hj97q3"))

(define rust-accesskit-consumer-0.39.2
  (crate-source "accesskit_consumer" "0.39.2"
                "1lrg797dvpqyvhpq7zfa6ak70cahh7v1vvk448dij5b0cckqznpk"))

(define rust-addr2line-0.25.1
  (crate-source "addr2line" "0.25.1"
                "0jwb96gv17vdr29hbzi0ha5q6jkpgjyn7rjlg5nis65k41rk0p8v"))

(define rust-adler2-2.0.1
  (crate-source "adler2" "2.0.1"
                "1ymy18s9hs7ya1pjc9864l30wk8p2qfqdi7mhhcc5nfakxbij09j"))

(define rust-ahash-0.8.12
  (crate-source "ahash" "0.8.12"
                "0xbsp9rlm5ki017c0w6ay8kjwinwm8knjncci95mii30rmwz25as"))

(define rust-aho-corasick-1.1.5
  (crate-source "aho-corasick" "1.1.5"
                "1fhjkp2nbs7gg4y1b68hpc8028rpax8aiscfh9b60q78m4pn90n9"))

(define rust-alloc-no-stdlib-2.0.4
  (crate-source "alloc-no-stdlib" "2.0.4"
                "1cy6r2sfv5y5cigv86vms7n5nlwhx1rbyxwcraqnmm1rxiib2yyc"))

(define rust-alloc-stdlib-0.2.4
  (crate-source "alloc-stdlib" "0.2.4"
                "159iyap790nflvdhl1gbkxp9l5w4x7qp5ybg01wx490jx4cs0xhf"))

(define rust-allocator-api2-0.2.21
  (crate-source "allocator-api2" "0.2.21"
                "08zrzs022xwndihvzdn78yqarv2b9696y67i6h78nla3ww87jgb8"))

(define rust-alsa-0.11.0
  (crate-source "alsa" "0.11.0"
                "0pdx9k0766lfwnflia3vaxl89rfjc4v3riym5jl71mnwkq24fac1"))

(define rust-alsa-sys-0.4.0
  (crate-source "alsa-sys" "0.4.0"
                "010yyg1wp3dijm6574s3m0r23azab1scxv7b0zvd6p96b846jxdd"))

(define rust-android-activity-0.6.1
  (crate-source "android-activity" "0.6.1"
                "1k8v4mw8kijvmjmqwr05cjvk2arklx2968bjjpa5szc5aaq1nahg"))

(define rust-android-properties-0.2.2
  (crate-source "android-properties" "0.2.2"
                "016slvg269c0y120p9qd8vdfqa2jbw4j0g18gfw6p3ain44v4zpw"))

(define rust-android-system-properties-0.1.6
  (crate-source "android_system_properties" "0.1.6"
                "1g3z4ga15a9022vbgi31qqyb7pgk23saq7xfarn6yslpr54ic8mf"))

(define rust-anstream-1.0.0
  (crate-source "anstream" "1.0.0"
                "13d2bj0xfg012s4rmq44zc8zgy1q8k9yp7yhvfnarscnmwpj2jl2"))

(define rust-anstyle-1.0.14
  (crate-source "anstyle" "1.0.14"
                "0030szmgj51fxkic1hpakxxgappxzwm6m154a3gfml83lq63l2wl"))

(define rust-anstyle-parse-1.0.0
  (crate-source "anstyle-parse" "1.0.0"
                "03hkv2690s0crssbnmfkr76kw1k7ah2i6s5amdy9yca2n8w7zkjj"))

(define rust-anstyle-query-1.1.5
  (crate-source "anstyle-query" "1.1.5"
                "1p6shfpnbghs6jsa0vnqd8bb8gd7pjd0jr7w0j8jikakzmr8zi20"))

(define rust-anstyle-wincon-3.0.11
  (crate-source "anstyle-wincon" "3.0.11"
                "0zblannm70sk3xny337mz7c6d8q8i24vhbqi42ld8v7q1wjnl7i9"))

(define rust-anyhow-1.0.104
  (crate-source "anyhow" "1.0.104"
                "0w34jjcm02p5g9kvsjr1dvpw0zs2fi7igi6nr414fkm5gz85w2ik"))

(define rust-anymap3-1.1.0
  (crate-source "anymap3" "1.1.0"
                "1ya900mqwway69i1m32zc9sr0hgj3pb0ykdyrj4maryjv33gnpgv"))

(define rust-apple-cf-0.11.0
  (crate-source "apple-cf" "0.11.0"
                "0vl7c3wqqlk0l0bfw7ixnr6y287xrdamxaahb2gxkfzmg3ryij5c"))

(define rust-apple-metal-0.10.0
  (crate-source "apple-metal" "0.10.0"
                "1z24nmaj2hv6j4q54mg3ahad9halpp3ay0b2xwnnmjl3yxnkz8h0"))

(define rust-approx-0.5.1
  (crate-source "approx" "0.5.1"
                "1ilpv3dgd58rasslss0labarq7jawxmivk17wsh8wmkdm3q15cfa"))

(define rust-ar-archive-writer-0.5.5
  (crate-source "ar_archive_writer" "0.5.5"
                "1v65ddqp4vywcrzha5l32lyyqhyalh6cz76is6wgqdpzgwc5wgjj"))

(define rust-arboard-3.6.1
  (crate-source "arboard" "3.6.1"
                "1byx6q5iipxkb0pyjp80k7c4akp4n5m7nsmqdbz4n7s9ak0a2j03"))

(define rust-arrayref-0.3.9
  (crate-source "arrayref" "0.3.9"
                "1jzyp0nvp10dmahaq9a2rnxqdd5wxgbvp8xaibps3zai8c9fi8kn"))

(define rust-arrayvec-0.7.8
  (crate-source "arrayvec" "0.7.8"
                "0mmd8lrijbvg1qp4c5zis5dq41a3mjv2rb6bxkyj9kwaw2k6gyyk"))

(define rust-as-raw-xcb-connection-1.0.1
  (crate-source "as-raw-xcb-connection" "1.0.1"
                "0sqgpz2ymv5yx76r5j2npjq2x5qvvqnw0vrs35cyv30p3pfp2m8p"))

(define rust-ash-0.38.0+1.3.281
  (crate-source "ash" "0.38.0+1.3.281"
                "0vx4yf689v1rc680jvy8bnysx5sgd8f33wnp2vqaizh0v0v4kd0b"))

(define rust-async-broadcast-0.7.2
  (crate-source "async-broadcast" "0.7.2"
                "0ckmqcwyqwbl2cijk1y4r0vy60i89gqc86ijrxzz5f2m4yjqfnj3"))

(define rust-async-channel-2.5.0
  (crate-source "async-channel" "2.5.0"
                "1ljq24ig8lgs2555myrrjighycpx2mbjgrm3q7lpa6rdsmnxjklj"))

(define rust-async-executor-1.14.1
  (crate-source "async-executor" "1.14.1"
                "0dsg3ijjbrky4qas8g7nyjpryg1646jsfpmwjxi14df74q8s69pl"))

(define rust-async-io-2.6.0
  (crate-source "async-io" "2.6.0"
                "1z16s18bm4jxlmp6rif38mvn55442yd3wjvdfhvx4hkgxf7qlss5"))

(define rust-async-lock-3.5.0
  (crate-source "async-lock" "3.5.0"
                "0vwz6v1hnvaq1lx6dgwnsbv9mby3b515m1h8amfx4yh01l5p0xh8"))

(define rust-async-process-2.5.0
  (crate-source "async-process" "2.5.0"
                "0xfswxmng6835hjlfhv7k0jrfp7czqxpfj6y2s5dsp05q0g94l7w"))

(define rust-async-recursion-1.2.0
  (crate-source "async-recursion" "1.2.0"
                "0lg4v61ax9wnfb5b5m11895qddcmq5a6h57cihf6n9mdp89br2jg"))

(define rust-async-signal-0.2.14
  (crate-source "async-signal" "0.2.14"
                "11dlpb15la279r5cazppy18gbk2xzzl60ahzl19m1kr0l2psmdaj"))

(define rust-async-task-4.7.1
  (crate-source "async-task" "4.7.1"
                "1pp3avr4ri2nbh7s6y9ws0397nkx1zymmcr14sq761ljarh3axcb"))

(define rust-async-trait-0.1.92
  (crate-source "async-trait" "0.1.92"
                "0rqn5iga1hlv2lm8xzav1zhar46jb4dvx89i6kfv93kb53maxxl2"))

(define rust-atomic-0.6.1
  (crate-source "atomic" "0.6.1"
                "0h43ljcgbl6vk62hs6yk7zg7qn3myzvpw8k7isb9nzhkbdvvz758"))

(define rust-atomic-waker-1.1.2
  (crate-source "atomic-waker" "1.1.2"
                "1h5av1lw56m0jf0fd3bchxq8a30xv0b4wv8s4zkp4s0i7mfvs18m"))

(define rust-atspi-0.29.0
  (crate-source "atspi" "0.29.0"
                "0ggvxv82n18kg497kfwrlzyfxw66c14fdrsakbc9q772gcjqcy67"))

(define rust-atspi-common-0.13.0
  (crate-source "atspi-common" "0.13.0"
                "0ggn55dgk2wz18spjx00gfkyfg747z8rlhhn6009h33lamqn3i90"))

(define rust-atspi-proxies-0.13.0
  (crate-source "atspi-proxies" "0.13.0"
                "1z690hglzw3rzv6xckxxgfvc086a69mbdslni44b8gpdhy3y8c12"))

(define rust-audio-codec-algorithms-0.8.1
  (crate-source "audio-codec-algorithms" "0.8.1"
                "01vizdkmd32gcv6891d3fly9x030x6v5myxcj7266dwzabvfnm0j"))

(define rust-audioadapter-5.0.0
  (crate-source "audioadapter" "5.0.0"
                "1i4sxkxfai5d174x12zmj9j8jhhs095h12fhdr1bg0gnxpwjwafi"))

(define rust-audioadapter-buffers-5.2.0
  (crate-source "audioadapter-buffers" "5.2.0"
                "1kn8nf0j642wmxl0a5ca61k9mppckp5gh594ic7nv8mzlf0rla26"))

(define rust-audioadapter-sample-5.2.0
  (crate-source "audioadapter-sample" "5.2.0"
                "0zcd1smawqaldff2c68qi68v7riqfhgrpniv93n3bgpdykngln2j"))

(define rust-autocfg-1.5.1
  (crate-source "autocfg" "1.5.1"
                "0lqasy5i30flcgih1b50kvsk6z32g09r1q4ql7q81pj6228jy0zj"))

(define rust-backtrace-0.3.76
  (crate-source "backtrace" "0.3.76"
                "1mibx75x4jf6wz7qjifynld3hpw3vq6sy3d3c9y5s88sg59ihlxv"))

(define rust-base64-0.22.1
  (crate-source "base64" "0.22.1"
                "1imqzgh7bxcikp5vx3shqvw9j09g9ly0xr0jma0q66i52r7jbcvj"))

(define rust-base64-0.23.1
  (crate-source "base64" "0.23.1"
                "19cdw4vh3d8qndbxjmbf6ddvmpicyddg704b4fjxjlchz7ncs1xc"))

(define rust-base64ct-1.8.3
  (crate-source "base64ct" "1.8.3"
                "01nyyyx84bhwrcc168hn47d8gvz2pzpv3y3lmck7mq4hw5vh3x9a"))

(define rust-bit-set-0.10.0
  (crate-source "bit-set" "0.10.0"
                "0z8ag0syljqc5i3px4dv4j6jd19xh995pg4yvc4hy1n3dj92zv09"))

(define rust-bit-set-0.11.1
  (crate-source "bit-set" "0.11.1"
                "0739d91jr6k2rbmbcsh26sx6srd40rcl7wkv9yj597r2wia77n2n"))

(define rust-bit-set-0.5.3
  (crate-source "bit-set" "0.5.3"
                "1wcm9vxi00ma4rcxkl3pzzjli6ihrpn9cfdi0c5b4cvga2mxs007"))

(define rust-bit-vec-0.10.2
  (crate-source "bit-vec" "0.10.2"
                "1842f2ls7gd8lg12y9af6lswp3w716rxcp549kbi3r1bwzqkll3j"))

(define rust-bit-vec-0.6.3
  (crate-source "bit-vec" "0.6.3"
                "1ywqjnv60cdh1slhz67psnp422md6jdliji6alq0gmly2xm9p7rl"))

(define rust-bit-vec-0.9.1
  (crate-source "bit-vec" "0.9.1"
                "0l9zc1dkjmqykbfx1j14rnfy9rl1pjj5hwjs8j311zn1lby9h5xp"))

(define rust-bitflags-1.3.2
  (crate-source "bitflags" "1.3.2"
                "12ki6w8gn1ldq7yz9y680llwk5gmrhrzszaa17g1sbrw2r2qvwxy"))

(define rust-bitflags-2.13.2
  (crate-source "bitflags" "2.13.2"
                "01hbgjwvid66850fzi76mvn5f2bqycx6sf165ng1kfjqq9bl1v9x"))

(define rust-blake3-1.8.7
  (crate-source "blake3" "1.8.7"
                "1bi7m95sggkkcmlyiykflbb37v84cgzkm283r1yrfxhzq57lb7kd"))

(define rust-block-buffer-0.10.4
  (crate-source "block-buffer" "0.10.4"
                "0w9sa2ypmrsqqvc20nhwr75wbb5cjr4kkyhpjm1z1lv2kdicfy1h"))

(define rust-block-buffer-0.12.1
  (crate-source "block-buffer" "0.12.1"
                "1ak0cvmxz3yifqmzv6aba9606brsz7d5g3piv5xdcvjsx7dwgxnj"))

(define rust-block2-0.5.1
  (crate-source "block2" "0.5.1"
                "0pyiha5his2grzqr3mynmq244laql2j20992i59asp0gy7mjw4rc"))

(define rust-block2-0.6.2
  (crate-source "block2" "0.6.2"
                "1xcfllzx6c3jc554nmb5qy6xmlkl6l6j5ib4wd11800n0n3rvsyd"))

(define rust-blocking-1.7.0
  (crate-source "blocking" "1.7.0"
                "1ykd0gj18r4v4b8r692hds5dsg2w6y9fq4nlxs2l7fbcvwll63m7"))

(define rust-borsh-1.8.1
  (crate-source "borsh" "1.8.1"
                "02p2lhz49944wc6j5dzr42y1mkrv0znbicg3cl61b9bbda25sg2m"))

(define rust-borsh-derive-1.8.1
  (crate-source "borsh-derive" "1.8.1"
                "0mlzrbwzcr7qaky1iap09m0nrzp6crjd79sinj4iz808cxjzxk8j"))

(define rust-brotli-decompressor-5.0.3
  (crate-source "brotli-decompressor" "5.0.3"
                "10rm4pyqnznh192nzsjl4dh6bjgzglsadcl676y6f6gy2nnaqcis"))

(define rust-bumpalo-3.20.3
  (crate-source "bumpalo" "3.20.3"
                "0jc6va3nwcqikm7chnpdv1s87my3gs2j7g1sc7g3k91brg3arxbj"))

(define rust-by-address-1.2.1
  (crate-source "by_address" "1.2.1"
                "01idmag3lcwnnqrnnyik2gmbrr34drsi97q15ihvcbbidf2kryk4"))

(define rust-bytecheck-0.8.3
  (crate-source "bytecheck" "0.8.3"
                "0a9cy6jax6g35svm5f0n9qp30mi106nb03nddf5avw2lqzm3wcr6"))

(define rust-bytecheck-derive-0.8.3
  (crate-source "bytecheck_derive" "0.8.3"
                "0saf9vj4a1q92mvlz6skfg0sl7d6adf94wvqdgqamvm9r8c7kl26"))

(define rust-bytecount-0.6.9
  (crate-source "bytecount" "0.6.9"
                "0pinq0n8zza8qr2lyc3yf17k963129kdbf0bwnmvdk1bpvh14n0p"))

(define rust-bytemuck-1.25.2
  (crate-source "bytemuck" "1.25.2"
                "15rp2m7j7kq22s76cbjwmrkd5r8lvacnm0mnrj013cnzka22x0wm"))

(define rust-bytemuck-derive-1.12.1
  (crate-source "bytemuck_derive" "1.12.1"
                "17379imphax0d85jzkc50acw746mw89hjbrxqxlw1wmnhxjqj7va"))

(define rust-byteorder-1.5.0
  (crate-source "byteorder" "1.5.0"
                "0jzncxyf404mwqdbspihyzpkndfgda450l0893pz5xj685cg5l0z"))

(define rust-byteorder-lite-0.1.0
  (crate-source "byteorder-lite" "0.1.0"
                "15alafmz4b9az56z6x7glcbcb6a8bfgyd109qc3bvx07zx4fj7wg"))

(define rust-bytes-1.12.1
  (crate-source "bytes" "1.12.1"
                "017z19dpg4f942h051m7bpnzcgng042hhcpd7bmg7bjjqd42lrgw"))

(define rust-calloop-0.13.0
  (crate-source "calloop" "0.13.0"
                "1v5zgidnhsyml403rzr7vm99f8q6r5bxq5gxyiqkr8lcapwa57dr"))

(define rust-calloop-wayland-source-0.3.0
  (crate-source "calloop-wayland-source" "0.3.0"
                "086x5mq16prrcwd9k6bw9an0sp8bj9l5daz4ziz5z4snf2c6m9lm"))

(define rust-castaway-0.2.4
  (crate-source "castaway" "0.2.4"
                "0nn5his5f8q20nkyg1nwb40xc19a08yaj4y76a8q2y3mdsmm3ify"))

(define rust-cc-1.5.1
  (crate-source "cc" "1.5.1"
                "0h70pg4050i16fp5v62wqxj0h8ajzvagrwz7bvdj33pfji8i8q7k"))

(define rust-cesu8-1.1.0
  (crate-source "cesu8" "1.1.0"
                "0g6q58wa7khxrxcxgnqyi9s1z2cjywwwd3hzr5c55wskhx6s0hvd"))

(define rust-cfg-aliases-0.2.2
  (crate-source "cfg_aliases" "0.2.2"
                "09rm3dv28gbsal7w6q76lg2nfyn8wp789ska9b8vr1w750xfhygh"))

(define rust-cfg-if-1.0.5
  (crate-source "cfg-if" "1.0.5"
                "0026j56901nzjraap3da0a8njw42j66zcxnn6s2s9aa5bcblhxjf"))

(define rust-chacha20-0.10.2
  (crate-source "chacha20" "0.10.2"
                "01hvvbgdmqkcgs2s4f12s9wa5h2gbq05rqvypv61azlwd55mxhv5"
                #:snippet '(delete-file-recursively "tests")))

(define rust-chrono-0.4.45
  (crate-source "chrono" "0.4.45"
                "09rkcgk6is2sdhqs9142zv8xqnj8ryx8m9hknllqwyv9wxi9x9qs"))

(define rust-clap-4.6.7
  (crate-source "clap" "4.6.7"
                "0il98y2rfw75984ck59znd4n592p07bxz8yy3a9blddb02rpd25a"))

(define rust-clap-builder-4.6.7
  (crate-source "clap_builder" "4.6.7"
                "0kbhai5rv1vj9r4np52g2b9fmhvy3y82digs9v40c57bgbxrf1zc"))

(define rust-clap-complete-4.6.11
  (crate-source "clap_complete" "4.6.11"
                "0brrz8vdgqg9c0dcdz69096dzmk18vv96l44gvzhlv93j8d2lzh3"))

(define rust-clap-derive-4.6.7
  (crate-source "clap_derive" "4.6.7"
                "1q36bgbkfb9rdz7jcvd0ffv0wwlyw0lg3z6iwdcybm0mjjvm3izr"))

(define rust-clap-lex-1.1.1
  (crate-source "clap_lex" "1.1.1"
                "11k4m4ngn39iz39lnq6nn6kyxzp62mnm1d86qfad3q0vlk33n4qw"))

(define rust-clipboard-win-5.4.1
  (crate-source "clipboard-win" "5.4.1"
                "1m44gqy11rq1ww7jls86ppif98v6kv2wkwk8p17is86zsdq3gq5x"))

(define rust-cmake-0.1.58
  (crate-source "cmake" "0.1.58"
                "0y06zxw5sv1p5vvpp5rz1qwbrq7ccawrl09nqy5ahx1a5418mxy0"))

(define rust-codespan-reporting-0.13.1
  (crate-source "codespan-reporting" "0.13.1"
                "10gnryisncjpfv7wi3jv9mhmrvqz6ksvfzddw3gf99q9k5b1sjdg"))

(define rust-color-eyre-0.6.5
  (crate-source "color-eyre" "0.6.5"
                "0vgjy8q6c4fin6inh7ik66rkkyjwar3ai8z33vbacckqnkphp4p5"
                #:snippet '(for-each delete-file-recursively '("pictures" "scripts"))))

(define rust-color-quant-1.1.0
  (crate-source "color_quant" "1.1.0"
                "12q1n427h2bbmmm1mnglr57jaz2dj9apk0plcxw7nwqiai7qjyrx"))

(define rust-color-spantrace-0.3.0
  (crate-source "color-spantrace" "0.3.0"
                "09xl077fs44yvqajmr52mjbghvkfwg6fnd3jpialnd8kvylqxf5q"))

(define rust-colorchoice-1.0.5
  (crate-source "colorchoice" "1.0.5"
                "0w75k89hw39p0mnnhlrwr23q50rza1yjki44qvh2mgrnj065a1qx"))

(define rust-combine-4.6.8
  (crate-source "combine" "4.6.8"
                "0ppwzwdmszpan9ybx1myc6ldg5zih2sazf9idckdxrh9gn9j1hyg"))

(define rust-compact-str-0.10.0
  (crate-source "compact_str" "0.10.0"
                "05i4pld14qqp6q9mj3q6ksa0wl12cvddlb4b02bqpd9vqc4dmz3r"))

(define rust-compact-str-0.9.1
  (crate-source "compact_str" "0.9.1"
                "1aq0vx3xnaxf9k8p1pwch5v5av0xj2ddq2av25aa76jd4z1d3zcx"))

(define rust-concurrent-queue-2.5.0
  (crate-source "concurrent-queue" "2.5.0"
                "0wrr3mzq2ijdkxwndhf79k952cp4zkz35ray8hvsxl96xrx1k82c"))

(define rust-console-error-panic-hook-0.1.7
  (crate-source "console_error_panic_hook" "0.1.7"
                "1g5v8s0ndycc10mdn6igy914k645pgpcl8vjpz6nvxkhyirynsm0"
                #:snippet '(for-each delete-file (find-files "." "\\.png$"))))

(define rust-const-oid-0.10.2
  (crate-source "const-oid" "0.10.2"
                "0p7m286mp8aai4sa72g7ji6qm0d4ns8wg4i4b2hj9p9615zm3vx6"))

(define rust-const-oid-0.9.6
  (crate-source "const-oid" "0.9.6"
                "1y0jnqaq7p2wvspnx7qj76m7hjcqpz73qzvr9l2p9n2s51vr6if2"))

(define rust-constant-time-eq-0.4.2
  (crate-source "constant_time_eq" "0.4.2"
                "16zamq60dq80k3rqlzh9j9cpjhishmh924lnwbplgrnmkkvfylix"))

(define rust-convert-case-0.10.0
  (crate-source "convert_case" "0.10.0"
                "1fff1x78mp2c233g68my0ag0zrmjdbym8bfyahjbfy4cxza5hd33"))

(define rust-core-detect-1.0.0
  (crate-source "core_detect" "1.0.0"
                "0j0xp1j6f9lrp4ybylc3d0zdg8jq2hkmr1122qyil14qk84q13vz"))

(define rust-core-foundation-0.10.0
  (crate-source "core-foundation" "0.10.0"
                "0qscay14s2rwkg8nd8ljhiaf149hj8sfy95d70zssy64r3jp2lmm"))

(define rust-core-foundation-0.9.4
  (crate-source "core-foundation" "0.9.4"
                "13zvbbj07yk3b61b8fhwfzhy35535a583irf23vlcg59j7h9bqci"))

(define rust-core-foundation-sys-0.8.7
  (crate-source "core-foundation-sys" "0.8.7"
                "12w8j73lazxmr1z0h98hf3z623kl8ms7g07jch7n4p8f9nwlhdkp"))

(define rust-core-graphics-0.23.2
  (crate-source "core-graphics" "0.23.2"
                "10dhv3gk4kmbzl14xxkrhhky4fdp8h6nzff6h0019qgr6nz84xy0"))

(define rust-core-graphics-0.24.0
  (crate-source "core-graphics" "0.24.0"
                "1w8n8gqqm8swkanaibilqya8ryldp9fvf80byjxsaprn493a75gs"))

(define rust-core-graphics-types-0.1.3
  (crate-source "core-graphics-types" "0.1.3"
                "1bxg8nxc8fk4kxnqyanhf36wq0zrjr552c58qy6733zn2ihhwfa5"))

(define rust-core-graphics-types-0.2.0
  (crate-source "core-graphics-types" "0.2.0"
                "1sqka1rz84lr3p69i1s6lggnpnznmrw4ngc5q76w9xhky80s2i1x"))

(define rust-core-text-21.0.0
  (crate-source "core-text" "21.0.0"
                "0c61m5fb389br06n13cw808q6cfiw7czs38559xh1m6bcrxj54x5"))

(define rust-coreaudio-rs-0.14.2
  (crate-source "coreaudio-rs" "0.14.2"
                "0n5vfpjf3x3qlb978x2kwsg9s6iphm1svjc2al1mmxmw7v57spbx"))

(define rust-cow-utils-0.1.3
  (crate-source "cow-utils" "0.1.3"
                "0y9cxf0hm2hy4bn050wl2785md5q4i5gy9asjq006ip1mwjfyys1"))

(define rust-cpal-0.18.2
  (crate-source "cpal" "0.18.2"
                "1wc1hsppf4mavq6vyd2aqngyni3k76pij8dbwkid6hkv6b8fh0kg"))

(define rust-cpufeatures-0.2.17
  (crate-source "cpufeatures" "0.2.17"
                "10023dnnaghhdl70xcds12fsx2b966sxbxjq5sxs49mvxqw5ivar"))

(define rust-cpufeatures-0.3.1
  (crate-source "cpufeatures" "0.3.1"
                "0rkm1l35jy1z1yfg723fddsxc7vr0gc1hhfvc138hnqiwc58p8jw"))

(define rust-crc32fast-1.5.2
  (crate-source "crc32fast" "1.5.2"
                "0y0f955n2hr5a8rd9nw9sr23nhjc42ddx3bjc47dnlmqssgpk9q1"))

(define rust-critical-section-1.2.0
  (crate-source "critical-section" "1.2.0"
                "02ylhcykxjc40xrfhk1lwc21jqgz4dbwv3jr49ymw733c51yl3kr"))

(define rust-crossbeam-deque-0.8.8
  (crate-source "crossbeam-deque" "0.8.8"
                "06kip6ay8wcx5y4flg6wxbnyd44ay8308c8lf8y3iglh6v3kybv2"))

(define rust-crossbeam-epoch-0.9.21
  (crate-source "crossbeam-epoch" "0.9.21"
                "17bdp2linl0milbmx00s3bda3fphgc85im1gqwa3p6hhhw39hx6w"))

(define rust-crossbeam-queue-0.3.14
  (crate-source "crossbeam-queue" "0.3.14"
                "1bizbcv98anbink3gr3xhnb757d9vj6pcv7df2f4hybl5xvbvs03"))

(define rust-crossbeam-utils-0.8.23
  (crate-source "crossbeam-utils" "0.8.23"
                "1ilan2nw7fvka8hki80fr57a5dgd4mvcsvwq60437j6yvlwyw7m3"))

(define rust-crossterm-0.29.0
  (crate-source "crossterm" "0.29.0"
                "0yzqxxd90k7d2ac26xq1awsznsaq0qika2nv1ik3p0vzqvjg5ffq"
                #:snippet '(delete-file-recursively "docs")))

(define rust-crossterm-winapi-0.9.1
  (crate-source "crossterm_winapi" "0.9.1"
                "0axbfb2ykbwbpf1hmxwpawwfs8wvmkcka5m561l7yp36ldi7rpdc"))

(define rust-crunchy-0.2.4
  (crate-source "crunchy" "0.2.4"
                "1mbp5navim2qr3x48lyvadqblcxc1dm0lqr0swrkkwy2qblvw3s6"))

(define rust-crypto-common-0.1.7
  (crate-source "crypto-common" "0.1.7"
                "02nn2rhfy7kvdkdjl457q2z0mklcvj9h662xrq6dzhfialh2kj3q"))

(define rust-crypto-common-0.2.2
  (crate-source "crypto-common" "0.2.2"
                "0lql5wjlrjkd3r0w32rwbgqfmgg84ms3h65ldnlckmkc3nb4qvnf"))

(define rust-csscolorparser-0.6.2
  (crate-source "csscolorparser" "0.6.2"
                "1gxh11hajx96mf5sd0az6mfsxdryfqvcfcphny3yfbfscqq7sapb"))

(define rust-ctrlc-3.5.2
  (crate-source "ctrlc" "3.5.2"
                "0qh1lvlr6k58dliqllx1n7mjfwp1mzr607bks3r9m0a5msrgmcg0"))

(define rust-cursor-icon-1.2.0
  (crate-source "cursor-icon" "1.2.0"
                "0bvkw7ak1mqwcpkgd9lh7n00hcvlh87jfl7188f231nz6zfy2ypj"))

(define rust-curve25519-dalek-4.1.3
  (crate-source "curve25519-dalek" "4.1.3"
                "1gmjb9dsknrr8lypmhkyjd67p1arb8mbfamlwxm7vph38my8pywp"))

(define rust-curve25519-dalek-derive-0.1.1
  (crate-source "curve25519-dalek-derive" "0.1.1"
                "1cry71xxrr0mcy5my3fb502cwfxy6822k4pm19cwrilrg7hq4s7l"))

(define rust-darling-0.20.11
  (crate-source "darling" "0.20.11"
                "1vmlphlrlw4f50z16p4bc9p5qwdni1ba95qmxfrrmzs6dh8lczzw"))

(define rust-darling-0.24.1
  (crate-source "darling" "0.24.1"
                "1v625grpyqddgaslgc0kzha41vzqy91yyg80ra9vjc363f8ga5zd"))

(define rust-darling-core-0.20.11
  (crate-source "darling_core" "0.20.11"
                "0bj1af6xl4ablnqbgn827m43b8fiicgv180749f5cphqdmcvj00d"))

(define rust-darling-core-0.24.1
  (crate-source "darling_core" "0.24.1"
                "1zyxlb9ypzb3pzm0l8jy09x2kvd7x7qd50b1z0caxal5fk7y4dv8"))

(define rust-darling-macro-0.20.11
  (crate-source "darling_macro" "0.20.11"
                "1bbfbc2px6sj1pqqq97bgqn6c8xdnb2fmz66f7f40nrqrcybjd7w"))

(define rust-darling-macro-0.24.1
  (crate-source "darling_macro" "0.24.1"
                "1197l1qqsxssys3nnz58x36nv5kzpbjipsxv6dw2yazh7rf17ira"))

(define rust-dasp-sample-0.11.0
  (crate-source "dasp_sample" "0.11.0"
                "0zzw35akm3qs2rixbmlijk6h0l4g9ry6g74qc59zv1q8vs1f31qc"))

(define rust-data-url-0.3.2
  (crate-source "data-url" "0.3.2"
                "0xl30jidc8s3kh2z3nvnn1nyzhbq5b2wpiqwzj9gjdrndk50n7my"))

(define rust-deltae-0.3.2
  (crate-source "deltae" "0.3.2"
                "1d3hw9hpvicl9x0x34jr2ybjk5g5ym1lhbyz6zj31110gq8zaaap"
                #:snippet '(delete-file-recursively "docs")))

(define rust-der-0.7.10
  (crate-source "der" "0.7.10"
                "1jyxacyxdx6mxbkfw99jz59dzvcd9k17rq01a7xvn1dr6wl87hg7"
                #:snippet '(delete-file-recursively "tests")))

(define rust-der-0.8.2
  (crate-source "der" "0.8.2"
                "02m8k3wix7gzc9mjc72l0zx8aiqfhsf1zd79c81b48g4x58chy58"
                #:snippet '(delete-file-recursively "tests")))

(define rust-deranged-0.5.8
  (crate-source "deranged" "0.5.8"
                "0711df3w16vx80k55ivkwzwswziinj4dz05xci3rvmn15g615n3w"))

(define rust-derive-builder-0.20.2
  (crate-source "derive_builder" "0.20.2"
                "0is9z7v3kznziqsxa5jqji3ja6ay9wzravppzhcaczwbx84znzah"))

(define rust-derive-builder-core-0.20.2
  (crate-source "derive_builder_core" "0.20.2"
                "1s640r6q46c2iiz25sgvxw3lk6b6v5y8hwylng7kas2d09xwynrd"))

(define rust-derive-builder-macro-0.20.2
  (crate-source "derive_builder_macro" "0.20.2"
                "0g1zznpqrmvjlp2w7p0jzsjvpmw5rvdag0rfyypjhnadpzib0qxb"))

(define rust-derive-more-2.1.1
  (crate-source "derive_more" "2.1.1"
                "0d5i10l4aff744jw7v4n8g6cv15rjk5mp0f1z522pc2nj7jfjlfp"))

(define rust-derive-more-impl-2.1.1
  (crate-source "derive_more-impl" "2.1.1"
                "1jwdp836vymp35d7mfvvalplkdgk2683nv3zjlx65n1194k9g6kr"))

(define rust-derive-new-0.7.0
  (crate-source "derive-new" "0.7.0"
                "1k5y4lrj182n86zjb3q0rkajgfqazamjzinsi7prw616yi88vp1c"))

(define rust-digest-0.10.7
  (crate-source "digest" "0.10.7"
                "14p2n6ih29x81akj097lvz7wi9b6b9hvls0lwrv7b6xwyy0s5ncy"))

(define rust-digest-0.11.3
  (crate-source "digest" "0.11.3"
                "1hnmhd4rkybr11292w42pz9ppzx1h49glrhqg107k4s1b2xnvpgi"
                #:snippet '(delete-file-recursively "tests")))

(define rust-dirs-7.0.0
  (crate-source "dirs" "7.0.0"
                "13yd3nyg81jrqqk8vlnvdsi5dx31xqghk8sclawqjbn8ncix8mwd"))

(define rust-dirs-sys-0.5.0
  (crate-source "dirs-sys" "0.5.0"
                "1aqzpgq6ampza6v012gm2dppx9k35cdycbj54808ksbys9k366p0"))

(define rust-dispatch-0.2.0
  (crate-source "dispatch" "0.2.0"
                "0fwjr9b7582ic5689zxj8lf7zl94iklhlns3yivrnv8c9fxr635x"))

(define rust-dispatch2-0.3.1
  (crate-source "dispatch2" "0.3.1"
                "0f5xmnbzpaz1g80m27kd804p75nswh0ikb6wvqh4ba3x9rz3c3hy"))

(define rust-displaydoc-0.2.7
  (crate-source "displaydoc" "0.2.7"
                "1a42mwpgpwcqq2qqgkcc630wvsc2p2dkmgacjnclginwfz9js8y6"))

(define rust-dlib-0.5.3
  (crate-source "dlib" "0.5.3"
                "0jpr4smrwrv8xj70mz4ixnbc6ljm82f12z2mz1hv89056y3wv3mb"))

(define rust-document-features-0.2.12
  (crate-source "document-features" "0.2.12"
                "0qcgpialq3zgvjmsvar9n6v10rfbv6mk6ajl46dd4pj5hn3aif6l"))

(define rust-doom-fish-utils-0.4.1
  (crate-source "doom-fish-utils" "0.4.1"
                "0y8cj042y69s447jy6bqrvpbcfppyiirwvaa2c6xhgwbzk5psw1j"))

(define rust-downcast-rs-1.2.1
  (crate-source "downcast-rs" "1.2.1"
                "1lmrq383d1yszp7mg5i7i56b17x2lnn3kb91jwsq0zykvg2jbcvm"))

(define rust-downcast-rs-2.0.2
  (crate-source "downcast-rs" "2.0.2"
                "1g0crs9qgz0sd9cwdgmm0zvjin2v549v46xfnc859rk903v40whi"))

(define rust-dpi-0.1.2
  (crate-source "dpi" "0.1.2"
                "0xhsvzgjvdch2fwmfc9vkb708b0q59b6imypyjlgbiigyb74rcfq"))

(define rust-dragonbox-ecma-0.1.12
  (crate-source "dragonbox_ecma" "0.1.12"
                "1gs6yz1klalmhmvq8wrmxz0cnc41c4xlb7iz5pv7wzn3hh8713px"))

(define rust-dyn-clone-1.0.20
  (crate-source "dyn-clone" "1.0.20"
                "0m956cxcg8v2n8kmz6xs5zl13k2fak3zkapzfzzp7pxih6hix26h"))

(define rust-dyn-hash-1.0.0
  (crate-source "dyn-hash" "1.0.0"
                "17p98r1h5rmv29lbmlmqn7w222jahs7ynh9q2il02ki7p5fvdnjz"))

(define rust-ed25519-2.2.3
  (crate-source "ed25519" "2.2.3"
                "0lydzdf26zbn82g7xfczcac9d7mzm3qgx934ijjrd5hjpjx32m8i"
                #:snippet '(delete-file-recursively "tests")))

(define rust-ed25519-dalek-2.2.0
  (crate-source "ed25519-dalek" "2.2.0"
                "1agcwij1z687hg26ngzwhnmpz29b2w56m8z1ap3pvrnfh709drvh"
                #:snippet '(for-each delete-file-recursively '("docs" "tests"))))

(define rust-either-1.18.0
  (crate-source "either" "1.18.0"
                "0d7dx31sf8rakcgp63070ngb2vkjynrni866pnx879pawndgnai5"))

(define rust-embed-resource-3.0.11
  (crate-source "embed-resource" "3.0.11"
                "1ggvcpk8zr2jnpd1pnjsvfbpfr678csrgf36927b5hxyrv6amzgv"))

(define rust-encoding-rs-0.8.42
  (crate-source "encoding_rs" "0.8.42"
                "0ycnbndly2jw5j69jl1r1lm512h2w9vb1dnjp0px46l7a425x64f"))

(define rust-endi-1.1.1
  (crate-source "endi" "1.1.1"
                "16a0076dx41vgrzzimm9clcym77h732czqjiajanmzvd1i1y5dv6"))

(define rust-enumflags2-0.7.12
  (crate-source "enumflags2" "0.7.12"
                "1vzcskg4dca2jiflsfx1p9yw1fvgzcakcs7cpip0agl51ilgf9qh"))

(define rust-enumflags2-derive-0.7.12
  (crate-source "enumflags2_derive" "0.7.12"
                "09rqffacafl1b83ir55hrah9gza0x7pzjn6lr6jm76fzix6qmiv7"))

(define rust-env-logger-0.10.2
  (crate-source "env_logger" "0.10.2"
                "1005v71kay9kbz1d5907l0y7vh9qn2fqsp2yfgb8bjvin6m0bm2c"))

(define rust-equivalent-1.0.2
  (crate-source "equivalent" "1.0.2"
                "03swzqznragy8n0x31lqc78g2af054jwivp7lkrbrc0khz74lyl7"))

(define rust-erased-serde-0.4.11
  (crate-source "erased-serde" "0.4.11"
                "0rjyc19057vbj7qaa726798a5zq63a339mjbkm2x6ckz2mlbcn8y"))

(define rust-errno-0.3.14
  (crate-source "errno" "0.3.14"
                "1szgccmh8vgryqyadg8xd58mnwwicf39zmin3bsn63df2wbbgjir"))

(define rust-error-code-3.4.0
  (crate-source "error-code" "3.4.0"
                "1dv1fs1h1zkgvpvck23cgw61jji3rysdm26579j5ldm8sjpl6lqb"))

(define rust-euclid-0.22.14
  (crate-source "euclid" "0.22.14"
                "01ksjl4vb8ms89laswnjpld3z4n6c1s7qlqq0djx3imiwdjm787i"))

(define rust-event-listener-5.4.2
  (crate-source "event-listener" "5.4.2"
                "1lk9sv7r07l58jk263s18896l55mx9jv0g1rm4hj2mpi3paas8ss"))

(define rust-event-listener-strategy-0.5.4
  (crate-source "event-listener-strategy" "0.5.4"
                "14rv18av8s7n8yixg38bxp5vg2qs394rl1w052by5npzmbgz7scb"))

(define rust-extended-0.1.0
  (crate-source "extended" "0.1.0"
                "0r830ak1a9775i9yl5lljm29zbnlncw7xlfz35mhgjrz43c775mg"))

(define rust-eyre-0.6.14
  (crate-source "eyre" "0.6.14"
                "18w6i5apbrn7cy17dx9f50dn8h3n08krpnsdl94mb735rkdhk0y0"))

(define rust-fancy-regex-0.11.0
  (crate-source "fancy-regex" "0.11.0"
                "18j0mmzfycibhxhhhfja00dxd1vf8x5c28lbry224574h037qpxr"))

(define rust-fastrand-2.5.0
  (crate-source "fastrand" "2.5.0"
                "08q2r30y62winysimnlpbvw9kiwn0rmdlidqlmzd6z90mv764z6s"))

(define rust-fax-0.2.7
  (crate-source "fax" "0.2.7"
                "0nmc65jjdym0f7lr4qm2q7awz1p5arm8i19wv1cmsg92cfahgwfa"))

(define rust-fdeflate-0.3.7
  (crate-source "fdeflate" "0.3.7"
                "130ga18vyxbb5idbgi07njymdaavvk6j08yh1dfarm294ssm6s0y"
                #:snippet '(delete-file-recursively "tests")))

(define rust-ferrous-opencc-0.4.0
  (crate-source "ferrous-opencc" "0.4.0"
                "0y3h7j3fh9l57kkr49w9jzipknrjmk39yigwlw9n5dnhd2a8kgh7"))

(define rust-ferrous-opencc-compiler-0.4.0
  (crate-source "ferrous-opencc-compiler" "0.4.0"
                "18nmhr31bscisssg2mny2v1hlbvcpiscsizhw3hpzcyvjxz1hvya"))

(define rust-fiat-crypto-0.2.9
  (crate-source "fiat-crypto" "0.2.9"
                "07c1vknddv3ak7w89n85ik0g34nzzpms6yb845vrjnv9m4csbpi8"))

(define rust-filedescriptor-0.8.3
  (crate-source "filedescriptor" "0.8.3"
                "0bb8qqa9h9sj2mzf09yqxn260qkcqvmhmyrmdjvyxcn94knmh1z4"))

(define rust-filetime-0.2.30
  (crate-source "filetime" "0.2.30"
                "1mxy9l7kls28dipa56ryw4y3spa9gwpmz9qh9h6ij0hrkxx5w9g1"))

(define rust-find-msvc-tools-0.1.14
  (crate-source "find-msvc-tools" "0.1.14"
                "112ljldlv150fpl8xr2jl5czg51k3kdfn6cy5fqdsvkl14sgpp5f"))

(define rust-finl-unicode-1.5.0
  (crate-source "finl_unicode" "1.5.0"
                "18j7s1is44yzgmbli7v1sf0lw16nmpczqs6a1kpcjj21if605fw0"))

(define rust-fixedbitset-0.4.2
  (crate-source "fixedbitset" "0.4.2"
                "101v41amgv5n9h4hcghvrbfk5vrncx1jwm35rn5szv4rk55i7rqc"))

(define rust-fixedbitset-0.5.7
  (crate-source "fixedbitset" "0.5.7"
                "16fd3v9d2cms2vddf9xhlm56sz4j0zgrk3d2h6v1l7hx760lwrqx"))

(define rust-flate2-1.1.10
  (crate-source "flate2" "1.1.10"
                "1jvd2cl8j5hyf8imi62y1x7gwzz1hajirni0801yxhds1qp4wqvf"
                #:snippet '(for-each delete-file-recursively
                                     '("examples" "tests"))))

(define rust-float-cmp-0.9.0
  (crate-source "float-cmp" "0.9.0"
                "1i799ksbq7fj9rm9m82g1yqgm6xi3jnrmylddmqknmksajylpplq"))

(define rust-flume-0.12.0
  (crate-source "flume" "0.12.0"
                "1gnk7gji9r12ig35czj2cq441zf5ijmz0bgnz9gfnxx7dk29n4sy"))

(define rust-fnv-1.0.7
  (crate-source "fnv" "1.0.7"
                "1hc2mcqha06aibcaza94vbi81j6pr9a1bbxrxjfhc91zin8yr7iz"))

(define rust-foldhash-0.1.5
  (crate-source "foldhash" "0.1.5"
                "1wisr1xlc2bj7hk4rgkcjkz3j2x4dhd1h9lwk7mj8p71qpdgbi6r"))

(define rust-foldhash-0.2.0
  (crate-source "foldhash" "0.2.0"
                "1nvgylb099s11xpfm1kn2wcsql080nqmnhj1l25bp3r2b35j9kkp"))

(define rust-font-types-0.12.5
  (crate-source "font-types" "0.12.5"
                "1xj868l54iy9pcvjwh5k5wrwa3ri7wv5wbp2j0y5nrai69ghdsxq"))

(define rust-fontique-0.12.0
  (crate-source "fontique" "0.12.0"
                "0xwb8kqq2dghzi6l8af4yyg74azr45shg5m3gn5r30rp4qbdzwdv"))

(define rust-foreign-types-0.3.2
  (crate-source "foreign-types" "0.3.2"
                "1cgk0vyd7r45cj769jym4a6s7vwshvd0z4bqrb92q1fwibmkkwzn"))

(define rust-foreign-types-0.5.0
  (crate-source "foreign-types" "0.5.0"
                "0rfr2zfxnx9rz3292z5nyk8qs2iirznn5ff3rd4vgdwza6mdjdyp"))

(define rust-foreign-types-macros-0.2.4
  (crate-source "foreign-types-macros" "0.2.4"
                "09aj8wl64pqvm6ix1800khgypdhinwinxhfv7n3yn5b95qc90lga"))

(define rust-foreign-types-shared-0.1.1
  (crate-source "foreign-types-shared" "0.1.1"
                "0jxgzd04ra4imjv8jgkmdq59kj8fsz6w4zxsbmlai34h26225c00"))

(define rust-foreign-types-shared-0.3.1
  (crate-source "foreign-types-shared" "0.3.1"
                "0nykdvv41a3d4py61bylmlwjhhvdm0b3bcj9vxhqgxaxnp5ik6ma"))

(define rust-form-urlencoded-1.2.3
  (crate-source "form_urlencoded" "1.2.3"
                "0vph40jb1qvkvl52aigslr0hvbg1dhiwdwaxg48i5yxgkqcqk95g"))

(define rust-fs2-0.4.3
  (crate-source "fs2" "0.4.3"
                "04v2hwk7035c088f19mfl5b1lz84gnvv2hv6m935n0hmirszqr4m"))

(define rust-fst-0.4.7
  (crate-source "fst" "0.4.7"
                "06mnksicgv9rp8b7w0ykkshf355l05zym3ygm74qr5z30ndmpf3s"))

(define rust-futures-0.3.34
  (crate-source "futures" "0.3.34"
                "18yhwmbdalhz2z9i1vm10hy2v0cfm82dkgcb6vr2msxazfix4ccs"))

(define rust-futures-channel-0.3.34
  (crate-source "futures-channel" "0.3.34"
                "1i4kwcanpaphn1ax62ci3nx176kglxqx0gnhzqpqdr1rkpbf7ydi"))

(define rust-futures-core-0.3.34
  (crate-source "futures-core" "0.3.34"
                "0pjgv4fx0np6hrs5sz5a2phabwv0z70yr51v03injbi44bjrkmlj"))

(define rust-futures-executor-0.3.34
  (crate-source "futures-executor" "0.3.34"
                "0cjl3y7jgg60wwb96ikxj23r6q91ylvx8v675yychv1w3b7lf6q3"))

(define rust-futures-io-0.3.34
  (crate-source "futures-io" "0.3.34"
                "1v9z6wj92ra18kpv0xig21hgpzrvcwmcr8fszyzh64yyay0zmh2k"))

(define rust-futures-lite-2.6.1
  (crate-source "futures-lite" "2.6.1"
                "1ba4dg26sc168vf60b1a23dv1d8rcf3v3ykz2psb7q70kxh113pp"))

(define rust-futures-macro-0.3.34
  (crate-source "futures-macro" "0.3.34"
                "0i0czvcvsqq4hrccibq2f23004si5z34zjwdxfmqhlrmm15nbfcz"))

(define rust-futures-sink-0.3.34
  (crate-source "futures-sink" "0.3.34"
                "07cfvrgc3vxk6sw5g8a8dnrm1mzg6d5mwy08ywa1sgyhyxml4i0r"))

(define rust-futures-task-0.3.34
  (crate-source "futures-task" "0.3.34"
                "1zfilqs8nwlfqz4prk7ihvpp5avvzins87ibzlxzq5fhs7ipshfd"))

(define rust-futures-util-0.3.34
  (crate-source "futures-util" "0.3.34"
                "1g3r9ghzq7c2fh34lis43i72xavk9p84npgfwgb5vfpqcwjajl0d"))

(define rust-generic-array-0.14.7
  (crate-source "generic-array" "0.14.7"
                "16lyyrzrljfq424c3n8kfwkqihlimmsg5nhshbbp48np3yjrqr45"))

(define rust-gethostname-1.1.0
  (crate-source "gethostname" "1.1.0"
                "1n6bj9gh503ggjblfjcai96gmxynxsrykaynljlrfdra34q95m0v"))

(define rust-getrandom-0.2.17
  (crate-source "getrandom" "0.2.17"
                "1l2ac6jfj9xhpjjgmcx6s1x89bbnw9x6j9258yy6xjkzpq0bqapz"))

(define rust-getrandom-0.3.4
  (crate-source "getrandom" "0.3.4"
                "1zbpvpicry9lrbjmkd4msgj3ihff1q92i334chk7pzf46xffz7c9"))

(define rust-getrandom-0.4.3
  (crate-source "getrandom" "0.4.3"
                "16b0202fkdwz3p2cyll82dv24ljbn0wiyy829v4lwbkbflyqh3ih"))

(define rust-gif-0.14.2
  (crate-source "gif" "0.14.2"
                "0n81js7vlb9bwrjb765sicza3k0vrihjddrgm2mvpbfr272gr37f"))

(define rust-gimli-0.32.3
  (crate-source "gimli" "0.32.3"
                "1iqk5xznimn5bfa8jy4h7pa1dv3c624hzgd2dkz8mpgkiswvjag6"))

(define rust-gl-generator-0.14.0
  (crate-source "gl_generator" "0.14.0"
                "0k8j1hmfnff312gy7x1aqjzcm8zxid7ij7dlb8prljib7b1dz58s"))

(define rust-glob-0.3.4
  (crate-source "glob" "0.3.4"
                "02zby4rsidb2ksrnysyrsaap7rk6wpp7vl5chflndafhl5gaisz4"))

(define rust-glow-0.17.0
  (crate-source "glow" "0.17.0"
                "1dddw6wh5lm4apn1w6ikgh92w00n33pgwy6gndmwqr1k90f8w0r9"))

(define rust-glutin-wgl-sys-0.6.1
  (crate-source "glutin_wgl_sys" "0.6.1"
                "0gng2810jb5x133lmy17qifjx6s90lnprm86afg7mfls505y0kic"))

(define rust-gpu-allocator-0.28.0
  (crate-source "gpu-allocator" "0.28.0"
                "15c7izilxm5j52d9hr9kqjb2pjram293xm182mgnrnxarykmw9ai"))

(define rust-half-2.7.1
  (crate-source "half" "2.7.1"
                "0jyq42xfa6sghc397mx84av7fayd4xfxr4jahsqv90lmjr5xi8kf"))

(define rust-harfrust-0.12.0
  (crate-source "harfrust" "0.12.0"
                "1ybn0c0yq6f1xw1749g45126hzwa95mdfz9g52xrn25a2jd98gf0"))

(define rust-hashbrown-0.15.5
  (crate-source "hashbrown" "0.15.5"
                "189qaczmjxnikm9db748xyhiw04kpmhm9xj9k9hg0sgx7pjwyacj"))

(define rust-hashbrown-0.16.1
  (crate-source "hashbrown" "0.16.1"
                "004i3njw38ji3bzdp9z178ba9x3k0c1pgy8x69pj7yfppv4iq7c4"))

(define rust-hashbrown-0.17.1
  (crate-source "hashbrown" "0.17.1"
                "0jmqz7i4yl6cm7rbn0i2ffkfrmwi6xkmzkaldr2v8bcsx2v0jngd"))

(define rust-heck-0.5.0
  (crate-source "heck" "0.5.0"
                "1sjmpsdl8czyh9ywl3qcsfsq9a307dg4ni2vnlwgnzzqhc4y0113"))

(define rust-hermit-abi-0.5.3
  (crate-source "hermit-abi" "0.5.3"
                "115jzi6ixx2nhkzbr2ijj36634agz32n6ilz2rg7vk5s1vb94xg1"))

(define rust-hex-0.4.3
  (crate-source "hex" "0.4.3"
                "0w1a4davm1lgzpamwnba907aysmlrnygbqmfis2mqjx5m552a93z"))

(define rust-hmac-sha256-1.1.15
  (crate-source "hmac-sha256" "1.1.15"
                "0kjdf5bs0pmhafyabpki9g9xpbx5w3picvbjl1as9ckgp6rj1lqs"))

(define rust-hound-3.5.1
  (crate-source "hound" "3.5.1"
                "0kw5yybfc7hdwxwm6d3m3h4ms52fkw0n0zch35drb52ci2xsmbb2"
                #:snippet '(delete-file-recursively "testsamples")))

(define rust-http-1.5.0
  (crate-source "http" "1.5.0"
                "1q4wpz5hb4cf37g3jrdyffrpa6ngidmd9wrfph92fddzprl3b3ci"))

(define rust-httparse-1.10.1
  (crate-source "httparse" "1.10.1"
                "11ycd554bw2dkgw0q61xsa7a4jn1wb1xbfacmf3dbwsikvkkvgvd"))

(define rust-humantime-2.4.0
  (crate-source "humantime" "2.4.0"
                "059w9i1g0gmfg30axhqh10fvqpym4frsz9iggqlm673h0xkx5k8m"))

(define rust-hybrid-array-0.4.15
  (crate-source "hybrid-array" "0.4.15"
                "05wsyp2n5gyf49qk51mblj9qyb15aay74m6fwmf74mpv1pqn9y17"))

(define rust-iana-time-zone-0.1.65
  (crate-source "iana-time-zone" "0.1.65"
                "0w64khw5p8s4nzwcf36bwnsmqzf61vpwk9ca1920x82bk6nwj6z3"))

(define rust-iana-time-zone-haiku-0.1.2
  (crate-source "iana-time-zone-haiku" "0.1.2"
                "17r6jmj31chn7xs9698r122mapq85mfnv98bb4pg6spm0si2f67k"))

(define rust-icu-collections-2.3.0
  (crate-source "icu_collections" "2.3.0"
                "04x59h6vdq0cnpippim1nr471ivlsnnn470sj1d5v864h48d4s7s"))

(define rust-icu-locale-core-2.3.0
  (crate-source "icu_locale_core" "2.3.0"
                "1sqdj16wwl7h9y6r7j394av4kpdb7zryz9h169ffwbm9imc2hvnm"))

(define rust-icu-locale-fallback-2.3.0
  (crate-source "icu_locale_fallback" "2.3.0"
                "1a9gdzpcqf1wj8pn7kzlzmj2laqmn6wfabr4b3my604lgkjzh6i5"))

(define rust-icu-locale-fallback-data-2.3.0
  (crate-source "icu_locale_fallback_data" "2.3.0"
                "1a639lmgd6ddivlwp74b9v18p3rzb3wa6a8i1hd8z9lgxhi2mkyy"))

(define rust-icu-normalizer-2.3.0
  (crate-source "icu_normalizer" "2.3.0"
                "0vv43ixk2wmbxrx7kl33cwkhx1wdyb1q3pa18qkyshan4dgwzy8j"))

(define rust-icu-normalizer-data-2.3.0
  (crate-source "icu_normalizer_data" "2.3.0"
                "1811h0ppb7lwq1q2492p5x6lcmlwmhbmkf69fhyvzcz0scgdlqqm"))

(define rust-icu-properties-2.3.0
  (crate-source "icu_properties" "2.3.0"
                "0j51hi8qgf0l6a7qzvnwsc61598w2fpnsklicld6ci9immva4z3y"))

(define rust-icu-properties-data-2.3.0
  (crate-source "icu_properties_data" "2.3.0"
                "1akw1gp5rcaiz377xzsnkx8f92qax4kh3lfn9y4rcjj6q4wg1475"))

(define rust-icu-provider-2.3.1
  (crate-source "icu_provider" "2.3.1"
                "0wrydhwprwgyka3r3sw6276syjnlw6fpqr2zsm2srvxv7afvnyyj"))

(define rust-icu-segmenter-2.3.0
  (crate-source "icu_segmenter" "2.3.0"
                "1nxkdl0i9yif3m3rpsgj03nwbywnb3gnlaji09fz2ynnrjppml42"))

(define rust-icu-segmenter-data-2.3.0
  (crate-source "icu_segmenter_data" "2.3.0"
                "1bcqkr53p7s0lv4lk2v3hqa0b8karqlqvy8af48fry90j01kqadf"))

(define rust-ident-case-1.0.1
  (crate-source "ident_case" "1.0.1"
                "0fac21q6pwns8gh1hz3nbq15j8fi441ncl6w4vlnd1cmc55kiq5r"))

(define rust-idna-1.1.0
  (crate-source "idna" "1.1.0"
                "1pp4n7hppm480zcx411dsv9wfibai00wbpgnjj4qj0xa7kr7a21v"))

(define rust-idna-adapter-1.2.2
  (crate-source "idna_adapter" "1.2.2"
                "0557p76l8hj35r9zn1yv7c6x1c0qbrsffmg80n0yy8361ly3fs6b"))

(define rust-image-0.25.10
  (crate-source "image" "0.25.10"
                "0131b9fsd5grxf3lchfs2ci0rg8ga2mh1ygai7k2zh1k8cwq1aw5"))

(define rust-image-webp-0.2.4
  (crate-source "image-webp" "0.2.4"
                "1hz814csyi9283vinzlkix6qpnd6hs3fkw7xl6z2zgm4w7rrypjj"))

(define rust-imagesize-0.15.0
  (crate-source "imagesize" "0.15.0"
                "0ah45pw3bjwwca0nfq13z7yz6hikkbnkiicl7xzh6ay9q9h79ck5"))

(define rust-indenter-0.3.4
  (crate-source "indenter" "0.3.4"
                "1maq7yl2px9y40f68c2g2gjsq93rabphzp5shinj8nsldplfckcn"))

(define rust-indexmap-2.14.2
  (crate-source "indexmap" "2.14.2"
                "0mf86hbjkkcd82cpq683bblbs0zwa8ndla96ci8p1ji6bl7ijknc"))

(define rust-indoc-2.0.7
  (crate-source "indoc" "2.0.7"
                "01np60qdq6lvgh8ww2caajn9j4dibx9n58rvzf7cya1jz69mrkvr"))

(define rust-instability-0.3.14
  (crate-source "instability" "0.3.14"
                "085yvxd818iy7rad63ccg9gyv2pbs4rxm2538583gn9g3v65lfsc"))

(define rust-inventory-0.3.25
  (crate-source "inventory" "0.3.25"
                "0z6d57l6pkan8sdr4j87fwk1rfih1awir6hwpy8ss8n84ql2ha39"))

(define rust-is-terminal-0.4.17
  (crate-source "is-terminal" "0.4.17"
                "0ilfr9n31m0k6fsm3gvfrqaa62kbzkjqpwcd9mc46klfig1w2h1n"))

(define rust-is-terminal-polyfill-1.70.2
  (crate-source "is_terminal_polyfill" "1.70.2"
                "15anlc47sbz0jfs9q8fhwf0h3vs2w4imc030shdnq54sny5i7jx6"))

(define rust-itertools-0.14.0
  (crate-source "itertools" "0.14.0"
                "118j6l1vs2mx65dqhwyssbrxpawa90886m3mzafdvyip41w2q69b"))

(define rust-itertools-0.15.0
  (crate-source "itertools" "0.15.0"
                "1p412hriqm4kxn7x1539vz2p5c5s1v2m36m4kis2ai4dyn9syjwb"))

(define rust-itoa-1.0.18
  (crate-source "itoa" "1.0.18"
                "10jnd1vpfkb8kj38rlkn2a6k02afvj3qmw054dfpzagrpl6achlg"))

(define rust-jni-0.21.1
  (crate-source "jni" "0.21.1"
                "15wczfkr2r45slsljby12ymf2hij8wi5b104ghck9byjnwmsm1qs"))

(define rust-jni-0.22.4
  (crate-source "jni" "0.22.4"
                "161lza8gz071h22pgyqyx4n91ixd691z2dbb1pq2g97k5i49mzay"))

(define rust-jni-macros-0.22.4
  (crate-source "jni-macros" "0.22.4"
                "18v02mcn5c7mb2yw6r930xg6ynsn7hwkxv8z2kdhn3qprjn0j0d0"))

(define rust-jni-sys-0.3.1
  (crate-source "jni-sys" "0.3.1"
                "0n1j8fbz081w1igfrpc79n6vgm7h3ik34nziy5fjgq5nz7hm59j1"))

(define rust-jni-sys-0.4.1
  (crate-source "jni-sys" "0.4.1"
                "1wlahx6f2zhczdjqyn8mk7kshb8x5vsd927sn3lvw41rrf47ldy6"))

(define rust-jni-sys-macros-0.4.1
  (crate-source "jni-sys-macros" "0.4.1"
                "0r32gbabrak15a7p487765b5wc0jcna2yv88mk6m1zjqyi1bkh1q"))

(define rust-jobserver-0.1.35
  (crate-source "jobserver" "0.1.35"
                "1crwgbb0wjph42ni4hqryjxlv4vlr0hyk81g76id9fpa56ysq00w"))

(define rust-jpeg-decoder-0.3.2
  (crate-source "jpeg-decoder" "0.3.2"
                "01qs04rnackrc5xhw7w9difn2h3pqsdbhgdz7nqn9gklicfhz080"
                #:snippet '(delete-file-recursively "benches")))

(define rust-jpeg-encoder-0.6.1
  (crate-source "jpeg-encoder" "0.6.1"
                "07xhmypkhy5h2pp2hfh31iaalvk4s36di22l959qy1jmmh8xjm5l"))

(define rust-js-sys-0.3.106
  (crate-source "js-sys" "0.3.106"
                "1icwmpjw54lb7vg5926k5y4y5jbiih0zxhwgjwnzn475v90xk0vq"))

(define rust-kasuari-0.4.12
  (crate-source "kasuari" "0.4.12"
                "1688q59qh1mxa28k00lnddn73mh3jcdmj3yrc7l99k23c5yhbrdx"))

(define rust-khronos-api-3.1.0
  (crate-source "khronos_api" "3.1.0"
                "1p0xj5mlbagqyvvnv8wmv3cr7l9y1m153888pxqwg3vk3mg5inz2"))

(define rust-khronos-egl-6.0.0
  (crate-source "khronos-egl" "6.0.0"
                "0xnzdx0n1bil06xmh8i1x6dbxvk7kd2m70bbm6nw1qzc43r1vbka"))

(define rust-kurbo-0.13.1
  (crate-source "kurbo" "0.13.1"
                "1qjhhjgwr9admlz6r1s7kp38dl8nbd95abhryrnr4av55z1xyq2b"))

(define rust-lab-0.11.0
  (crate-source "lab" "0.11.0"
                "13ymsn5cwl5i9pmp5mfmbap7q688dcp9a17q82crkvb784yifdmz"))

(define rust-lazy-static-1.5.1
  (crate-source "lazy_static" "1.5.1"
                "1yqaqmp510xw2ldpw88mx9b5s5qj8flb4rw0wd9ks1zpk9j0z1r0"))

(define rust-libc-0.2.191
  (crate-source "libc" "0.2.191"
                "02i4j7pjh129y92rijaia4576131fa2xjsii1dc3c1fnlv4qgkb5"))

(define rust-libloading-0.8.9
  (crate-source "libloading" "0.8.9"
                "0mfwxwjwi2cf0plxcd685yxzavlslz7xirss3b9cbrzyk4hv1i6p"
                #:snippet '(delete-file-recursively "tests")))

(define rust-libm-0.2.16
  (crate-source "libm" "0.2.16"
                "10brh0a3qjmbzkr5mf5xqi887nhs5y9layvnki89ykz9xb1wxlmn"))

(define rust-libredox-0.1.25
  (crate-source "libredox" "0.1.25"
                "078pc91l1c1w9hbzi7m4ph5qjnk4i2zgsqhg4hx80yh7yv591zv1"))

(define rust-libwebp-sys-0.9.6
  (crate-source "libwebp-sys" "0.9.6"
                "0cv7hxzh9p66q5c4ay30bvffh0y66abwmr2nliscwrbigkgk1kal"
                #:snippet
                '(begin
                   (delete-file-recursively "tests")
                   ;; Remove bundled C sources.
                   (delete-file-recursively "vendor")
                   ;; Remove the original build.rs which builds bundled code.
                   (delete-file "build.rs")
                   ;; Replace it with a simple linker hint to use system libwebp.
                   (with-output-to-file "build.rs"
                     (lambda _
                       (format #t "fn main() {~@
                        println!(\"cargo:rustc-link-lib=webp\");~@
                        }~%"))))))

(define rust-line-clipping-0.3.8
  (crate-source "line-clipping" "0.3.8"
                "0pjgrq705wmyyx9i5k015x05hrlj44lpdalc388ssi3w0cfijlp7"))

(define rust-linebender-resource-handle-0.1.1
  (crate-source "linebender_resource_handle" "0.1.1"
                "1x34mrmqan0m3m9xf2iy6vpkcx6vwiiyzm2g3ixqdi56rimzz9fl"))

(define rust-linux-raw-sys-0.12.1
  (crate-source "linux-raw-sys" "0.12.1"
                "0lwasljrqxjjfk9l2j8lyib1babh2qjlnhylqzl01nihw14nk9ij"))

(define rust-linux-raw-sys-0.4.15
  (crate-source "linux-raw-sys" "0.4.15"
                "1aq7r2g7786hyxhv40spzf2nhag5xbw2axxc1k8z5k1dsgdm4v6j"))

(define rust-litemap-0.8.3
  (crate-source "litemap" "0.8.3"
                "1bpgpj87560hmckh3875fbahpmfxbk4g8pzns84h3ykf3nfx3na7"))

(define rust-litrs-1.0.0
  (crate-source "litrs" "1.0.0"
                "14p0kzzkavnngvybl88nvfwv031cc2qx4vaxpfwsiifm8grdglqi"))

(define rust-lock-api-0.4.14
  (crate-source "lock_api" "0.4.14"
                "0rg9mhx7vdpajfxvdjmgmlyrn20ligzqvn8ifmaz7dc79gkrjhr2"))

(define rust-log-0.4.34
  (crate-source "log" "0.4.34"
                "1ihkzn0m33ab79fcl4mkb04n5iwqzbxzyw7l7hazqkffaqzbvy7r"))

(define rust-lru-0.18.5
  (crate-source "lru" "0.18.5"
                "1dc9gxqi3rqv1zpphix7f62454zbsijnrdq26y766kj78y4c36pg"))

(define rust-lzma-rust2-0.15.8
  (crate-source "lzma-rust2" "0.15.8"
                "06d6pg9d6jxkybskls6r9mfkgixglrqdsb62b2ydfnwfj7wmf3z2"))

(define rust-mac-address-1.2.0
  (crate-source "mac_address" "1.2.0"
                "06pbqk1hqiraavi2wxc9gxj1g73bbm7af7ccf6sx79g9kc5barxk"))

(define rust-mach2-0.6.0
  (crate-source "mach2" "0.6.0"
                "0asmmmvsvf9ipn2jszazhhlrqv8qgcglwdh0n3r470pna70hirns"))

(define rust-maplit-1.0.2
  (crate-source "maplit" "1.0.2"
                "07b5kjnhrrmfhgqm9wprjw8adx6i225lqp49gasgqg74lahnabiy"))

(define rust-matchers-0.2.0
  (crate-source "matchers" "0.2.0"
                "1sasssspdj2vwcwmbq3ra18d3qniapkimfcbr47zmx6750m5llni"))

(define rust-matrixmultiply-0.3.11
  (crate-source "matrixmultiply" "0.3.11"
                "1izd5yczz4kmlvk99zyasfcvhbkby8fsa5rl0kkqdw2kflipqq1z"))

(define rust-memchr-2.8.3
  (crate-source "memchr" "2.8.3"
                "161xa63ipfanf8v3nb82xd5hqgydv55nzw59wyngqbz6alfaz2yg"))

(define rust-memmap2-0.9.11
  (crate-source "memmap2" "0.9.11"
                "1h4qnzgarnn488ljjpg9ns5y4bw0sq0xv0fj0iqywagjnz8rw8fi"))

(define rust-memmem-0.1.1
  (crate-source "memmem" "0.1.1"
                "05ccifqgxdfxk6yls41ljabcccsz3jz6549l1h3cwi17kr494jm6"))

(define rust-memoffset-0.9.1
  (crate-source "memoffset" "0.9.1"
                "12i17wh9a9plx869g7j4whf62xw68k5zd4k0k5nh6ys5mszid028"))

(define rust-metrics-0.24.6
  (crate-source "metrics" "0.24.6"
                "1qlz0f9w9f2g2qi57mr1djrava3k95ln7qlx27rzx24yyzlhwmc9"))

(define rust-minijinja-3.1.0
  (crate-source "minijinja" "3.1.0"
                "1r2izn3mhfmqsrivibhs8jznpd13pb46wpypnjmwqkm80ckfp7jh"))

(define rust-minimal-lexical-0.2.1
  (crate-source "minimal-lexical" "0.2.1"
                "16ppc5g84aijpri4jzv14rvcnslvlpphbszc7zzp6vfkddf4qdb8"))

(define rust-miniz-oxide-0.8.9
  (crate-source "miniz_oxide" "0.8.9"
                "05k3pdg8bjjzayq3rf0qhpirq9k37pxnasfn4arbs17phqn6m9qz"))

(define rust-miniz-oxide-0.9.1
  (crate-source "miniz_oxide" "0.9.1"
                "0k2bgjzk2sbsynpsv4wizwxbqp6vs7g08y5anbkrh3l6a15bqgxn"))

(define rust-mio-1.2.3
  (crate-source "mio" "1.2.3"
                "1n5ryp7j5fga38z7php5yy9k7ia24rp6cl9gm27zwar6khz4862b"))

(define rust-moxcms-0.8.1
  (crate-source "moxcms" "0.8.1"
                "0jz4fd5f7pdn1rngqc96lxriqjkym1lswdhdbjr037s8p9ac31dv"))

(define rust-multiversion-no-op-1.0.0
  (crate-source "multiversion_no_op" "1.0.0"
                "03d2k7xk7vky38q48h08miw4jca34ymckggnrqggn60vlddvagvl"))

(define rust-munge-0.4.7
  (crate-source "munge" "0.4.7"
                "032sj47l2174dirkjkhi18x92wlgdqdld4b4l5n9bfly4lgl05sy"))

(define rust-munge-macro-0.4.7
  (crate-source "munge_macro" "0.4.7"
                "0cgrm4q8a6qm0802d08pacbv2mpcq4c47hrxc3avannlrdfg4s25"))

(define rust-naga-30.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-naga-types-30.0.1
  (crate-source "naga-types" "30.0.1"
                "0jcdfqnw4ds5jp69kwydl6plp131h13g9kym7j3n4kvgibszn2jr"))

(define rust-native-tls-0.2.18
  (crate-source "native-tls" "0.2.18"
                "1wmv0g5p6jwyyslyw88w5fv9kc9qvjd1hi2d4sfl4qm19vhh0ma6"))

(define rust-ndarray-0.17.2
  (crate-source "ndarray" "0.17.2"
                "0bbmybr5x36yln5y09s6ijndlca59fr3p0khj1p4lsvs9a0q002j"))

(define rust-ndk-0.9.0
  (crate-source "ndk" "0.9.0"
                "1m32zpmi5w1pf3j47k6k5fw395dc7aj8d0mdpsv53lqkprxjxx63"))

(define rust-ndk-context-0.1.1
  (crate-source "ndk-context" "0.1.1"
                "12sai3dqsblsvfd1l1zab0z6xsnlha3xsfl7kagdnmj3an3jvc17"))

(define rust-ndk-sys-0.6.0+11769913
  (crate-source "ndk-sys" "0.6.0+11769913"
                "0wx8r6pji20if4xs04g73gxl98nmjrfc73z0v6w1ypv6a4qdlv7f"))

(define rust-nix-0.29.0
  (crate-source "nix" "0.29.0"
                "0ikvn7s9r2lrfdm3mx1h7nbfjvcc6s9vxdzw7j5xfkd2qdnp9qki"
                #:snippet '(delete-file-recursively "test")))

(define rust-nix-0.30.1
  (crate-source "nix" "0.30.1"
                "1dixahq9hk191g0c2ydc0h1ppxj0xw536y6rl63vlnp06lx3ylkl"))

(define rust-nix-0.31.3
  (crate-source "nix" "0.31.3"
                "0gbwnjfny9rq9hl5bz4ry520n9rnfknna4bg88n66f7zx3yx486g"))

(define rust-nom-7.1.3
  (crate-source "nom" "7.1.3"
                "0jha9901wxam390jcf5pfa0qqfrgh8li787jx2ip0yk5b8y9hwyj"))

(define rust-nom-8.0.0
  (crate-source "nom" "8.0.0"
                "01cl5xng9d0gxf26h39m0l8lprgpa00fcc75ps1yzgbib1vn35yz"))

(define rust-nom-language-0.1.0
  (crate-source "nom-language" "0.1.0"
                "0abbzawam1nh75igvyn1vh5pgxgzm0wqj2y9jbpxmzhv8mdvrqid"))

(define rust-nonmax-0.5.5
  (crate-source "nonmax" "0.5.5"
                "0lfvyfz4falgmc9g1cbfi2wkys9wka2nfmdyga87zikf636ml2k1"))

(define rust-nu-ansi-term-0.50.3
  (crate-source "nu-ansi-term" "0.50.3"
                "1ra088d885lbd21q1bxgpqdlk1zlndblmarn948jz2a40xsbjmvr"))

(define rust-num-bigint-0.4.8
  (crate-source "num-bigint" "0.4.8"
                "0ry3xjal8f5xhdinani268ci13h14mf7j4w0y1gflfzhw3knk7n8"))

(define rust-num-bigint-0.5.1
  (crate-source "num-bigint" "0.5.1"
                "1h77ycws79m3j1s68jq5pvaiifi9z4b76cjhwqw042m8q05q5rwk"))

(define rust-num-complex-0.4.6
  (crate-source "num-complex" "0.4.6"
                "15cla16mnw12xzf5g041nxbjjm9m85hdgadd5dl5d0b30w9qmy3k"))

(define rust-num-conv-0.2.2
  (crate-source "num-conv" "0.2.2"
                "0hg4f9bwmy7cwpxdkm165dmkfc8jhkkayci234jsmi5ssb33j5sj"))

(define rust-num-derive-0.4.2
  (crate-source "num-derive" "0.4.2"
                "00p2am9ma8jgd2v6xpsz621wc7wbn1yqi71g15gc3h67m7qmafgd"))

(define rust-num-enum-0.7.6
  (crate-source "num_enum" "0.7.6"
                "09kg0c2y08npdv0c9dbm4m9a9wz8w2qaiqqxl4gj3v22hj1wl2sx"))

(define rust-num-enum-derive-0.7.6
  (crate-source "num_enum_derive" "0.7.6"
                "1y0x9z49s27vdas6mglqbv02sgkdmbr8ns2kwspzrp2ra81rh2b8"))

(define rust-num-integer-0.1.47
  (crate-source "num-integer" "0.1.47"
                "02z1p3azy6p10n99skrab4a6hhfd4amf2i9gm8sxqd1p9dfxkqkw"))

(define rust-num-rational-0.4.2
  (crate-source "num-rational" "0.4.2"
                "093qndy02817vpgcqjnj139im3jl7vkq4h68kykdqqh577d18ggq"))

(define rust-num-threads-0.1.7
  (crate-source "num_threads" "0.1.7"
                "1ngajbmhrgyhzrlc4d5ga9ych1vrfcvfsiqz6zv0h2dpr2wrhwsw"))

(define rust-num-traits-0.2.19
  (crate-source "num-traits" "0.2.19"
                "0h984rhdkkqd4ny9cif7y2azl3xdfb7768hb9irhpsch4q3gq787"))

(define rust-objc-sys-0.3.5
  (crate-source "objc-sys" "0.3.5"
                "0423gry7s3rmz8s3pzzm1zy5mdjif75g6dbzc2lf2z0c77fipffd"))

(define rust-objc2-0.5.3
  (crate-source "objc2" "0.5.3"
                "02zxgk9dyd7m0cncsi9chmlf203rw069pyldd3vpq7cgmw54km8r"))

(define rust-objc2-0.6.5
  (crate-source "objc2" "0.6.5"
                "1y41g7xhc3idzymsgr5vh414xzl43jp5cs39ayaaxpv78yyrp108"))

(define rust-objc2-app-kit-0.2.2
  (crate-source "objc2-app-kit" "0.2.2"
                "1zqyi5l1bm26j1bgmac9783ah36m5kcrxlqp5carglnpwgcrms74"))

(define rust-objc2-app-kit-0.3.2
  (crate-source "objc2-app-kit" "0.3.2"
                "132ijwni8lsi8phq7wnmialkxp46zx998fns3zq5np0ya1mr77nl"))

(define rust-objc2-audio-toolbox-0.3.2
  (crate-source "objc2-audio-toolbox" "0.3.2"
                "024vny0nxb93ihdk97q1zrbpism4i8xa7flsnycn678jj4d50j39"))

(define rust-objc2-av-foundation-0.3.2
  (crate-source "objc2-av-foundation" "0.3.2"
                "1h5nhjipihjgr88baqid7s5g13kbcry3h0l3vcc0mpy9r8zy72j7"))

(define rust-objc2-avf-audio-0.3.2
  (crate-source "objc2-avf-audio" "0.3.2"
                "1glh82g1yi74hwxy2d60hyllqhys6xcw8r80n2fykn7f3l1q18qk"))

(define rust-objc2-cloud-kit-0.2.2
  (crate-source "objc2-cloud-kit" "0.2.2"
                "02dhjvmcq8c2bwj31jx423jygif1scs9f0lmlab0ayhw75b3ppbl"))

(define rust-objc2-cloud-kit-0.3.2
  (crate-source "objc2-cloud-kit" "0.3.2"
                "0714xrydi9wvh25s2110sjfpx9mv4xs9p4ys71q8fhxvh3c79bbk"))

(define rust-objc2-contacts-0.2.2
  (crate-source "objc2-contacts" "0.2.2"
                "12a8m927xrrxa54xhqhqnkkl1a6l07pyrpnqfk9jz09kkh755zx5"))

(define rust-objc2-core-audio-0.3.2
  (crate-source "objc2-core-audio" "0.3.2"
                "1cn3d7cni2ngr18j14s4xfin3h4gqq3k2kshr3vzbgqdigmbrvp1"))

(define rust-objc2-core-audio-types-0.3.2
  (crate-source "objc2-core-audio-types" "0.3.2"
                "075xj0j67n59m6v7pa0d556l06imicg9kcj24siz832a4zng52as"))

(define rust-objc2-core-data-0.2.2
  (crate-source "objc2-core-data" "0.2.2"
                "1vvk8zjylfjjj04dzawydmqqz5ajvdkhf22cnb07ihbiw14vyzv1"))

(define rust-objc2-core-data-0.3.2
  (crate-source "objc2-core-data" "0.3.2"
                "1ylqsa6hpma7k4090pkil8b7c0i8dcxnh46zwhnfidgv7rjjlh0b"))

(define rust-objc2-core-foundation-0.3.2
  (crate-source "objc2-core-foundation" "0.3.2"
                "0dnmg7606n4zifyjw4ff554xvjmi256cs8fpgpdmr91gckc0s61a"))

(define rust-objc2-core-graphics-0.3.2
  (crate-source "objc2-core-graphics" "0.3.2"
                "01x8413pxq0m5rwidlaczni8v5cz9dc3xqzq8l9zlpl9cv8cj8p0"))

(define rust-objc2-core-image-0.2.2
  (crate-source "objc2-core-image" "0.2.2"
                "102csfb82zi2sbzliwsfd589ckz0gysf7y6434c9zj97lmihj9jm"))

(define rust-objc2-core-image-0.3.2
  (crate-source "objc2-core-image" "0.3.2"
                "01phi7cx2k32a8x45qr0y1623l2b8gg764c6isgj15rbinrn7mg5"))

(define rust-objc2-core-location-0.2.2
  (crate-source "objc2-core-location" "0.2.2"
                "10apgsrigqryvi4rcc0f6yfjflvrl83f4bi5hkr48ck89vizw300"))

(define rust-objc2-core-media-0.3.2
  (crate-source "objc2-core-media" "0.3.2"
                "07gkxp5cdyfih8s9s59jylqlxsrba7kvwzyfkzfiayhnc1l5gv05"))

(define rust-objc2-core-text-0.3.2
  (crate-source "objc2-core-text" "0.3.2"
                "0bfrzqxhgh4y1imk1bb9g0v28g0frigls6hnc942npfj93xhvphc"))

(define rust-objc2-core-video-0.3.2
  (crate-source "objc2-core-video" "0.3.2"
                "19j1a7f863gh30nq03w70x1js3f3vdg3wp4azllky8vkvzqwl9fl"))

(define rust-objc2-encode-4.1.0
  (crate-source "objc2-encode" "4.1.0"
                "0cqckp4cpf68mxyc2zgnazj8klv0z395nsgbafa61cjgsyyan9gg"))

(define rust-objc2-foundation-0.2.2
  (crate-source "objc2-foundation" "0.2.2"
                "1a6mi77jsig7950vmx9ydvsxaighzdiglk5d229k569pvajkirhf"))

(define rust-objc2-foundation-0.3.2
  (crate-source "objc2-foundation" "0.3.2"
                "0wijkxzzvw2xkzssds3fj8279cbykz2rz9agxf6qh7y2agpsvq73"))

(define rust-objc2-io-surface-0.3.2
  (crate-source "objc2-io-surface" "0.3.2"
                "07fqx4fmwydf2arrc4xs4awv7zyzzxh60fyqdfmrpm9n148qh1qq"))

(define rust-objc2-link-presentation-0.2.2
  (crate-source "objc2-link-presentation" "0.2.2"
                "160k4qh00yrx57dabn3hzas4r98kmk9bc0qsy1jvwday3irax8d1"))

(define rust-objc2-metal-0.2.2
  (crate-source "objc2-metal" "0.2.2"
                "1mmdga66qpxrcfq3gxxhysfx3zg1hpx4z886liv3j0pnfq9bl36x"))

(define rust-objc2-metal-0.3.2
  (crate-source "objc2-metal" "0.3.2"
                "1527q158b8kagmdzlmvg782s5m7h15j62x1d2ps0ml0hd9vmy4m0"))

(define rust-objc2-quartz-core-0.2.2
  (crate-source "objc2-quartz-core" "0.2.2"
                "0ynw8819c36l11rim8n0yzk0fskbzrgaqayscyqi8swhzxxywaz4"))

(define rust-objc2-quartz-core-0.3.2
  (crate-source "objc2-quartz-core" "0.3.2"
                "07vzaf6y1lk7zygkgvpp23mm19ipdm9yq8af22gvywdkaa23bhcn"))

(define rust-objc2-symbols-0.2.2
  (crate-source "objc2-symbols" "0.2.2"
                "1p04hjkxan18g2b7h9n2n8xxsvazapv2h6mfmmdk06zc7pz4ws0a"))

(define rust-objc2-ui-kit-0.2.2
  (crate-source "objc2-ui-kit" "0.2.2"
                "0vrb5r8z658l8c19bx78qks8c5hg956544yirf8npk90idwldfxq"))

(define rust-objc2-uniform-type-identifiers-0.2.2
  (crate-source "objc2-uniform-type-identifiers" "0.2.2"
                "1ziv4wkbxcaw015ypg0q49ycl7m14l3x56mpq2k1rznv92bmzyj4"))

(define rust-objc2-user-notifications-0.2.2
  (crate-source "objc2-user-notifications" "0.2.2"
                "1cscv2w3vxzaslz101ddv0z9ycrrs4ayikk4my4qd3im8bvcpkvn"))

(define rust-object-0.37.3
  (crate-source "object" "0.37.3"
                "1zikiy9xhk6lfx1dn2gn2pxbnfpmlkn0byd7ib1n720x0cgj0xpz"))

(define rust-object-0.39.1
  (crate-source "object" "0.39.1"
                "16vkcaamik55jd9f04g73hvgsm5w636gb4w06x3nafvsih4nqnif"))

(define rust-once-cell-1.21.4
  (crate-source "once_cell" "1.21.4"
                "0l1v676wf71kjg2khch4dphwh1jp3291ffiymr2mvy1kxd5kwz4z"))

(define rust-once-cell-polyfill-1.70.2
  (crate-source "once_cell_polyfill" "1.70.2"
                "1zmla628f0sk3fhjdjqzgxhalr2xrfna958s632z65bjsfv8ljrq"))

(define rust-openssl-0.10.81
  (crate-source "openssl" "0.10.81"
                "0ibsv2ppsjrp62jqyzprhay9vczk1bw9xvdr3h4h7fxsy0kkm0kp"
                #:snippet '(delete-file-recursively "test")))

(define rust-openssl-macros-0.1.1
  (crate-source "openssl-macros" "0.1.1"
                "173xxvfc63rr5ybwqwylsir0vq6xsj4kxiv4hmg4c3vscdmncj59"))

(define rust-openssl-probe-0.2.1
  (crate-source "openssl-probe" "0.2.1"
                "1gpwpb7smfhkscwvbri8xzbab39wcnby1jgz1s49vf1aqgsdx1vw"))

(define rust-openssl-sys-0.9.117
  (crate-source "openssl-sys" "0.9.117"
                "159nf6jsqnmsynkh6gjzx088q1ifll7v88sss8qdk363n9mpwzml"
                #:snippet
                #~(begin
                    ;; Remove dependency on boringssl and vendor openssl source.
                    (substitute* "Cargo.toml.orig"
                      (("vendored = .*") "vendored = []\n")
                      ((".*bssl.*") "")
                      ((".*openssl-src.*") "")
                      ;; Allow any version of bindgen.
                      (("(bindgen = \\{ version =) \".*\"," _ bindgen)
                       (string-append bindgen "\"*\",")))
                    (copy-file "Cargo.toml.orig" "Cargo.toml"))))

(define rust-option-ext-0.2.0
  (crate-source "option-ext" "0.2.0"
                "0zbf7cx8ib99frnlanpyikm1bx8qn8x602sw1n7bg6p9x94lyx04"))

(define rust-opuscule-0.2.2
  (crate-source "opuscule" "0.2.2"
                "0b26sjncg175c3mh8mipcrj0hcz7nqj160i4413878fa9awjg221"))

(define rust-orbclient-0.3.55
  (crate-source "orbclient" "0.3.55"
                "0iqps9qnyyhzbmb321r90dr8ql7jqbpm13bnf7in16pa4vskkwsx"))

(define rust-ordered-float-4.6.0
  (crate-source "ordered-float" "4.6.0"
                "0ldrcgilsiijd141vw51fbkziqmh5fpllil3ydhirjm67wdixdvv"))

(define rust-ordered-stream-0.2.0
  (crate-source "ordered-stream" "0.2.0"
                "0l0xxp697q7wiix1gnfn66xsss7fdhfivl2k7bvpjs4i3lgb18ls"))

(define rust-ort-2.0.0-rc.12
  (crate-source "ort" "2.0.0-rc.12"
                "0cziicgnxvrmfzqycs18slf8shvq6jqh9fgsp3zlb9r47prkmpnp"))

(define rust-ort-sys-2.0.0-rc.12
  (crate-source "ort-sys" "2.0.0-rc.12"
                "140y7jggiiii3m0rxp8amq4im03ynynqykslb95vnvwb3b99gd6p"))

(define rust-os-pipe-1.2.3
  (crate-source "os_pipe" "1.2.3"
                "0rqrvm7fdp790b4ks3kcdzsgkz2528xrn3vxc9l4nf1inj2ax3vx"))

(define rust-owned-ttf-parser-0.25.1
  (crate-source "owned_ttf_parser" "0.25.1"
                "0fsqzcbc4sq8qhkmc3rgcfg1xg389nmhlxvmvi6h38dca680x0in"))

(define rust-owo-colors-4.4.0
  (crate-source "owo-colors" "4.4.0"
                "1n59zda1s3q2md3i9gpv3vq51ssm6jfyzc8313n804mflss5pi0k"))

(define rust-oxc-allocator-0.156.0
  (crate-source "oxc_allocator" "0.156.0"
                "03ysffhixwqplzljbrz0b3jp9qm8z7glj6hi8fkrs3664wwcmshi"))

(define rust-oxc-ast-0.156.0
  (crate-source "oxc_ast" "0.156.0"
                "0chnpr4bix2vcrf4yb8a7zr5py323l5zxxw5192wksbvx78bws2z"))

(define rust-oxc-ast-macros-0.156.0
  (crate-source "oxc_ast_macros" "0.156.0"
                "0xqvlwzlcpsyn32k19i6xr1acpl5mixvi6xjlgjh38i34g0bvy4l"))

(define rust-oxc-ast-visit-0.156.0
  (crate-source "oxc_ast_visit" "0.156.0"
                "03z4qpsq4vix945789p9qvk5ijqk0h729q1947z22lhd6ik36n6v"))

(define rust-oxc-data-structures-0.156.0
  (crate-source "oxc_data_structures" "0.156.0"
                "15d7ph4k5jplnlrs7kid19wxm05c9ralsjzvsd76bl9pkf18x3hx"))

(define rust-oxc-diagnostics-0.156.0
  (crate-source "oxc_diagnostics" "0.156.0"
                "1qkvpiwrd6s77nnx3w5i515j9vr17rfkhzp4pnp35l9ma866jgs3"))

(define rust-oxc-ecmascript-0.156.0
  (crate-source "oxc_ecmascript" "0.156.0"
                "0arwwcx1mz2hd1cr5xf78hidy6if846mvzg00fwssm8hylly3rm3"))

(define rust-oxc-estree-0.156.0
  (crate-source "oxc_estree" "0.156.0"
                "0ffmnc4yrihsfksxh14q803gwn7nw26q6rrf9xmnfvs30fqql3nj"))

(define rust-oxc-index-5.0.0
  (crate-source "oxc_index" "5.0.0"
                "0vi9nqkj6qrgch85p1r5gf0hsdxfsiw7vk0sll4ljx63wsz8860r"))

(define rust-oxc-parser-0.156.0
  (crate-source "oxc_parser" "0.156.0"
                "182kpzvk1cv2wpdiafcfh19v9d5vaqkgdk7pxh3w52b604inygdk"))

(define rust-oxc-regular-expression-0.156.0
  (crate-source "oxc_regular_expression" "0.156.0"
                "0s3l6iajsbsh6a92h6nfac3myhn6m96jxd5r6nfw30a6i4wv81fi"))

(define rust-oxc-span-0.156.0
  (crate-source "oxc_span" "0.156.0"
                "00nhxrlfin22i9c6zndm5jn77dl390xv0jpa7258wncg4zb8hacq"))

(define rust-oxc-str-0.156.0
  (crate-source "oxc_str" "0.156.0"
                "13yj6378i7jw146k520y9ilsjrs0frdmn1mpblwqmz7q2mlnq2rw"))

(define rust-oxc-syntax-0.156.0
  (crate-source "oxc_syntax" "0.156.0"
                "08qrzxj40rlrzs5macnav9wyx60y4pnzmanf6qva8j1xnjr4prph"))

(define rust-palette-0.7.7
  (crate-source "palette" "0.7.7"
                "0r7wf2529m3whivv49l56dc040nwngqaa1ng7nzjlz9l1mcdivnx"))

(define rust-palette-derive-0.7.7
  (crate-source "palette_derive" "0.7.7"
                "1gjn5sh46pz4wcpyb7pnw9vz9429pwdwyk4rps0rswcv50h70lw8"))

(define rust-palette-math-0.7.7
  (crate-source "palette_math" "0.7.7"
                "04mgvcld8krwgnfpwc4c8gyddv6jxawwaig3n1gk6r4djm1b2vkf"))

(define rust-parking-2.2.1
  (crate-source "parking" "2.2.1"
                "1fnfgmzkfpjd69v4j9x737b1k8pnn054bvzcn5dm3pkgq595d3gk"))

(define rust-parking-lot-0.12.5
  (crate-source "parking_lot" "0.12.5"
                "06jsqh9aqmc94j2rlm8gpccilqm6bskbd67zf6ypfc0f4m9p91ck"))

(define rust-parking-lot-core-0.9.12
  (crate-source "parking_lot_core" "0.9.12"
                "1hb4rggy70fwa1w9nb0svbyflzdc69h047482v2z3sx2hmcnh896"))

(define rust-parlance-0.1.1
  (crate-source "parlance" "0.1.1"
                "0vki3kq2r5bxjl05cqxvma522q9667ifrb3q8xwqwk2mf2a2l1vk"))

(define rust-parley-0.12.0
  (crate-source "parley" "0.12.0"
                "1kn60shi61k7w6x4yglic4xj3bw3a0i6ph3dfb9v7w1p2w60rgb1"))

(define rust-parley-data-0.12.0
  (crate-source "parley_data" "0.12.0"
                "0jsy5vwqxflkksyk5hmm1cpdvgbpm5i0vph77d58zk7n13w66fy4"))

(define rust-parley-emoji-0.12.0
  (crate-source "parley_emoji" "0.12.0"
                "1lqf1w1gll6d1zxk10kkiigmzfzk1vwr95q8s9y1lryp2bcq4i4w"))

(define rust-parley-engine-0.12.0.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-pastey-0.2.3
  (crate-source "pastey" "0.2.3"
                "1d1mk45ma9w54ppws8x096q96qhqirxmj9j3hchj7fmi1087zrif"))

(define rust-pem-rfc7468-1.0.0
  (crate-source "pem-rfc7468" "1.0.0"
                "1nck8ig71axy21lsick2f9vcw7329mlx2hs88d382wz7w0im8c56"
                #:snippet '(delete-file-recursively "tests")))

(define rust-percent-encoding-2.3.2
  (crate-source "percent-encoding" "2.3.2"
                "083jv1ai930azvawz2khv7w73xh8mnylk7i578cifndjn5y64kwv"))

(define rust-pest-2.9.2
  (crate-source "pest" "2.9.2"
                "1a11k95dyrpfrn2ql5lprdh4k31k4hksg83w67vfdlps62iarls5"))

(define rust-pest-derive-2.9.2
  (crate-source "pest_derive" "2.9.2"
                "1ky22vlsbqha1jhx5l31d95gm8l54va38b9zmmr2wjicgxan0jr8"))

(define rust-pest-generator-2.9.2
  (crate-source "pest_generator" "2.9.2"
                "029igkh6nsw62bn4325gkjm5c3lf4bjqbkv8jblrwc0ml441z78x"))

(define rust-pest-meta-2.9.2
  (crate-source "pest_meta" "2.9.2"
                "1jxd8gbm328lsl3m0z2b1pq9ri60h4f7122i189k5jpwkwdbm4zd"))

(define rust-petgraph-0.8.3
  (crate-source "petgraph" "0.8.3"
                "0mblnaqbx1y20h5y7pz6y11hk9jjk6k87lsmn7jxaq3hm67ba0c7"
                #:snippet '(delete-file-recursively "assets")))

(define rust-phf-0.11.3
  (crate-source "phf" "0.11.3"
                "0y6hxp1d48rx2434wgi5g8j1pr8s5jja29ha2b65435fh057imhz"))

(define rust-phf-0.13.1
  (crate-source "phf" "0.13.1"
                "1pzswx5gdglgjgp4azyzwyr4gh031r0kcnpqq6jblga72z3jsmn1"))

(define rust-phf-0.14.0
  (crate-source "phf" "0.14.0"
                "1xm2nbg5c59b5wvvv4v3sd3sknrlg2z17bkzk440p2090dw7h0q1"))

(define rust-phf-codegen-0.11.3
  (crate-source "phf_codegen" "0.11.3"
                "0si1n6zr93kzjs3wah04ikw8z6npsr39jw4dam8yi9czg2609y5f"))

(define rust-phf-codegen-0.13.1
  (crate-source "phf_codegen" "0.13.1"
                "1qfnsl2hiny0yg4lwn888xla5iwccszgxnx8dhbwl6s2h2fpzaj9"))

(define rust-phf-generator-0.11.3
  (crate-source "phf_generator" "0.11.3"
                "0gc4np7s91ynrgw73s2i7iakhb4lzdv1gcyx7yhlc0n214a2701w"))

(define rust-phf-generator-0.13.1
  (crate-source "phf_generator" "0.13.1"
                "0dwpp11l41dy9mag4phkyyvhpf66lwbp79q3ik44wmhyfqxcwnhk"))

(define rust-phf-generator-0.14.0
  (crate-source "phf_generator" "0.14.0"
                "003i8qw6ghkcvs6bmxdhnq1a1kmpwbciakazjsybx8fmb44jxdmf"))

(define rust-phf-macros-0.11.3
  (crate-source "phf_macros" "0.11.3"
                "05kjfbyb439344rhmlzzw0f9bwk9fp95mmw56zs7yfn1552c0jpq"))

(define rust-phf-macros-0.13.1
  (crate-source "phf_macros" "0.13.1"
                "1vv9h8pr7xh18sigpvq1hxc8q9nmjmv6gdpqsp65krxiahmh6bw1"))

(define rust-phf-macros-0.14.0
  (crate-source "phf_macros" "0.14.0"
                "11g0wm4xric3nf9b9czpign7svk94ik0qq6s61vd496l4v5d1a2z"))

(define rust-phf-shared-0.11.3
  (crate-source "phf_shared" "0.11.3"
                "1rallyvh28jqd9i916gk5gk2igdmzlgvv5q0l3xbf3m6y8pbrsk7"))

(define rust-phf-shared-0.13.1
  (crate-source "phf_shared" "0.13.1"
                "0rpjchnswm0x5l4mz9xqfpw0j4w68sjvyqrdrv13h7lqqmmyyzz5"))

(define rust-phf-shared-0.14.0
  (crate-source "phf_shared" "0.14.0"
                "12dalcsaq83pfydhq81195aal0ld9vdx3swz6kk9ncfrw8kr1zf6"))

(define rust-pico-args-0.5.0
  (crate-source "pico-args" "0.5.0"
                "05d30pvxd6zlnkg2i3ilr5a70v3f3z2in18m67z25vinmykngqav"))

(define rust-pin-project-1.1.13
  (crate-source "pin-project" "1.1.13"
                "09091qp946lpmjz4yp0xil1r5v4hgc91fi19dg5csayhdqrv4ri4"))

(define rust-pin-project-internal-1.1.13
  (crate-source "pin-project-internal" "1.1.13"
                "12rzlh07i1sdgrvzj6wgkka5bjqyvbfsl8knq6qi7g16m7q9aqy9"))

(define rust-pin-project-lite-0.2.17
  (crate-source "pin-project-lite" "0.2.17"
                "1kfmwvs271si96zay4mm8887v5khw0c27jc9srw1a75ykvgj54x8"))

(define rust-piper-0.2.5
  (crate-source "piper" "0.2.5"
                "1hd3j94mw5dwc457gs9ssb2r5b9iipywndf5srqx7pj38jd4fdf8"))

(define rust-pkcs8-0.10.2
  (crate-source "pkcs8" "0.10.2"
                "1dx7w21gvn07azszgqd3ryjhyphsrjrmq5mmz1fbxkj5g0vv4l7r"
                #:snippet '(delete-file-recursively "tests")))

(define rust-pkg-config-0.3.34
  (crate-source "pkg-config" "0.3.34"
                "0j05h08nzg0q8rf6lzw7nry0b7kn7x97vc9n4hwrl52fqzxn9d7n"))

(define rust-plain-0.2.3
  (crate-source "plain" "0.2.3"
                "19n1xbxb4wa7w891268bzf6cbwq4qvdb86bik1z129qb0xnnnndl"))

(define rust-png-0.18.1
  (crate-source "png" "0.18.1"
                "0qca282xp8a6d7mikxrwji3f52mjn4vnqxz2v9iz5adj665rnxk0"))

(define rust-polling-3.11.0
  (crate-source "polling" "3.11.0"
                "0622qfbxi3gb0ly2c99n3xawp878fkrd1sl83hjdhisx11cly3jx"))

(define rust-pollster-1.0.1
  (crate-source "pollster" "1.0.1"
                "0dl39wiizpbj5qdbnaz1v8gil0da7jgwfmv7bf3n550wks4maqxw"))

(define rust-polycool-0.4.0
  (crate-source "polycool" "0.4.0"
                "19m52bzlr779l2ci8vpqp9qxyrlfaq4h5m5cbkvxanpb17f6snah"))

(define rust-portable-atomic-1.15.0
  (crate-source "portable-atomic" "1.15.0"
                "11csag858ndk5w4yz17h91vy53ynh67r2903gwwdn2cnilzbdj05"))

(define rust-portable-atomic-util-0.2.8
  (crate-source "portable-atomic-util" "0.2.8"
                "059729m166s1ccvqfyj6lv0wz5kr4qh6yb2gphf3mk5yyfvkxaqh"))

(define rust-potential-utf-0.1.6
  (crate-source "potential_utf" "0.1.6"
                "0qbndl2fpphq7mph41m11vaixs05xrh1s451wxlgap4fdnybjgnq"))

(define rust-powerfmt-0.2.0
  (crate-source "powerfmt" "0.2.0"
                "14ckj2xdpkhv3h6l5sdmb9f1d57z8hbfpdldjc2vl5givq2y77j3"))

(define rust-presser-0.3.1
  (crate-source "presser" "0.3.1"
                "1ykvqx861sjmhkdh540aafqba7i7li7gqgwrcczy6v56i9m8xkz8"))

(define rust-primal-check-0.3.4
  (crate-source "primal-check" "0.3.4"
                "025xnak4rhkwa4h970bjb3cvp2k853wviyr84n8gjfhy65dqj3fw"))

(define rust-proc-macro-crate-3.5.0
  (crate-source "proc-macro-crate" "3.5.0"
                "0kv1g1d1zjwxlgcaba2qlshzyy32j03xic8rskqlcr5mnblsfyz6"))

(define rust-proc-macro2-1.0.107
  (crate-source "proc-macro2" "1.0.107"
                "1nb6ly8kp65f724kj73ippc7lvydss24sm2vagk6qpklpg4pwplq"))

(define rust-procwatch-0.1.0.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-profiling-1.0.18
  (crate-source "profiling" "1.0.18"
                "1xdwlvxlgy99nn1dra7arzinkc8lbqljvcwpq70m7g16lda5wn9x"))

(define rust-prost-0.14.6
  (crate-source "prost" "0.14.6"
                "1d18a8nhwip7v3fbx9190p5xlq8zrxifwsjr50xan1yrs5lvbw1y"))

(define rust-prost-derive-0.14.6
  (crate-source "prost-derive" "0.14.6"
                "03fp19322vf89xs6f50pidi2kahhp3x3b4ldkdr2zyjr6i1cbn8s"))

(define rust-psm-0.1.32
  (crate-source "psm" "0.1.32"
                "08m67yndaikwq8kviipphi50lfb25ph7j3gp4w3rffz6k52h7kad"
                #:snippet '(delete-file "src/arch/wasm32.o")))

(define rust-ptr-meta-0.3.2
  (crate-source "ptr_meta" "0.3.2"
                "1h0cyxzaw3m9mj0gr6d59p7mxwkn3cwgg3k2x3dir4lcp4bahgbl"))

(define rust-ptr-meta-derive-0.3.2
  (crate-source "ptr_meta_derive" "0.3.2"
                "1l6b3zzdc6r8acwr2aqwx9l22i8b898rsz3svgadb1gi6ajrr38w"))

(define rust-pxfm-0.1.30
  (crate-source "pxfm" "0.1.30"
                "1slrnbxd0nc96sny6x50ss1sm9ci0gig0fp1w8mw0pkgm5prapfm"))

(define rust-quick-error-2.0.1
  (crate-source "quick-error" "2.0.1"
                "18z6r2rcjvvf8cn92xjhm2qc3jpd1ljvcbf12zv0k9p565gmb4x9"))

(define rust-quick-xml-0.41.0
  (crate-source "quick-xml" "0.41.0"
                "1h9y8zry34r3mxfd5vqfj50vvvzvri4kzbx5d657jkqjalg4aq76"))

(define rust-quote-1.0.47
  (crate-source "quote" "1.0.47"
                "00ch0yyzvv6s671ik0kcsbw8nigdaj2g3fr61kcahwx48aqlvgqz"))

(define rust-r-efi-5.3.0
  (crate-source "r-efi" "5.3.0"
                "03sbfm3g7myvzyylff6qaxk4z6fy76yv860yy66jiswc2m6b7kb9"))

(define rust-r-efi-6.0.0
  (crate-source "r-efi" "6.0.0"
                "1gyrl2k5fyzj9k7kchg2n296z5881lg7070msabid09asp3wkp7q"))

(define rust-rancor-0.1.3
  (crate-source "rancor" "0.1.3"
                "0wi5gplf0v6hvcv23g1m4cx2kdikdnn9qg9pdzb5bnzws1148lwv"))

(define rust-rand-0.10.4
  (crate-source "rand" "0.10.4"
                "04cv998yj3apwm1hcizych49yl6bhbzc613g8s8aavkyqrvs4vwg"))

(define rust-rand-0.8.8
  (crate-source "rand" "0.8.8"
                "0k3d9psya5icpiylff1w1wjbnc3q4pb1953n1iw7gbr61ggcfn70"))

(define rust-rand-core-0.10.1
  (crate-source "rand_core" "0.10.1"
                "0s9wiacxrr100icl7i41308gcj85nlcclrc5jx1jd6p10dhigf33"))

(define rust-rand-core-0.6.4
  (crate-source "rand_core" "0.6.4"
                "0b4j2v4cb5krak1pv6kakv4sz6xcwbrmy2zckc32hsigbrwy82zc"))

(define rust-rand-distr-0.6.0
  (crate-source "rand_distr" "0.6.0"
                "1n61c943yzpwxkirxmvagnwj5fwyyh1kq9a59pg2kwfc0ckiqhsd"))

(define rust-range-alloc-0.1.5
  (crate-source "range-alloc" "0.1.5"
                "020xrpn0qaabkxg49wpi0hgy92d8ikji55cyancphnmfi6bl2ifa"))

(define rust-rapidhash-4.5.1
  (crate-source "rapidhash" "4.5.1"
                "17jqb1mrdg8vb79ma8gxa21vg21spb47szjvspl5is3c0f5fg9sx"))

(define rust-ratatui-0.30.2
  (crate-source "ratatui" "0.30.2"
                "0zfmk50bl3ahjjq0z55h5rmx5njrvks20p80lb9cl6sy5h5blx1j"))

(define rust-ratatui-core-0.1.2
  (crate-source "ratatui-core" "0.1.2"
                "1727mqrvy80hmg5nbf0dwh68rrlnmsi76mqzkn08mqn86g27bcfb"))

(define rust-ratatui-crossterm-0.1.2
  (crate-source "ratatui-crossterm" "0.1.2"
                "1w59rh1xdvd133yxnqskxcjnf9lp2j3b8h6y4cy21a76n2iq8xan"))

(define rust-ratatui-macros-0.7.2
  (crate-source "ratatui-macros" "0.7.2"
                "056q80hzmwamv511xfygzcw0rq97hh3ypq389lza963lma6wczgd"))

(define rust-ratatui-termina-0.1.0
  (crate-source "ratatui-termina" "0.1.0"
                "1hj35knwflynqim7sxdbaarqda0f51m3hbnrb6kmgw36kqnr3gy0"))

(define rust-ratatui-termwiz-0.1.2
  (crate-source "ratatui-termwiz" "0.1.2"
                "0xz95i63n7nafpsk6jbm56h65w5dwd7j4x6bsra40x5ph01kxw7s"))

(define rust-ratatui-widgets-0.3.2
  (crate-source "ratatui-widgets" "0.3.2"
                "1l87cjanipc1bzwza1mywfn23wbzfrh3pnbpc8vwlc4irjdx3qv6"))

(define rust-raw-window-handle-0.6.2
  (crate-source "raw-window-handle" "0.6.2"
                "0ff5c648hncwx7hm2a8fqgqlbvbl4xawb6v3xxv9wkpjyrr5arr0"))

(define rust-raw-window-metal-1.1.0
  (crate-source "raw-window-metal" "1.1.0"
                "0dg1ghsngiwhp0g42hls9h8zipblw0q76g112j9ca7azb92i7lj0"))

(define rust-rawpointer-0.2.1
  (crate-source "rawpointer" "0.2.1"
                "1qy1qvj17yh957vhffnq6agq0brvylw27xgks171qrah75wmg8v0"))

(define rust-rayon-1.12.0
  (crate-source "rayon" "1.12.0"
                "0vcj63xgnk72c30vdrak7dhl53snnaqv9x2faf1d94hzg1kb2fgv"))

(define rust-rayon-core-1.13.0
  (crate-source "rayon-core" "1.13.0"
                "14dbr0sq83a6lf1rfjq5xdpk5r6zgzvmzs5j6110vlv2007qpq92"))

(define rust-read-fonts-0.41.0
  (crate-source "read-fonts" "0.41.0"
                "02c7q458gz6cfsyryiss5w6xp0k8dl2n4l1gncjrhidg9mkpssh4"))

(define rust-realfft-3.5.0
  (crate-source "realfft" "3.5.0"
                "0xw6xbb02kkk7rhp8xh7pa6q5wzvy7llcb1l2s8hi7drvn7k68gq"))

(define rust-redox-syscall-0.4.1
  (crate-source "redox_syscall" "0.4.1"
                "1aiifyz5dnybfvkk4cdab9p2kmphag1yad6iknc7aszlxxldf8j7"))

(define rust-redox-syscall-0.5.18
  (crate-source "redox_syscall" "0.5.18"
                "0b9n38zsxylql36vybw18if68yc9jczxmbyzdwyhb9sifmag4azd"))

(define rust-redox-syscall-0.9.5
  (crate-source "redox_syscall" "0.9.5"
                "1zb8g34sfgrbvja7lgay2isggkj461qf86mdchawn7ml8mc8f32q"))

(define rust-redox-users-0.5.3
  (crate-source "redox_users" "0.5.3"
                "1h4g0g0zlyvqf40kf420812bcw5g9gqvjrqc9cly2yhszz06bp30"))

(define rust-ref-cast-1.0.27
  (crate-source "ref-cast" "1.0.27"
                "1hv5sf0j7b65gz2g57c3wp0fzr5r3807dywf6fap455lwjs0yi3y"))

(define rust-ref-cast-impl-1.0.27
  (crate-source "ref-cast-impl" "1.0.27"
                "0fnzgkvddgl9xs3884x5ypi9rd0dgc1p5vd1k4b74lw49ybdiv4j"))

(define rust-regex-1.13.1
  (crate-source "regex" "1.13.1"
                "1391a0a4100ik8cp7l577p3ip3haqq03rd9c5vdr7vcfdixj687h"))

(define rust-regex-automata-0.4.18
  (crate-source "regex-automata" "0.4.18"
                "1cml0rm0ssqfkibh9nh3gy4b6hbsbicj1rihpwf2a4v4nawm71dd"))

(define rust-regex-syntax-0.8.11
  (crate-source "regex-syntax" "0.8.11"
                "1m25h5q2wp976fb9gc3dsc9l99svcvd5cri8lncb51c46ydgzxnn"))

(define rust-relative-path-2.0.3
  (crate-source "relative-path" "2.0.3"
                "0s7bjbxvxa8pwn7rkj84pggni8bbbbnfbadwm02cm6vf5il0lm1q"))

(define rust-rend-0.5.4
  (crate-source "rend" "0.5.4"
                "0h322w0nak1s3jwprm6i0sdn2bj1520xc47y0qa8fvpr0w3sffv6"))

(define rust-renderdoc-sys-1.1.0
  (crate-source "renderdoc-sys" "1.1.0"
                "0cj8zjs7k0gvchcx3jhpg8r9bbqy8b1hsgbz0flcq2ydn12hmcqr"))

(define rust-resvg-0.50.0
  (crate-source "resvg" "0.50.0"
                "037sa69gmd6g58mv7pbg3795bdvz719sz50mfapci9gq9hl4pfvp"))

(define rust-rfd-0.17.2
  (crate-source "rfd" "0.17.2"
                "0802ahz8x97a0yyryavd3payf4gwibydwz9mzzhk8sn1f6nzxni0"))

(define rust-rgb-0.8.53
  (crate-source "rgb" "0.8.53"
                "1i0c55whln68zs6f5qqrkbg1mzai0p3qk1mwkwzdgr9i3dw4pcs7"))

(define rust-rkyv-0.8.18
  (crate-source "rkyv" "0.8.18"
                "16fkq8jyzckzjm10cv6wa5yab5vxgd7ra1hlmda085yany9n0xyr"
                #:snippet '(delete-file-recursively "tests")))

(define rust-rkyv-derive-0.8.18
  (crate-source "rkyv_derive" "0.8.18"
                "0vmhkfnz6b7dn1qzckqjdy39fg525salhinn8jfq7pf799hfy98w"))

(define rust-rmcp-3.5.1
  (crate-source "rmcp" "3.5.1"
                "0l1k46h2yp616pvkp5d2zz8a1825wqbar5v1w35h80xy9j026l5b"))

(define rust-rmcp-macros-3.5.1
  (crate-source "rmcp-macros" "3.5.1"
                "0h1bhkz2jdfyp7jpbfcc4xg1z8hblgpwwjqicfx5c203023lknm1"))

(define rust-rodio-0.23.0
  (crate-source "rodio" "0.23.0"
                "0f8z84yvk8xqlrbp5dnvkqskicca95p51m8mkb2vl654bh5fxqrn"))

(define rust-roxmltree-0.21.2
  (crate-source "roxmltree" "0.21.2"
                "01srvmbc48n5yp0c0hzvg8ahzmgs4n4h3qgyh6qhb55h529zb9wx"))

(define rust-rquickjs-0.14.0
  (crate-source "rquickjs" "0.14.0"
                "0kmkds7ik527sryxz3g9xq8jmsbddw0kvinpklcc8p2i5zvjp8m0"))

(define rust-rquickjs-core-0.14.0
  (crate-source "rquickjs-core" "0.14.0"
                "095z1dbpnax1b5ymzv2wnn7cx0na8wpyyb7kcvyfahym4jd9fmv6"))

(define rust-rquickjs-sys-0.14.0
  (crate-source "rquickjs-sys" "0.14.0"
                "08rlzqq9s78h64bskp7zzlysyvz10apbfv44bf8z0r5sxv873qnf"
                #:snippet
                ;; The bundled wasi-libc, including a prebuilt libc.a, is only
                ;; used for WebAssembly targets.  QuickJS-ng itself stays
                ;; bundled: the Rust bindings are generated for this revision,
                ;; and build.rs has no option to use an external library.
                '(delete-file-recursively "vendor/wasi-libc")))

(define rust-rubato-5.0.1
  (crate-source "rubato" "5.0.1"
                "0c09jvfyrn4bxzsys4i6j1ji4l7w6dbzmp7l48afqcjlkwdra7nc"))

(define rust-rune-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-accesskit-atspi-common-0.21.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-accesskit-macos-0.27.2.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-accesskit-unix-0.24.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-accesskit-windows-0.35.2.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-core-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-edit-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-gpu-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-headless-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-image-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-justify-0.1.0.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-kit-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-kit-core-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-knobs-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-media-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-motion-0.1.0.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-paint-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-present-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-preview-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-render-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-spell-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-staging-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-taffy-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-text-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-theme-opencode-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-tiny-skia-path-0.11.4.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rune-transfer-0.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-rustc-demangle-0.1.28
  (crate-source "rustc-demangle" "0.1.28"
                "1sr083jamg89zcxmchia1pdn584smsy2r32kk9q30a5vm3zmcjxp"))

(define rust-rustc-hash-1.1.0
  (crate-source "rustc-hash" "1.1.0"
                "1qkc5khrmv5pqi5l5ca9p5nl5hs742cagrndhbrlk3dhlrx3zm08"))

(define rust-rustc-hash-2.1.3
  (crate-source "rustc-hash" "2.1.3"
                "0bbla578m87qmf3yr55q49l97gxn7z0ha1dwqlnvwwc58ad7y7kb"))

(define rust-rustc-version-0.4.1
  (crate-source "rustc_version" "0.4.1"
                "14lvdsmr5si5qbqzrajgb6vfn69k0sfygrvfvr2mps26xwi3mjyg"))

(define rust-rustfft-6.4.1
  (crate-source "rustfft" "6.4.1"
                "12fvi8naf08vc0c1lg3hfikcl4d6vcvh0s48iiwl27z9jfc5znr1"))

(define rust-rustix-0.38.44
  (crate-source "rustix" "0.38.44"
                "0m61v0h15lf5rrnbjhcb9306bgqrhskrqv7i1n0939dsw8dbrdgx"))

(define rust-rustix-1.1.6
  (crate-source "rustix" "1.1.6"
                "1ajqv2zxmfms30hhvp5bdzpixn5xqnz7s871vpa56h99wm16grz5"))

(define rust-rustls-pki-types-1.15.1
  (crate-source "rustls-pki-types" "1.15.1"
                "15hakk4pcvr5278cazgw9qf2r7gdg09rg5pivbyd3dbyih12aj9g"))

(define rust-rustversion-1.0.23
  (crate-source "rustversion" "1.0.23"
                "07z2a843fs80fawwflj9jwn49k9b0bd0dhhbvy0ar69vaxd72m6g"))

(define rust-ryu-1.0.23
  (crate-source "ryu" "1.0.23"
                "0zs70sg00l2fb9jwrf6cbkdyscjs53anrvai2hf7npyyfi5blx4p"))

(define rust-same-file-1.0.6
  (crate-source "same-file" "1.0.6"
                "00h5j1w87dmhnvbv9l8bic3y7xxsnjmssvifw2ayvgx9mb1ivz4k"))

(define rust-schannel-0.1.29
  (crate-source "schannel" "0.1.29"
                "0ffrzz5vf2s3gnzvphgb5gg8fqifvryl07qcf7q3x1scj3jbghci"))

(define rust-schemars-1.2.2
  (crate-source "schemars" "1.2.2"
                "0jng632s64njf9vghr3i1l4m15h4y85m5vhg7vkwdkdnjg978wk8"))

(define rust-schemars-derive-1.2.2
  (crate-source "schemars_derive" "1.2.2"
                "1fp2wkdk32nv66swy7k7pz7sxygn634snlppih5jzbs6ddqng36r"))

(define rust-scoped-tls-1.0.1
  (crate-source "scoped-tls" "1.0.1"
                "15524h04mafihcvfpgxd8f4bgc3k95aclz8grjkg9a0rxcvn9kz1"))

(define rust-scopeguard-1.2.0
  (crate-source "scopeguard" "1.2.0"
                "0jcz9sd47zlsgcnm1hdw0664krxwb5gczlif4qngj2aif8vky54l"))

(define rust-screencapturekit-11.0.0
  (crate-source "screencapturekit" "11.0.0"
                "0zlnk0lncz40r1d1x15svd2psgmwsz4hfr3ky56d4hkdj9hj06zy"))

(define rust-sctk-adwaita-0.10.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-security-framework-3.7.0
  (crate-source "security-framework" "3.7.0"
                "07fd0j29j8yczb3hd430vwz784lx9knb5xwbvqna1nbkbivvrx5p"))

(define rust-security-framework-sys-2.17.0
  (crate-source "security-framework-sys" "2.17.0"
                "1qr0w0y9iwvmv3hwg653q1igngnc5b74xcf0679cbv23z0fnkqkc"))

(define rust-semver-1.0.28
  (crate-source "semver" "1.0.28"
                "1kaimrpy876bcgi8bfj0qqfxk77zm9iz2zhn1hp9hj685z854y4a"))

(define rust-seq-macro-0.3.6
  (crate-source "seq-macro" "0.3.6"
                "1k4sshn0x2i6a9g97sy5jl7ghlqgmmh3n76aj3rrjwxy1x0i3iqv"))

(define rust-serde-1.0.229
  (crate-source "serde" "1.0.229"
                "1fp04fq4a79bpm61xz1zy0pbz4kpc7d771zii1k3inmszq55jj21"))

(define rust-serde-core-1.0.229
  (crate-source "serde_core" "1.0.229"
                "0j1ajiha76h3nmd976il9li6975k121xa7jb39ws8n0yqp4s5p37"))

(define rust-serde-derive-1.0.229
  (crate-source "serde_derive" "1.0.229"
                "0j4k63i7h1bikxwz2c89ig0hrwbnl9mz1czn85xx99x5cc9dg9g7"))

(define rust-serde-derive-internals-0.30.0
  (crate-source "serde_derive_internals" "0.30.0"
                "1gd9n45na7n79nr54ghfl79rygkbzw2ybk3wyr6nlp83rry16lpq"))

(define rust-serde-json-1.0.151
  (crate-source "serde_json" "1.0.151"
                "051zww7lvpw147vvwss1ng6w587qyrkzg75fvj08q2dfrmgbahf8"))

(define rust-serde-path-to-error-0.1.20
  (crate-source "serde_path_to_error" "0.1.20"
                "0mxls44p2ycmnxh03zpnlxxygq42w61ws7ir7r0ba6rp5s1gza8h"))

(define rust-serde-repr-0.1.21
  (crate-source "serde_repr" "0.1.21"
                "01l987ghc17h1y9cf9xbzmcs77575mbrjf4ca2h70g15vqlicfwd"))

(define rust-serde-spanned-1.1.1
  (crate-source "serde_spanned" "1.1.1"
                "09jzk7i6wihn3d8i3wi4j4n98ghi93c3b8m8k64nxq0ijn3vaqk6"))

(define rust-sha2-0.10.9
  (crate-source "sha2" "0.10.9"
                "10xjj843v31ghsksd9sl9y12qfc48157j1xpb8v1ml39jy0psl57"
                #:snippet '(delete-file-recursively "tests")))

(define rust-sha2-0.11.0
  (crate-source "sha2" "0.11.0"
                "1x15x22c5yf54ac0np5bfqnq5x0hdw4wqzpi48zwn94ma0bsfss4"
                #:snippet '(delete-file-recursively "tests")))

(define rust-sharded-slab-0.1.7
  (crate-source "sharded-slab" "0.1.7"
                "1xipjr4nqsgw34k7a2cgj9zaasl2ds6jwn89886kww93d32a637l"))

(define rust-shlex-2.0.1
  (crate-source "shlex" "2.0.1"
                "1fjsll1cd7d2bcpdij9kd6w62rpbc7qqzvydvs021vsmr1cxvypq"))

(define rust-signal-hook-0.3.18
  (crate-source "signal-hook" "0.3.18"
                "1qnnbq4g2vixfmlv28i1whkr0hikrf1bsc4xjy2aasj2yina30fq"))

(define rust-signal-hook-mio-0.2.5
  (crate-source "signal-hook-mio" "0.2.5"
                "1k20rr76ngvmzr6kskkl7dv8iyb84cbydpjbjk3mpcj0lykijnmp"))

(define rust-signal-hook-registry-1.4.8
  (crate-source "signal-hook-registry" "1.4.8"
                "06vc7pmnki6lmxar3z31gkyg9cw7py5x9g7px70gy2hil75nkny4"))

(define rust-signature-2.2.0
  (crate-source "signature" "2.2.0"
                "1pi9hd5vqfr3q3k49k37z06p7gs5si0in32qia4mmr1dancr6m3p"))

(define rust-simd-adler32-0.3.10
  (crate-source "simd-adler32" "0.3.10"
                "1sny4y2qa5mwyxx5x59ln2p02vsdh92004njlslnx98imjc9489s"))

(define rust-simd-cesu8-1.2.0
  (crate-source "simd_cesu8" "1.2.0"
                "0865mv3nmd35f1dccjcfj7dncjmmvvdij3j61z4131mz38jiw0qi"
                #:snippet '(delete-file-recursively "img")))

(define rust-simdutf8-0.1.5
  (crate-source "simdutf8" "0.1.5"
                "0vmpf7xaa0dnaikib5jlx6y4dxd3hxqz6l830qb079g7wcsgxag3"))

(define rust-simplecss-0.2.2
  (crate-source "simplecss" "0.2.2"
                "0v0kid7b2602kcka2x2xs9wwfjf8lnvpgpl8x287qg4wra1ni73s"))

(define rust-siphasher-1.0.4
  (crate-source "siphasher" "1.0.4"
                "0mn28y43123jdpskdn6r9wibmn066f7h30zkkqn88bd6hj8zxx1k"))

(define rust-skrifa-0.44.0
  (crate-source "skrifa" "0.44.0"
                "0s5a3fnyrxfv514vjjrn268lyhihmh5nb9fyv7cp4ghx5gbbg6l1"))

(define rust-slab-0.4.12
  (crate-source "slab" "0.4.12"
                "1xcwik6s6zbd3lf51kkrcicdq2j4c1fw0yjdai2apy9467i0sy8c"))

(define rust-slotmap-1.1.1
  (crate-source "slotmap" "1.1.1"
                "0f20xf53zaysx9ydzkwwqm6hsjyb8lj2j6amhg57iln3jcy8rmdx"))

(define rust-smallvec-1.16.2
  (crate-source "smallvec" "1.16.2"
                "13iai5hhwyp8z0pbn8r11q4j5956jaxhcbvvf2drm17f1q7myfgr"))

(define rust-smawk-0.3.3
  (crate-source "smawk" "0.3.3"
                "006id1vx7vv7vdnmj0ss5dla34ggymlavv9b5wb4vfws947zpqp8"))

(define rust-smithay-client-toolkit-0.19.2
  (crate-source "smithay-client-toolkit" "0.19.2"
                "05h05hg4dn3v6br5jbdbs5nalk076a64s7fn6i01nqzby2hxwmrl"))

(define rust-smol-str-0.2.2
  (crate-source "smol_str" "0.2.2"
                "1bfylqf2vnqaglw58930vpxm2rfzji5gjp15a2c0kh8aj6v8ylyx"))

(define rust-socket2-0.6.5
  (crate-source "socket2" "0.6.5"
                "1m7diygswpvlpvrxd6ap169nxgax014jr8220nqlr3bzyb3y5lf3"))

(define rust-socks-0.3.4
  (crate-source "socks" "0.3.4"
                "12ymihhib0zybm6n4mrvh39hj1dm0ya8mqnqdly63079kayxphzh"))

(define rust-spin-0.9.9
  (crate-source "spin" "0.9.9"
                "03psal0vh1xdxp7agphw09p7kf50v3bj1zshijq1s5bkdd7jcqrp"))

(define rust-spirv-0.4.0+sdk-1.4.341.0
  (crate-source "spirv" "0.4.0+sdk-1.4.341.0"
                "0kvlfqliwrrbdca9cpvwy43avimxkmzx4gjbmy34rn7b22liwmyr"))

(define rust-spki-0.7.3
  (crate-source "spki" "0.7.3"
                "17fj8k5fmx4w9mp27l970clrh5qa7r5sjdvbsln987xhb34dc7nr"
                #:snippet '(delete-file-recursively "tests")))

(define rust-stable-deref-trait-1.2.1
  (crate-source "stable_deref_trait" "1.2.1"
                "15h5h73ppqyhdhx6ywxfj88azmrpml9gl6zp3pwy2malqa6vxqkc"))

(define rust-stacker-0.1.25
  (crate-source "stacker" "0.1.25"
                "0rwrws4iyh8cay7pghzf2dy55pprwfn1vm805f5czfh6cza4jzvh"))

(define rust-static-assertions-1.1.0
  (crate-source "static_assertions" "1.1.0"
                "0gsl6xmw10gvn3zs1rv99laj5ig7ylffnh71f9l34js4nr4r7sx2"))

(define rust-strength-reduce-0.2.4
  (crate-source "strength_reduce" "0.2.4"
                "10jdq9dijjdkb20wg1dmwg447rnj37jbq0mwvbadvqi2gys5x2gy"))

(define rust-strict-num-0.1.1
  (crate-source "strict-num" "0.1.1"
                "0cb7l1vhb8zj90mzm8avlk815k40sql9515s865rqdrdfavvldv6"))

(define rust-string-interner-0.20.0
  (crate-source "string-interner" "0.20.0"
                "058bj5cqyl8garw4g6hbpjv0z8irscx3di674pcdipifksszjgdd"))

(define rust-strsim-0.11.1
  (crate-source "strsim" "0.11.1"
                "0kzvqlw8hxqb7y598w1s0hxlnmi84sg5vsipp3yg5na5d1rvba3x"))

(define rust-strum-0.28.0
  (crate-source "strum" "0.28.0"
                "1ggr0if083c1mz9w33hkdjsp0iqk2fz9n49bvb73knwihydxwa4n"))

(define rust-strum-macros-0.28.0
  (crate-source "strum_macros" "0.28.0"
                "0r7n6v5b3x85m52isyc8wq78irmr22g0hmj1xn3pbq8f4yhfx1db"))

(define rust-subtle-2.6.1
  (crate-source "subtle" "2.6.1"
                "14ijxaymghbl1p0wql9cib5zlwiina7kall6w7g89csprkgbvhhk"))

(define rust-svgtypes-0.16.2
  (crate-source "svgtypes" "0.16.2"
                "03hjj5rmv2n50xgnfsvhdxm2yc35rsqsq7wcc5q8qqz3jllv24lz"))

(define rust-symphonia-0.5.5
  (crate-source "symphonia" "0.5.5"
                "0fbhlmvf1m9rb5xdy057vzymvirmzx39gx4hl3x9p7d1630a8wsp"))

(define rust-symphonia-bundle-flac-0.5.5
  (crate-source "symphonia-bundle-flac" "0.5.5"
                "0xlrdil9prgbwds8j2rd0z8gy9i5h13ca459h2dmv8mfh3hna5f9"))

(define rust-symphonia-bundle-mp3-0.5.5
  (crate-source "symphonia-bundle-mp3" "0.5.5"
                "1vapgi7haxmi4fnf09rvc4z6q24136m5gsg3k73ymxbbnmmxswj8"))

(define rust-symphonia-codec-aac-0.5.5
  (crate-source "symphonia-codec-aac" "0.5.5"
                "1457ffg88inyb6x1s4cnid7icmbz9jjjj5wwhhb19246m92kh9jc"))

(define rust-symphonia-codec-alac-0.5.5
  (crate-source "symphonia-codec-alac" "0.5.5"
                "1awksgyngxk7hmr36swm60acdm8fa38xzj9l6skidb2295szl4w4"))

(define rust-symphonia-codec-pcm-0.5.5
  (crate-source "symphonia-codec-pcm" "0.5.5"
                "158x0g5v13qh1c4jyyrzd8kcz9rqim6cx4bwpqzash8mq0bdg2af"))

(define rust-symphonia-codec-vorbis-0.5.5
  (crate-source "symphonia-codec-vorbis" "0.5.5"
                "0wqwbnwb3ibwf14mx6irqm99bdap4950nxbjypz9zmlw61y869gh"))

(define rust-symphonia-core-0.5.5
  (crate-source "symphonia-core" "0.5.5"
                "1by293wrwb37as89fx8qzr1klvq6l5jw1pbyz1zvpxmpg57wq07a"))

(define rust-symphonia-format-caf-0.5.5
  (crate-source "symphonia-format-caf" "0.5.5"
                "15nhsgnj8pm2ig785qd7y4zxdq4jlpkh0k97pimnwsvb65wz7ymq"))

(define rust-symphonia-format-isomp4-0.5.5
  (crate-source "symphonia-format-isomp4" "0.5.5"
                "19g060n3hjrnzisrc9csq3v9hy6c30yrz3dcinpivy0ibmc3jdr4"))

(define rust-symphonia-format-mkv-0.5.5
  (crate-source "symphonia-format-mkv" "0.5.5"
                "1l22hydqk62bxvwxvislmag25n2hl2s52x9rdzmrp9235inphb8j"))

(define rust-symphonia-format-ogg-0.5.5
  (crate-source "symphonia-format-ogg" "0.5.5"
                "1jrrar1v3a2x7gkm3c5j35mfzywphg5093a2x25amlqygk35aj9b"))

(define rust-symphonia-format-riff-0.5.5
  (crate-source "symphonia-format-riff" "0.5.5"
                "0vx9247jsn9cjr0s3hay1ns04g77x831kn01hjvfz53x1vgw7my2"))

(define rust-symphonia-metadata-0.5.5
  (crate-source "symphonia-metadata" "0.5.5"
                "05kbkshrzqj83mlbkdwxkgkjzmhb3q99xm4rzid6xzlz5gs6yc1n"))

(define rust-symphonia-utils-xiph-0.5.5
  (crate-source "symphonia-utils-xiph" "0.5.5"
                "05lzmgxppqn647hmc1j9pgqsdqa2pxxcgvk8dd23i8wrnxdch9zf"))

(define rust-syn-1.0.109
  (crate-source "syn" "1.0.109"
                "0ds2if4600bd59wsv7jjgfkayfzy3hnazs394kz6zdkmna8l3dkj"))

(define rust-syn-2.0.119
  (crate-source "syn" "2.0.119"
                "15vjy620l91a3q4n4f4gzhnflmdr6pnm38v2m6cpk86i8av32a47"))

(define rust-syn-3.0.6
  (crate-source "syn" "3.0.6"
                "1vmw7s58rzrs926nv5m06x7qbgswm1aa9iw3s1bj5var47kyi4w5"))

(define rust-synstructure-0.14.0
  (crate-source "synstructure" "0.14.0"
                "00kzyz38xqvs7x1dn6rp64y0ckly4m7ywf3qk3qkgqfzs3nh85wh"))

(define rust-taffy-0.15.0
  (crate-source "taffy" "0.15.0"
                "1ah7fa4j46llsrx6pb91nyxx882maqlkf5x7jrnrh0w8gs48111w"))

(define rust-tar-0.4.46
  (crate-source "tar" "0.4.46"
                "0h68bc0y1nma3h2ypj28vxc84msjydlrj8rviqwphg00lvcj2qiz"))

(define rust-tempfile-3.27.0
  (crate-source "tempfile" "3.27.0"
                "1gblhnyfjsbg9wjg194n89wrzah7jy3yzgnyzhp56f3v9jd7wj9j"))

(define rust-termcolor-1.4.1
  (crate-source "termcolor" "1.4.1"
                "0mappjh3fj3p2nmrg4y7qv94rchwi9mzmgmfflr8p2awdj7lyy86"))

(define rust-termina-0.3.3
  (crate-source "termina" "0.3.3"
                "0km0c8zdpprqin2i1r9vr9nv362i519pzbz0vv6sad7yxy4shj4h"))

(define rust-terminfo-0.9.0
  (crate-source "terminfo" "0.9.0"
                "0qp6rrzkxcg08vjzsim2bw7mid3vi29mizrg70dzbycj0q7q3snl"
                #:snippet '(delete-file-recursively "tests")))

(define rust-termios-0.3.3
  (crate-source "termios" "0.3.3"
                "0sxcs0g00538jqh5xbdqakkzijadr8nj7zmip0c7jz3k83vmn721"))

(define rust-termwiz-0.23.3
  (crate-source "termwiz" "0.23.3"
                "1xzq6l7rx285ax57dz8gdh44kp1790x0knvfynmimgfc89rb6xj6"))

(define rust-textwrap-0.16.4
  (crate-source "textwrap" "0.16.4"
                "0jfdxds0k50c3cy5a2s31l37lzp55r0iw75ry9vsb05w79navkvf"))

(define rust-thiserror-1.0.69
  (crate-source "thiserror" "1.0.69"
                "0lizjay08agcr5hs9yfzzj6axs53a2rgx070a1dsi3jpkcrzbamn"))

(define rust-thiserror-2.0.21
  (crate-source "thiserror" "2.0.21"
                "17hq1lh5dyr3bkc7zzjrbrp4qgkvhc48kgq1n5fdxkindaw2rr89"))

(define rust-thiserror-impl-1.0.69
  (crate-source "thiserror-impl" "1.0.69"
                "1h84fmn2nai41cxbhk6pqf46bxqq1b344v8yz089w1chzi76rvjg"))

(define rust-thiserror-impl-2.0.21
  (crate-source "thiserror-impl" "2.0.21"
                "0945n8agp7kg6n6b35yyjb4g5xv2q22vrw15h6jj1nw76a99flgy"))

(define rust-thread-local-1.1.10
  (crate-source "thread_local" "1.1.10"
                "0w20g2pfdcp8pz3gds0bzksv6mxk802szca8qlr3701jdm69rn8s"))

(define rust-tiff-0.11.3
  (crate-source "tiff" "0.11.3"
                "0lmw68ic77sixk17r4rl2vsv00rqhja3yj2h9p5bcd9x6krylgxn"
                #:snippet '(delete-file-recursively "tests")))

(define rust-time-0.3.55
  (crate-source "time" "0.3.55"
                "0d6iyws47z50zlksf5m3cflxvjrcgfhjglhn112gmpahxjappf6d"))

(define rust-time-core-0.1.9
  (crate-source "time-core" "0.1.9"
                "028ix0ax7ixp1h1k5zsqwgw85w6y1q32irslma7ci6ddd5kr074y"))

(define rust-tiny-skia-0.11.4
  (crate-source "tiny-skia" "0.11.4"
                "1aq9gd4qh4418g8v08qzakqqggx8hl66qcianl3k5bjdsja37lc3"
                #:snippet '(delete-file-recursively "tests")))

(define rust-tiny-skia-0.12.0
  (crate-source "tiny-skia" "0.12.0"
                "1sliba6ghl038ig7r4wds7aq9v5x1swmdqxh1xipylpmm9gfxzs7"
                #:snippet '(delete-file-recursively "tests")))

(define rust-tiny-skia-path-0.11.4
  (crate-source "tiny-skia-path" "0.11.4"
                "14ywbdfakvacl6rxxmzbnycplaxpc6i2linh2yqk0sp8qb07z7lw"))

(define rust-tiny-skia-path-0.12.0
  (crate-source "tiny-skia-path" "0.12.0"
                "1fgfzl0mzf2vfcqk3817wxynhmvcza05jg2r0rysdk5c7xf3djpd"))

(define rust-tinystr-0.8.4
  (crate-source "tinystr" "0.8.4"
                "0hzncw8rgk4syla79qscfml46jm7ll1zdp7kdacc42cj8n8prqmi"))

(define rust-tinyvec-1.13.3
  (crate-source "tinyvec" "1.13.3"
                "1vphg4gnlpykjy5h4v7r8nl38ij4zr9qyh7qd34ddvwjyqaa6g7x"))

(define rust-tokio-1.54.1
  (crate-source "tokio" "1.54.1"
                "18wn0c3yvy6ld8yis0fw6rqkc4rwnmv5mav4fan6zljqa8jx6bxm"))

(define rust-tokio-macros-2.7.2
  (crate-source "tokio-macros" "2.7.2"
                "03kvy2r5gr4zccm4vdx8vvv3q69kbjc1b006rs11aibz74m3lxvq"))

(define rust-tokio-util-0.7.19
  (crate-source "tokio-util" "0.7.19"
                "0licqrhrawysjrsr0qw3cgzkkjph7090hlcqcm45aazmkg81aj29"))

(define rust-toml-1.1.6+spec-1.1.0
  (crate-source "toml" "1.1.6+spec-1.1.0"
                "0sj0g89pyrkm9g5zaaqsdlclr98xf1chvi8jv9qsn4897xa041lj"))

(define rust-toml-datetime-1.1.1+spec-1.1.0
  (crate-source "toml_datetime" "1.1.1+spec-1.1.0"
                "1mws2mkkf46l7inn77azhm0vdwxngv9vsbhbl0ah33p2c9gzcr9i"))

(define rust-toml-edit-0.25.15+spec-1.1.0
  (crate-source "toml_edit" "0.25.15+spec-1.1.0"
                "0556lgzcvgfy16b8sxskr391s6cbfwnb0r4h5i4k6qw5lnaflh0k"))

(define rust-toml-parser-1.1.3+spec-1.1.0
  (crate-source "toml_parser" "1.1.3+spec-1.1.0"
                "0mjdvihdkmjd4ykh574xgii71hpxw7ns7h4n4bisqpxrz4faqf0x"))

(define rust-toml-writer-1.1.2+spec-1.1.0
  (crate-source "toml_writer" "1.1.2+spec-1.1.0"
                "1lk6pqf9mac3v1x6282n6a66qx5b18c8f4a23bsd0nk658x3amkx"))

(define rust-tracing-0.1.44
  (crate-source "tracing" "0.1.44"
                "006ilqkg1lmfdh3xhg3z762izfwmxcvz0w7m4qx2qajbz9i1drv3"))

(define rust-tracing-attributes-0.1.31
  (crate-source "tracing-attributes" "0.1.31"
                "1np8d77shfvz0n7camx2bsf1qw0zg331lra0hxb4cdwnxjjwz43l"))

(define rust-tracing-core-0.1.36
  (crate-source "tracing-core" "0.1.36"
                "16mpbz6p8vd6j7sf925k9k8wzvm9vdfsjbynbmaxxyq6v7wwm5yv"))

(define rust-tracing-error-0.2.1
  (crate-source "tracing-error" "0.2.1"
                "1nzk6qcvhmxxy3lw1nj71anmfmvxlnk78l5lym1389vs1l1825cb"))

(define rust-tracing-log-0.2.0
  (crate-source "tracing-log" "0.2.0"
                "1hs77z026k730ij1a9dhahzrl0s073gfa2hm5p0fbl0b80gmz1gf"))

(define rust-tracing-subscriber-0.3.23
  (crate-source "tracing-subscriber" "0.3.23"
                "06fkr0qhggvrs861d7f74pn3i3a10h5jsp4n70jj9ys5b675fzyb"))

(define rust-tract-core-0.23.11
  (crate-source "tract-core" "0.23.11"
                "0i6rszv1bkdckrkhid6jdp4qy96iqk2gz34bjirmjf9l82nsk6c7"))

(define rust-tract-data-0.23.11
  (crate-source "tract-data" "0.23.11"
                "1j9rd7yk23j8s9j1ll0d8qdk65ca7xc8bhfqg8pb58f460r0013b"))

(define rust-tract-extra-0.23.11
  (crate-source "tract-extra" "0.23.11"
                "0bdd2cz13782ms0j26rqv0sc6wkan0d989hp5n5cm3736wyc1hkg"))

(define rust-tract-hir-0.23.11
  (crate-source "tract-hir" "0.23.11"
                "00n02021xn8fdh73px6wlk5p45lmxv5yhzxpbrb7qkmma24wgsq2"))

(define rust-tract-linalg-0.23.11
  (crate-source "tract-linalg" "0.23.11"
                "0wk9h112xr4y8m36gd1ckq4p15rjhkfjgl6c2wn6z6mn4y2pvlaz"))

(define rust-tract-nnef-0.23.11
  (crate-source "tract-nnef" "0.23.11"
                "12ddkiw0kq20rhgjv4zb2a83qa30dcznqrdsxhzj9n28y8bp3v7x"))

(define rust-tract-onnx-0.23.11
  (crate-source "tract-onnx" "0.23.11"
                "04s6r2gxf41dsja3clld3canw630wvffx1xjyk7l7z8bv34agfhn"))

(define rust-tract-onnx-opl-0.23.11
  (crate-source "tract-onnx-opl" "0.23.11"
                "1w3vhx9grkhsgr6sxkymdnwwn4c0nrkxql88c6mhafgnvalfdwlg"))

(define rust-transcribe-cpp-0.6.0.e5570b1 package:rust-transcribe-cpp-0.6.0.e5570b1)

(define rust-transcribe-cpp-sys-0.6.0.e5570b1 package:rust-transcribe-cpp-0.6.0.e5570b1)

(define rust-transcribe-cpp-types-0.6.0.e5570b1 package:rust-transcribe-cpp-0.6.0.e5570b1)

(define rust-transcribe-rs-0.3.11.e37c66b
  (origin
    (method git-fetch)
    (uri (git-reference
          (url "https://github.com/cjpais/transcribe-rs")
          (commit "e37c66b6df43af51fde8dec34f98a07aaf09564c")))
    (file-name (git-file-name "rust-transcribe-rs" "0.3.11.e37c66b"))
    (sha256 (base32 "0q9f8wcp98cqdyrwbz14k67pxplkr7idn2vpp2nb4zfb1nx654ih"))))

(define rust-transpose-0.2.3
  (crate-source "transpose" "0.2.3"
                "0zp74v7jrjg4jr654dncdj6hqvacicsywyhc62jawgxwhvnimmhs"))

(define rust-tree-magic-mini-3.2.2
  (crate-source "tree_magic_mini" "3.2.2"
                "19nm2hkspb8p4gxgk442b1hmbbh9l5fnf7w3nli6rfhw0s85nxmq"))

(define rust-ttf-parser-0.25.1
  (crate-source "ttf-parser" "0.25.1"
                "0cbgqglcwwjg3hirwq6xlza54w04mb5x02kf7zx4hrw50xmr1pyj"
                #:snippet '(for-each delete-file-recursively '("examples" "tests" "testing-tools"))))

(define rust-typeid-1.0.3
  (crate-source "typeid" "1.0.3"
                "0727ypay2p6mlw72gz3yxkqayzdmjckw46sxqpaj08v0b0r64zdw"))

(define rust-typenum-1.20.1
  (crate-source "typenum" "1.20.1"
                "086s9ly0906kw5yw41249fba97w5zfxf03pyfwdkffvcprqfixdn"))

(define rust-ucd-trie-0.1.7
  (crate-source "ucd-trie" "0.1.7"
                "0wc9p07sqwz320848i52nvyjvpsxkx3kv5bfbmm6s35809fdk5i8"))

(define rust-uds-windows-1.2.1
  (crate-source "uds_windows" "1.2.1"
                "0vidqwwfgn8wyzvbxiqil787b4wyqjia50zpdbbjqx7n8wlgpxpj"))

(define rust-unicode-id-start-1.5.0
  (crate-source "unicode-id-start" "1.5.0"
                "0r9p9216dnj52mdj7vmj4pg4whcxjwsi87iw4yj19s6akphd4988"))

(define rust-unicode-ident-1.0.26
  (crate-source "unicode-ident" "1.0.26"
                "0m3915ipi4zz7isncf5k1dz47ys0nq9j7l4l2n2rm03zaxwg8ifj"
                #:snippet '(delete-file-recursively "tests")))

(define rust-unicode-normalization-0.1.25
  (crate-source "unicode-normalization" "0.1.25"
                "1s76dcrxw7vs32yhpi0p074apdc3s7lak7809f3qvclwij3zdm2z"))

(define rust-unicode-segmentation-1.13.3
  (crate-source "unicode-segmentation" "1.13.3"
                "1a47zaq83p386r3baq4m018xd5q4q0grdg56i1x042dzn71x7xf6"))

(define rust-unicode-truncate-2.0.1
  (crate-source "unicode-truncate" "2.0.1"
                "19g9af5v0a8xaigqbs9hi9csxkg1fff07ycilvwfaqw64fhq1cqn"))

(define rust-unicode-width-0.2.2
  (crate-source "unicode-width" "0.2.2"
                "0m7jjzlcccw716dy9423xxh0clys8pfpllc5smvfxrzdf66h9b5l"))

(define rust-ureq-3.4.2
  (crate-source "ureq" "3.4.2"
                "1z6pmhf27s54f3sn2ja1rnqsrnbnjq2lr5xzpl5nwwmpx45w4yls"))

(define rust-ureq-proto-0.6.4
  (crate-source "ureq-proto" "0.6.4"
                "1gl32l71mdak562scwp66vpsjr894bbbvdk1ix2rwmnarird2vzq"))

(define rust-url-2.5.9
  (crate-source "url" "2.5.9"
                "06ivkcv3ljdrp34vlr8n2byyzk7m43q4r3g8ggqhwb5lgd0d437h"))

(define rust-usvg-0.50.0
  (crate-source "usvg" "0.50.0"
                "00l8r7cc90z78bfpfigiw2n3zw2bgv2iy6f3pc2pif9h8zq9df5x"))

(define rust-utf8-iter-1.0.4
  (crate-source "utf8_iter" "1.0.4"
                "1gmna9flnj8dbyd8ba17zigrp9c4c3zclngf5lnb5yvz1ri41hdn"))

(define rust-utf8-zero-0.8.1
  (crate-source "utf8-zero" "0.8.1"
                "0vjsmwd1k2wwlsn1phi7mrcjxn4bv8fzk24caxyaw2slr51s1h5q"))

(define rust-utf8parse-0.2.2
  (crate-source "utf8parse" "0.2.2"
                "088807qwjq46azicqwbhlmzwrbkz7l4hpw43sdkdyyk524vdxaq6"))

(define rust-uuid-1.26.1
  (crate-source "uuid" "1.26.1"
                "1kl5nb7r3gpmkc43d6nbayvzqhcp2grczk6c7bxv80b6x70xmxif"))

(define rust-valuable-0.1.1
  (crate-source "valuable" "0.1.1"
                "0r9srp55v7g27s5bg7a2m095fzckrcdca5maih6dy9bay6fflwxs"))

(define rust-vcpkg-0.2.15
  (crate-source "vcpkg" "0.2.15"
                "09i4nf5y8lig6xgj3f7fyrvzd3nlaw4znrihw8psidvv5yk4xkdc"
                #:snippet '(delete-file-recursively "test-data")))

(define rust-version-check-0.9.5
  (crate-source "version_check" "0.9.5"
                "0nhhi4i5x89gm911azqbn7avs9mdacw2i3vcz3cnmz3mv4rqz4hb"))

(define rust-visibility-0.1.1
  (crate-source "visibility" "0.1.1"
                "14dx30i16lsy09k30cl0lvjaw243lp4x3y722gldghd8nhsx2x6n"))

(define rust-vswhom-0.1.0
  (crate-source "vswhom" "0.1.0"
                "12v0fjjzxdc3y5c0lcwycfhphz7zf2s06hl5krwhawah0xzrp5xy"
                #:snippet '(delete-file "gh_rsa.enc")))

(define rust-vswhom-sys-0.1.3
  (crate-source "vswhom-sys" "0.1.3"
                "0l0i4fijapsybmfckfqh53yqxsg0bm5ikja6vz8ngw0zpm67w1pv"
                #:snippet '(delete-file "gh_rsa.enc")))

(define rust-vtparse-0.6.2
  (crate-source "vtparse" "0.6.2"
                "1l5yz9650zhkaffxn28cvfys7plcw2wd6drajyf41pshn37jm6vd"))

(define rust-walkdir-2.5.0
  (crate-source "walkdir" "2.5.0"
                "0jsy7a710qv8gld5957ybrnc07gavppp963gs32xk4ag8130jy99"
                #:snippet '(for-each delete-file-recursively '("compare" "src/tests"))))

(define rust-wasi-0.11.1+wasi-snapshot-preview1
  (crate-source "wasi" "0.11.1+wasi-snapshot-preview1"
                "0jx49r7nbkbhyfrfyhz0bm4817yrnxgd3jiwwwfv0zl439jyrwyc"))

(define rust-wasip2-1.0.4+wasi-0.2.12
  (crate-source "wasip2" "1.0.4+wasi-0.2.12"
                "11wl7lqwq4pbmlmzr6n7bwz0hzy1z6sxc4554bkmrr86w4vznzmn"))

(define rust-wasm-bindgen-0.2.129
  (crate-source "wasm-bindgen" "0.2.129"
                "02flhqld01jqb6vbfyx1gb8s78g1pnq2164daxad93y6mhrlzdcv"))

(define rust-wasm-bindgen-futures-0.4.79
  (crate-source "wasm-bindgen-futures" "0.4.79"
                "03k1wcg5j3wqk6vgy6gzcq868vsa9k81dlhqissfk0nrw96v7fiw"))

(define rust-wasm-bindgen-macro-0.2.129
  (crate-source "wasm-bindgen-macro" "0.2.129"
                "0dc5xq09sy1v9ns1fhb0cnyqz5p1wcjjvkdmxskj9qhnbg1x0a9f"))

(define rust-wasm-bindgen-macro-support-0.2.129
  (crate-source "wasm-bindgen-macro-support" "0.2.129"
                "1dx6w90f14avmhri7ss9lyz03060g6475r4axy3bm7biqf5ill3g"))

(define rust-wasm-bindgen-shared-0.2.129
  (crate-source "wasm-bindgen-shared" "0.2.129"
                "1ilmp5d3sl8lrq9djhcs90gk66yvk8mgwk4sfrvpvkd75b2wkw13"))

(define rust-wayland-backend-0.3.17
  (crate-source "wayland-backend" "0.3.17"
                "0y50cw56f09cdcsinbbl94naz91xf7iqaj87s4f7py6zmm71pa9q"))

(define rust-wayland-client-0.31.15
  (crate-source "wayland-client" "0.31.15"
                "0ww0d0r6rn2h0sn8ma1f7zvxj40l6930p07j044nvmqshq7nmhz3"))

(define rust-wayland-csd-frame-0.3.0
  (crate-source "wayland-csd-frame" "0.3.0"
                "0zjcmcqprfzx57hlm741n89ssp4sha5yh5cnmbk2agflvclm0p32"))

(define rust-wayland-cursor-0.31.14
  (crate-source "wayland-cursor" "0.31.14"
                "0kdk7xwj465idk54jf1f24024gdp63wyagca68a176xyh23x2lja"))

(define rust-wayland-protocols-0.32.13
  (crate-source "wayland-protocols" "0.32.13"
                "1dn4injzx1lnmacnhl3q60m743lvshxmmy0aabb2xaixvq9wil13"))

(define rust-wayland-protocols-plasma-0.3.12
  (crate-source "wayland-protocols-plasma" "0.3.12"
                "14adi3xgkldbih60705gshlq2lskds5chhsn3znk271cxgqqqv9b"))

(define rust-wayland-protocols-wlr-0.3.12
  (crate-source "wayland-protocols-wlr" "0.3.12"
                "0d424vn2hj27r4gjlshm6hy8fcqysr805jkqdjbwgmrng0pya17b"))

(define rust-wayland-scanner-0.31.11
  (crate-source "wayland-scanner" "0.31.11"
                "1h0al3271l2w124sxlh77s1kmjg0z24ns2mk1vbnfars3d3313ik"))

(define rust-wayland-sys-0.31.11
  (crate-source "wayland-sys" "0.31.11"
                "1gp3hlkxx13i55lyyi794vnw9a780z3skx0xhj71zr69xwzv5snq"))

(define rust-web-sys-0.3.106
  (crate-source "web-sys" "0.3.106"
                "195bd1m14w3hsw5fg3sr938mh7y4cb260d0sq6a6brffxjfin9l8"))

(define rust-web-time-1.1.0
  (crate-source "web-time" "1.1.0"
                "1fx05yqx83dhx628wb70fyy10yjfq1jpl20qfqhdkymi13rq0ras"))

(define rust-webp-0.3.1
  (crate-source "webp" "0.3.1"
                "1qbwyf404ac1x9y39z2qyysb0ppzj1mw90x5ysdsbb7lvrm4awf0"))

(define rust-webpki-root-certs-1.0.10
  (crate-source "webpki-root-certs" "1.0.10"
                "1jzy361hdpb4p7mbpmfnj2lvsj2kqxa5aqfry1xzbfnq7zkq1v2q"))

(define rust-weezl-0.1.12
  (crate-source "weezl" "0.1.12"
                "122a1dhha6cib5az4ihcqlh60ns2bi6rskdv875p94lbvj6wk2m2"))

(define rust-wezterm-bidi-0.2.3
  (crate-source "wezterm-bidi" "0.2.3"
                "1v7kwmnxfplv9kgdmamn6csbn2ag5xjr0y6gs797slk0alsnw2hc"))

(define rust-wezterm-blob-leases-0.1.1
  (crate-source "wezterm-blob-leases" "0.1.1"
                "1dwf8bm3cwdi37fandwbk7nsfhn9spv4wm0l86gf551xv7vaybb9"))

(define rust-wezterm-color-types-0.3.0
  (crate-source "wezterm-color-types" "0.3.0"
                "15j29f60p1dc0msx50x940niyv9d5zpynavpcc6jf44hbkrixs3x"))

(define rust-wezterm-dynamic-0.2.1
  (crate-source "wezterm-dynamic" "0.2.1"
                "1b6mrk09xxiz66dj3912kmiq8rl7dqig6rwminkfmmhg287bcajz"))

(define rust-wezterm-dynamic-derive-0.1.1
  (crate-source "wezterm-dynamic-derive" "0.1.1"
                "0nspip7gwzmfn66fbnbpa2yik2sb97nckzmgir25nr4wacnwzh26"))

(define rust-wezterm-input-types-0.1.0
  (crate-source "wezterm-input-types" "0.1.0"
                "0zp557014d458a69yqn9dxfy270b6kyfdiynr5p4algrb7aas4kh"))

(define rust-wgpu-30.0.1
  (crate-source "wgpu" "30.0.1"
                "17mbapmx4v6bknbc2w2vp2hv1fz2037896gddrkyicnm7pscsz2j"))

(define rust-wgpu-core-30.0.1
  (crate-source "wgpu-core" "30.0.1"
                "050z285mdj2qxbj5gmsbac9ng6ff7ipxbzf20fi0l9xnx7y1ih0l"))

(define rust-wgpu-core-deps-apple-30.0.1
  (crate-source "wgpu-core-deps-apple" "30.0.1"
                "0s3brp68wfhaa3rrv181zvkd88gyi4xw7hpcn409vls0k8qks7q6"))

(define rust-wgpu-core-deps-emscripten-30.0.2
  (crate-source "wgpu-core-deps-emscripten" "30.0.2"
                "1l856p539k0i54x2ky394lgsq4smcwz2kpwn9zffjni1pn9z1k2m"))

(define rust-wgpu-core-deps-windows-linux-android-30.0.1
  (crate-source "wgpu-core-deps-windows-linux-android" "30.0.1"
                "0kq0nrzik2kqv70kyzl3y70b5akc1ps73fz4kk5q3n7nsmgid1km"))

(define rust-wgpu-hal-30.0.1.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-wgpu-naga-bridge-30.0.1
  (crate-source "wgpu-naga-bridge" "30.0.1"
                "10f0ap8d4sg2is02li66crjkz0la8d0mhnlwzlmsddvv25rjxxnj"))

(define rust-wgpu-types-30.0.1
  (crate-source "wgpu-types" "30.0.1"
                "11lj4r0178s6b808vxyxxdf8ys24kl2qnl56g31b9gfvzgqxdnlr"))

(define rust-winapi-0.3.9
  (crate-source "winapi" "0.3.9"
                "06gl025x418lchw1wxj64ycr7gha83m44cjr5sarhynd9xkrm0sw"))

(define rust-winapi-i686-pc-windows-gnu-0.4.0
  (crate-source "winapi-i686-pc-windows-gnu" "0.4.0"
                "1dmpa6mvcvzz16zg6d5vrfy4bxgg541wxrcip7cnshi06v38ffxc"
                #:snippet '(delete-file-recursively "lib")))

(define rust-winapi-util-0.1.11
  (crate-source "winapi-util" "0.1.11"
                "08hdl7mkll7pz8whg869h58c1r9y7in0w0pk8fm24qc77k0b39y2"))

(define rust-winapi-x86-64-pc-windows-gnu-0.4.0
  (crate-source "winapi-x86_64-pc-windows-gnu" "0.4.0"
                "0gqq64czqb64kskjryj8isp62m2sgvx25yyj3kpc2myh85w24bki"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windowfunctions-0.1.1
  (crate-source "windowfunctions" "0.1.1"
                "0fjzvg128b4yznb2qs0c8hwdrkdqjw5j2w0bxv9cbdrkjdrqsqlh"))

(define rust-windows-0.61.3
  (crate-source "windows" "0.61.3"
                "14v8dln7i4ccskd8danzri22bkjkbmgzh284j3vaxhd4cykx7awv"))

(define rust-windows-0.62.2
  (crate-source "windows" "0.62.2"
                "10457l9ihrbw8j79z2v4plyjxkf6xvb5npd0lqwmkh702gpaszsj"))

(define rust-windows-aarch64-gnullvm-0.42.2
  (crate-source "windows_aarch64_gnullvm" "0.42.2"
                "1y4q0qmvl0lvp7syxvfykafvmwal5hrjb4fmv04bqs0bawc52yjr"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-aarch64-gnullvm-0.52.6
  (crate-source "windows_aarch64_gnullvm" "0.52.6"
                "1lrcq38cr2arvmz19v32qaggvj8bh1640mdm9c2fr877h0hn591j"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-aarch64-gnullvm-0.53.1
  (crate-source "windows_aarch64_gnullvm" "0.53.1"
                "0lqvdm510mka9w26vmga7hbkmrw9glzc90l4gya5qbxlm1pl3n59"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-aarch64-msvc-0.42.2
  (crate-source "windows_aarch64_msvc" "0.42.2"
                "0hsdikjl5sa1fva5qskpwlxzpc5q9l909fpl1w6yy1hglrj8i3p0"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-aarch64-msvc-0.52.6
  (crate-source "windows_aarch64_msvc" "0.52.6"
                "0sfl0nysnz32yyfh773hpi49b1q700ah6y7sacmjbqjjn5xjmv09"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-aarch64-msvc-0.53.1
  (crate-source "windows_aarch64_msvc" "0.53.1"
                "01jh2adlwx043rji888b22whx4bm8alrk3khjpik5xn20kl85mxr"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-collections-0.2.0
  (crate-source "windows-collections" "0.2.0"
                "1s65anr609qvsjga7w971p6iq964h87670dkfqfypnfgwnswxviv"))

(define rust-windows-collections-0.3.2
  (crate-source "windows-collections" "0.3.2"
                "0436rjbkqn3j9m2v2lcmwwk0l3n2r57yvqb7fcy4m8d8y5ddkci3"))

(define rust-windows-core-0.61.2
  (crate-source "windows-core" "0.61.2"
                "1qsa3iw14wk4ngfl7ipcvdf9xyq456ms7cx2i9iwf406p7fx7zf0"))

(define rust-windows-core-0.62.2
  (crate-source "windows-core" "0.62.2"
                "1swxpv1a8qvn3bkxv8cn663238h2jccq35ff3nsj61jdsca3ms5q"))

(define rust-windows-future-0.2.1
  (crate-source "windows-future" "0.2.1"
                "13mdzcdn51ckpzp3frb8glnmkyjr1c30ym9wnzj9zc97hkll2spw"))

(define rust-windows-future-0.3.2
  (crate-source "windows-future" "0.3.2"
                "1jq5qs2dwzf6rl60f8gr49z2mifxsrdh4y4yfdws467ya41gkmp1"))

(define rust-windows-i686-gnu-0.42.2
  (crate-source "windows_i686_gnu" "0.42.2"
                "0kx866dfrby88lqs9v1vgmrkk1z6af9lhaghh5maj7d4imyr47f6"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-i686-gnu-0.52.6
  (crate-source "windows_i686_gnu" "0.52.6"
                "02zspglbykh1jh9pi7gn8g1f97jh1rrccni9ivmrfbl0mgamm6wf"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-i686-gnu-0.53.1
  (crate-source "windows_i686_gnu" "0.53.1"
                "18wkcm82ldyg4figcsidzwbg1pqd49jpm98crfz0j7nqd6h6s3ln"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-i686-gnullvm-0.52.6
  (crate-source "windows_i686_gnullvm" "0.52.6"
                "0rpdx1537mw6slcpqa0rm3qixmsb79nbhqy5fsm3q2q9ik9m5vhf"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-i686-gnullvm-0.53.1
  (crate-source "windows_i686_gnullvm" "0.53.1"
                "030qaxqc4salz6l4immfb6sykc6gmhyir9wzn2w8mxj8038mjwzs"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-i686-msvc-0.42.2
  (crate-source "windows_i686_msvc" "0.42.2"
                "0q0h9m2aq1pygc199pa5jgc952qhcnf0zn688454i7v4xjv41n24"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-i686-msvc-0.52.6
  (crate-source "windows_i686_msvc" "0.52.6"
                "0rkcqmp4zzmfvrrrx01260q3xkpzi6fzi2x2pgdcdry50ny4h294"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-i686-msvc-0.53.1
  (crate-source "windows_i686_msvc" "0.53.1"
                "1hi6scw3mn2pbdl30ji5i4y8vvspb9b66l98kkz350pig58wfyhy"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-implement-0.60.2
  (crate-source "windows-implement" "0.60.2"
                "1psxhmklzcf3wjs4b8qb42qb6znvc142cb5pa74rsyxm1822wgh5"))

(define rust-windows-interface-0.59.3
  (crate-source "windows-interface" "0.59.3"
                "0n73cwrn4247d0axrk7gjp08p34x1723483jxjxjdfkh4m56qc9z"))

(define rust-windows-link-0.1.3
  (crate-source "windows-link" "0.1.3"
                "12kr1p46dbhpijr4zbwr2spfgq8i8c5x55mvvfmyl96m01cx4sjy"))

(define rust-windows-link-0.2.1
  (crate-source "windows-link" "0.2.1"
                "1rag186yfr3xx7piv5rg8b6im2dwcf8zldiflvb22xbzwli5507h"))

(define rust-windows-numerics-0.2.0
  (crate-source "windows-numerics" "0.2.0"
                "1cf2j8nbqf0hqqa7chnyid91wxsl2m131kn0vl3mqk3c0rlayl4i"))

(define rust-windows-numerics-0.3.1
  (crate-source "windows-numerics" "0.3.1"
                "09hgbg8pf89r4090yyhh9q29ppi7yyxkgmga9ascshy19a240bkf"))

(define rust-windows-registry-0.6.1
  (crate-source "windows-registry" "0.6.1"
                "082p7l615qk8a4g8g15yipc5lghga6cgfhm74wm7zknwzgvjnx82"))

(define rust-windows-result-0.3.4
  (crate-source "windows-result" "0.3.4"
                "1il60l6idrc6hqsij0cal0mgva6n3w6gq4ziban8wv6c6b9jpx2n"))

(define rust-windows-result-0.4.1
  (crate-source "windows-result" "0.4.1"
                "1d9yhmrmmfqh56zlj751s5wfm9a2aa7az9rd7nn5027nxa4zm0bp"))

(define rust-windows-strings-0.4.2
  (crate-source "windows-strings" "0.4.2"
                "0mrv3plibkla4v5kaakc2rfksdd0b14plcmidhbkcfqc78zwkrjn"))

(define rust-windows-strings-0.5.1
  (crate-source "windows-strings" "0.5.1"
                "14bhng9jqv4fyl7lqjz3az7vzh8pw0w4am49fsqgcz67d67x0dvq"))

(define rust-windows-sys-0.45.0
  (crate-source "windows-sys" "0.45.0"
                "1l36bcqm4g89pknfp8r9rl1w4bn017q6a8qlx8viv0xjxzjkna3m"))

(define rust-windows-sys-0.52.0
  (crate-source "windows-sys" "0.52.0"
                "0gd3v4ji88490zgb6b5mq5zgbvwv7zx1ibn8v3x83rwcdbryaar8"))

(define rust-windows-sys-0.59.0
  (crate-source "windows-sys" "0.59.0"
                "0fw5672ziw8b3zpmnbp9pdv1famk74f1l9fcbc3zsrzdg56vqf0y"))

(define rust-windows-sys-0.60.2
  (crate-source "windows-sys" "0.60.2"
                "1jrbc615ihqnhjhxplr2kw7rasrskv9wj3lr80hgfd42sbj01xgj"))

(define rust-windows-sys-0.61.2
  (crate-source "windows-sys" "0.61.2"
                "1z7k3y9b6b5h52kid57lvmvm05362zv1v8w0gc7xyv5xphlp44xf"))

(define rust-windows-targets-0.42.2
  (crate-source "windows-targets" "0.42.2"
                "0wfhnib2fisxlx8c507dbmh97kgij4r6kcxdi0f9nk6l1k080lcf"))

(define rust-windows-targets-0.52.6
  (crate-source "windows-targets" "0.52.6"
                "0wwrx625nwlfp7k93r2rra568gad1mwd888h1jwnl0vfg5r4ywlv"))

(define rust-windows-targets-0.53.5
  (crate-source "windows-targets" "0.53.5"
                "1wv9j2gv3l6wj3gkw5j1kr6ymb5q6dfc42yvydjhv3mqa7szjia9"))

(define rust-windows-threading-0.1.0
  (crate-source "windows-threading" "0.1.0"
                "19jpn37zpjj2q7pn07dpq0ay300w65qx7wdp13wbp8qf5snn6r5n"))

(define rust-windows-threading-0.2.1
  (crate-source "windows-threading" "0.2.1"
                "0dsvsy33vxs0153z4n39sqkzx382cjjkrd46rb3z3zfak5dvsj9r"))

(define rust-windows-x86-64-gnu-0.42.2
  (crate-source "windows_x86_64_gnu" "0.42.2"
                "0dnbf2xnp3xrvy8v9mgs3var4zq9v9yh9kv79035rdgyp2w15scd"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-x86-64-gnu-0.52.6
  (crate-source "windows_x86_64_gnu" "0.52.6"
                "0y0sifqcb56a56mvn7xjgs8g43p33mfqkd8wj1yhrgxzma05qyhl"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-x86-64-gnu-0.53.1
  (crate-source "windows_x86_64_gnu" "0.53.1"
                "16d4yiysmfdlsrghndr97y57gh3kljkwhfdbcs05m1jasz6l4f4w"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-x86-64-gnullvm-0.42.2
  (crate-source "windows_x86_64_gnullvm" "0.42.2"
                "18wl9r8qbsl475j39zvawlidp1bsbinliwfymr43fibdld31pm16"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-x86-64-gnullvm-0.52.6
  (crate-source "windows_x86_64_gnullvm" "0.52.6"
                "03gda7zjx1qh8k9nnlgb7m3w3s1xkysg55hkd1wjch8pqhyv5m94"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-x86-64-gnullvm-0.53.1
  (crate-source "windows_x86_64_gnullvm" "0.53.1"
                "1qbspgv4g3q0vygkg8rnql5c6z3caqv38japiynyivh75ng1gyhg"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-x86-64-msvc-0.42.2
  (crate-source "windows_x86_64_msvc" "0.42.2"
                "1w5r0q0yzx827d10dpjza2ww0j8iajqhmb54s735hhaj66imvv4s"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-x86-64-msvc-0.52.6
  (crate-source "windows_x86_64_msvc" "0.52.6"
                "1v7rb5cibyzx8vak29pdrk8nx9hycsjs4w0jgms08qk49jl6v7sq"
                #:snippet '(delete-file-recursively "lib")))

(define rust-windows-x86-64-msvc-0.53.1
  (crate-source "windows_x86_64_msvc" "0.53.1"
                "0l6npq76vlq4ksn4bwsncpr8508mk0gmznm6wnhjg95d19gzzfyn"
                #:snippet '(delete-file-recursively "lib")))

(define rust-winit-0.30.13.21b8b99 package:rust-rune-0.0.1.21b8b99)

(define rust-winnow-1.0.4
  (crate-source "winnow" "1.0.4"
                "10fzxipa7lx16172p3aca9j60hzbqgjki2f95kqksd5qywcp7f93"))

(define rust-winreg-0.55.0
  (crate-source "winreg" "0.55.0"
                "15xy060vylrsp91bc0ximx3xziwipzlrn1n2ab19w3n56x9pcnnb"))

(define rust-wit-bindgen-0.57.1
  (crate-source "wit-bindgen" "0.57.1"
                "0vjk2jb593ri9k1aq4iqs2si9mrw5q46wxnn78im7hm7hx799gqy"
                #:snippet '(for-each delete-file
                                     (find-files "." "\\.(a|o|wasm)$"))))

(define rust-wl-clipboard-rs-0.9.4
  (crate-source "wl-clipboard-rs" "0.9.4"
                "1hfa8sn09la92fiygql1y6vaxwjxm1896fjds6r4fr49sk68hy2d"))

(define rust-writeable-0.6.4
  (crate-source "writeable" "0.6.4"
                "1p3r4s4wbf3dksfpj3xyrn7id5p0f7r74mj6qx6ngjfd6cm2vn1s"))

(define rust-x11-clipboard-0.9.3
  (crate-source "x11-clipboard" "0.9.3"
                "18rmsm0lrcc4hy2wqs7gn90czv59sv5bj07bbf76nfbysyrp8bb6"))

(define rust-x11-dl-2.21.0
  (crate-source "x11-dl" "2.21.0"
                "0vsiq62xpcfm0kn9zjw5c9iycvccxl22jya8wnk18lyxzqj5jwrq"))

(define rust-x11rb-0.13.2
  (crate-source "x11rb" "0.13.2"
                "053lvnaw9ycbl791mgwly2hw27q6vqgzrb1y5kz1as52wmdsm4wr"))

(define rust-x11rb-0.14.0
  (crate-source "x11rb" "0.14.0"
                "0i2gc7mv35xr709i60wrccrqypvwn50kxr81lf3xzgx8ajl8b22s"))

(define rust-x11rb-protocol-0.13.2
  (crate-source "x11rb-protocol" "0.13.2"
                "1g81cznbyn522b0fbis0i44wh3adad2vhsz5pzf99waf3sbc4vza"))

(define rust-x11rb-protocol-0.14.0
  (crate-source "x11rb-protocol" "0.14.0"
                "1a0wkbv90ldi22sr6azia6hvy1acrz1lwqxaik0ywima6ayd3x5c"))

(define rust-xattr-1.6.1
  (crate-source "xattr" "1.6.1"
                "0ml1mb43gqasawillql6b344m0zgq8mz0isi11wj8vbg43a5mr1j"))

(define rust-xcursor-0.3.11
  (crate-source "xcursor" "0.3.11"
                "08wfv0wrij9rrmbgfd2l8a132gyfax05abypllpmwic6hznk6fqn"))

(define rust-xkbcommon-0.9.0
  (crate-source "xkbcommon" "0.9.0"
                "0bd0qkapxsvblfw42x6ryhi50d63v55g40awf2alx8b0h3s79ad7"))

(define rust-xkbcommon-dl-0.4.2
  (crate-source "xkbcommon-dl" "0.4.2"
                "1iai0r3b5skd9vbr8z5b0qixiz8jblzfm778ddm8ba596a0dwffh"))

(define rust-xkeysym-0.2.1
  (crate-source "xkeysym" "0.2.1"
                "0mksx670cszyd7jln6s7dhkw11hdfv7blwwr3isq98k22ljh1k5r"))

(define rust-xml-rs-0.8.29
  (crate-source "xml-rs" "0.8.29"
                "19y8s93sh2dx21bqlpagkixld2c66f3rln0j9k4k7zqxxnrgjl74"))

(define rust-yeslogic-fontconfig-sys-6.0.1
  (crate-source "yeslogic-fontconfig-sys" "6.0.1"
                "0xjgmw2nh3hr6wh72s9ss41njqrkgk4p25if27zjk6ibj6zqm2qx"))

(define rust-yoke-0.8.3
  (crate-source "yoke" "0.8.3"
                "1xgyj6c2lxj2bp891ynmhws87c6z7yyv2li1v0ss9di40hxf57vh"))

(define rust-yoke-derive-0.8.4
  (crate-source "yoke-derive" "0.8.4"
                "0wbdvvdv9birwxrr9ynxj0k7as0f0ci7ihhck34yi09nvgibv3pc"))

(define rust-zbus-5.19.0
  (crate-source "zbus" "5.19.0"
                "01sram5sgwsg3x8mghx77cjbsfa2c10mar7fnzj23d2w0xybxd2x"))

(define rust-zbus-6.1.0
  (crate-source "zbus" "6.1.0"
                "1nb2kjrv7w0cgzch3x5k80s0pw8p40wgfh0p0n0mngd6cfm5zzzw"))

(define rust-zbus-lockstep-0.5.2
  (crate-source "zbus-lockstep" "0.5.2"
                "0qsqsk67c2vpg26rp0x0ya0cv92fs11r92kjg1sln23s442xx639"))

(define rust-zbus-lockstep-macros-0.5.2
  (crate-source "zbus-lockstep-macros" "0.5.2"
                "1853gk2fymvr2yaird9jpvz4mdp6ms8zmy6dr19payrsgwv0bnhh"))

(define rust-zbus-macros-5.19.0
  (crate-source "zbus_macros" "5.19.0"
                "0h4gr26kyhdyn503rgg8h44sjxm8d6n8qbzpd0cdzrmd15fn7419"))

(define rust-zbus-macros-6.1.0
  (crate-source "zbus_macros" "6.1.0"
                "0dxxwx9rb1bafqpflbiyvci58vpcvbwfj2ry3g41smqrzqmnxfjv"))

(define rust-zbus-names-4.3.5
  (crate-source "zbus_names" "4.3.5"
                "1pc8w0m4g8k6f13c2by67fvnc06xib84gw58ivhmjymd9sz14al1"))

(define rust-zbus-utils-6.0.0
  (crate-source "zbus_utils" "6.0.0"
                "1f6ayv9l4bqx7fn0nqjzzhixa4p63yyn43z9hqvgrnab25dhayn2"))

(define rust-zbus-xml-5.2.1
  (crate-source "zbus_xml" "5.2.1"
                "0ak849z0h42zrfvgmddsbim1abiq8vjp9n6w2s90mjh13816qn6i"))

(define rust-zcheapstr-1.1.0
  (crate-source "zcheapstr" "1.1.0"
                "0wwlv70bi2rydvvzfq249q6i51mjx85c4m2wxcx1hra5c18yrbyi"))

(define rust-zeno-0.3.3
  (crate-source "zeno" "0.3.3"
                "0915lg3b1qiixizic9kwj2bw42x35baxqvl9dn0m2plkj91drwvd"))

(define rust-zerocopy-0.8.59
  (crate-source "zerocopy" "0.8.59"
                "1jq0z0rxrmpzfrvkj3z5gb1anaxczzdiv43k67ay6yr2v7rjpybd"))

(define rust-zerocopy-derive-0.8.59
  (crate-source "zerocopy-derive" "0.8.59"
                "10pc78vxhr6lqk71yvm1aqv1h2pd6czrqgkc9570hpghya634kxc"))

(define rust-zerofrom-0.1.8
  (crate-source "zerofrom" "0.1.8"
                "0wjjdj7gdmd0iq91gzkxl7dlv0nhkk80l4bmdpzh3a1yh48mmh0f"))

(define rust-zerofrom-derive-0.1.8
  (crate-source "zerofrom-derive" "0.1.8"
                "0jhdy4p9c6ja3dynsdck14g2iilq8ai5ch6nsi455x67ys1lcnzp"))

(define rust-zeroize-1.9.0
  (crate-source "zeroize" "1.9.0"
                "0kpnij2v1ig6g2mhc0bnci0lrdfdhiq40afbc0fahajqc9jiag71"))

(define rust-zerotrie-0.2.5
  (crate-source "zerotrie" "0.2.5"
                "0gss16krjzk22m57dz5hkdjg99ibj6pa41qr68na7w1jpp1nk8jf"))

(define rust-zerovec-0.11.8
  (crate-source "zerovec" "0.11.8"
                "1n3xlvyba8riys9s8awy4xp533phqycr78nbsmvdkh86g3hn815v"))

(define rust-zerovec-derive-0.11.6
  (crate-source "zerovec-derive" "0.11.6"
                "1ni5j8v99x3fcf3l8kp64b7aq4vf8y22jshfq74xs9mxkp1nzprl"))

(define rust-zlib-rs-0.6.8
  (crate-source "zlib-rs" "0.6.8"
                "04j158293bx73kv5pj1i89ai411q7fxc9zwk3wkpqgb9gj7fas5j"
                #:snippet '(delete-file-recursively "src/deflate/test-data")))

(define rust-zmij-1.0.23
  (crate-source "zmij" "1.0.23"
                "06zwri21nnrl34rwinmvbciap8yk1mrl8qfg9pff7lgspc56sri9"))

(define rust-zruntime-0.2.1
  (crate-source "zruntime" "0.2.1"
                "1kjlr971qhq5wv39xm1dfgmyvmzspk2xrwyx94ll0hr2c3gkbh6z"))

(define rust-zune-core-0.5.3
  (crate-source "zune-core" "0.5.3"
                "12v5zdwcmjwzlfz61ajchzdaab75cxasqnmwf2hq929n8vypfqym"))

(define rust-zune-jpeg-0.5.15
  (crate-source "zune-jpeg" "0.5.15"
                "15kjpn6pywxlwb8w5irfd68x31wi3mb4y1da8bqh7havh5drvg17"))

(define rust-zvariant-5.15.1
  (crate-source "zvariant" "5.15.1"
                "1dzvl7la92pc8qyaw9pgfpxgqhy6rn285yscnsn03dm4srn6vgw0"))

(define rust-zvariant-derive-5.15.1
  (crate-source "zvariant_derive" "5.15.1"
                "0va8dm4k7rk2iar573lkzfap8g2v2dinw4zcxasm9jx1dd2p49pg"))

(define rust-zvariant-utils-4.2.0
  (crate-source "zvariant_utils" "4.2.0"
                "18q80094ci64myzvcp0g2l3c6mnx7b3hsii8lfabc853c51jkl5s"))

(define ssss-separator 'end-of-crates)


;;;
;;; Cargo inputs.
;;;

(define-cargo-inputs lookup-cargo-inputs
  (hex =>
       (list rust-ab-glyph-0.2.32
             rust-ab-glyph-rasterizer-0.1.10
             rust-accesskit-0.25.2
             rust-accesskit-android-0.9.1
             rust-accesskit-consumer-0.39.2
             rust-addr2line-0.25.1
             rust-adler2-2.0.1
             rust-ahash-0.8.12
             rust-aho-corasick-1.1.5
             rust-alloc-no-stdlib-2.0.4
             rust-alloc-stdlib-0.2.4
             rust-allocator-api2-0.2.21
             rust-alsa-0.11.0
             rust-alsa-sys-0.4.0
             rust-android-activity-0.6.1
             rust-android-properties-0.2.2
             rust-android-system-properties-0.1.6
             rust-anstream-1.0.0
             rust-anstyle-1.0.14
             rust-anstyle-parse-1.0.0
             rust-anstyle-query-1.1.5
             rust-anstyle-wincon-3.0.11
             rust-anyhow-1.0.104
             rust-anymap3-1.1.0
             rust-apple-cf-0.11.0
             rust-apple-metal-0.10.0
             rust-approx-0.5.1
             rust-ar-archive-writer-0.5.5
             rust-arboard-3.6.1
             rust-arrayref-0.3.9
             rust-arrayvec-0.7.8
             rust-as-raw-xcb-connection-1.0.1
             rust-ash-0.38.0+1.3.281
             rust-async-broadcast-0.7.2
             rust-async-channel-2.5.0
             rust-async-executor-1.14.1
             rust-async-io-2.6.0
             rust-async-lock-3.5.0
             rust-async-process-2.5.0
             rust-async-recursion-1.2.0
             rust-async-signal-0.2.14
             rust-async-task-4.7.1
             rust-async-trait-0.1.92
             rust-atomic-0.6.1
             rust-atomic-waker-1.1.2
             rust-atspi-0.29.0
             rust-atspi-common-0.13.0
             rust-atspi-proxies-0.13.0
             rust-audio-codec-algorithms-0.8.1
             rust-audioadapter-5.0.0
             rust-audioadapter-buffers-5.2.0
             rust-audioadapter-sample-5.2.0
             rust-autocfg-1.5.1
             rust-backtrace-0.3.76
             rust-base64-0.22.1
             rust-base64-0.23.1
             rust-base64ct-1.8.3
             rust-bit-set-0.10.0
             rust-bit-set-0.11.1
             rust-bit-set-0.5.3
             rust-bit-vec-0.10.2
             rust-bit-vec-0.6.3
             rust-bit-vec-0.9.1
             rust-bitflags-1.3.2
             rust-bitflags-2.13.2
             rust-blake3-1.8.7
             rust-block-buffer-0.10.4
             rust-block-buffer-0.12.1
             rust-block2-0.5.1
             rust-block2-0.6.2
             rust-blocking-1.7.0
             rust-borsh-1.8.1
             rust-borsh-derive-1.8.1
             rust-brotli-decompressor-5.0.3
             rust-bumpalo-3.20.3
             rust-by-address-1.2.1
             rust-bytecheck-0.8.3
             rust-bytecheck-derive-0.8.3
             rust-bytecount-0.6.9
             rust-bytemuck-1.25.2
             rust-bytemuck-derive-1.12.1
             rust-byteorder-1.5.0
             rust-byteorder-lite-0.1.0
             rust-bytes-1.12.1
             rust-calloop-0.13.0
             rust-calloop-wayland-source-0.3.0
             rust-castaway-0.2.4
             rust-cc-1.5.1
             rust-cesu8-1.1.0
             rust-cfg-aliases-0.2.2
             rust-cfg-if-1.0.5
             rust-chacha20-0.10.2
             rust-chrono-0.4.45
             rust-clap-4.6.7
             rust-clap-builder-4.6.7
             rust-clap-complete-4.6.11
             rust-clap-derive-4.6.7
             rust-clap-lex-1.1.1
             rust-clipboard-win-5.4.1
             rust-cmake-0.1.58
             rust-codespan-reporting-0.13.1
             rust-color-eyre-0.6.5
             rust-color-quant-1.1.0
             rust-color-spantrace-0.3.0
             rust-colorchoice-1.0.5
             rust-combine-4.6.8
             rust-compact-str-0.10.0
             rust-compact-str-0.9.1
             rust-concurrent-queue-2.5.0
             rust-console-error-panic-hook-0.1.7
             rust-const-oid-0.10.2
             rust-const-oid-0.9.6
             rust-constant-time-eq-0.4.2
             rust-convert-case-0.10.0
             rust-core-detect-1.0.0
             rust-core-foundation-0.10.0
             rust-core-foundation-0.9.4
             rust-core-foundation-sys-0.8.7
             rust-core-graphics-0.23.2
             rust-core-graphics-0.24.0
             rust-core-graphics-types-0.1.3
             rust-core-graphics-types-0.2.0
             rust-core-text-21.0.0
             rust-coreaudio-rs-0.14.2
             rust-cow-utils-0.1.3
             rust-cpal-0.18.2
             rust-cpufeatures-0.2.17
             rust-cpufeatures-0.3.1
             rust-crc32fast-1.5.2
             rust-critical-section-1.2.0
             rust-crossbeam-deque-0.8.8
             rust-crossbeam-epoch-0.9.21
             rust-crossbeam-queue-0.3.14
             rust-crossbeam-utils-0.8.23
             rust-crossterm-0.29.0
             rust-crossterm-winapi-0.9.1
             rust-crunchy-0.2.4
             rust-crypto-common-0.1.7
             rust-crypto-common-0.2.2
             rust-csscolorparser-0.6.2
             rust-ctrlc-3.5.2
             rust-cursor-icon-1.2.0
             rust-curve25519-dalek-4.1.3
             rust-curve25519-dalek-derive-0.1.1
             rust-darling-0.20.11
             rust-darling-0.24.1
             rust-darling-core-0.20.11
             rust-darling-core-0.24.1
             rust-darling-macro-0.20.11
             rust-darling-macro-0.24.1
             rust-dasp-sample-0.11.0
             rust-data-url-0.3.2
             rust-deltae-0.3.2
             rust-der-0.7.10
             rust-der-0.8.2
             rust-deranged-0.5.8
             rust-derive-builder-0.20.2
             rust-derive-builder-core-0.20.2
             rust-derive-builder-macro-0.20.2
             rust-derive-more-2.1.1
             rust-derive-more-impl-2.1.1
             rust-derive-new-0.7.0
             rust-digest-0.10.7
             rust-digest-0.11.3
             rust-dirs-7.0.0
             rust-dirs-sys-0.5.0
             rust-dispatch-0.2.0
             rust-dispatch2-0.3.1
             rust-displaydoc-0.2.7
             rust-dlib-0.5.3
             rust-document-features-0.2.12
             rust-doom-fish-utils-0.4.1
             rust-downcast-rs-1.2.1
             rust-downcast-rs-2.0.2
             rust-dpi-0.1.2
             rust-dragonbox-ecma-0.1.12
             rust-dyn-clone-1.0.20
             rust-dyn-hash-1.0.0
             rust-ed25519-2.2.3
             rust-ed25519-dalek-2.2.0
             rust-either-1.18.0
             rust-embed-resource-3.0.11
             rust-encoding-rs-0.8.42
             rust-endi-1.1.1
             rust-enumflags2-0.7.12
             rust-enumflags2-derive-0.7.12
             rust-env-logger-0.10.2
             rust-equivalent-1.0.2
             rust-erased-serde-0.4.11
             rust-errno-0.3.14
             rust-error-code-3.4.0
             rust-euclid-0.22.14
             rust-event-listener-5.4.2
             rust-event-listener-strategy-0.5.4
             rust-extended-0.1.0
             rust-eyre-0.6.14
             rust-fancy-regex-0.11.0
             rust-fastrand-2.5.0
             rust-fax-0.2.7
             rust-fdeflate-0.3.7
             rust-ferrous-opencc-0.4.0
             rust-ferrous-opencc-compiler-0.4.0
             rust-fiat-crypto-0.2.9
             rust-filedescriptor-0.8.3
             rust-filetime-0.2.30
             rust-find-msvc-tools-0.1.14
             rust-finl-unicode-1.5.0
             rust-fixedbitset-0.4.2
             rust-fixedbitset-0.5.7
             rust-flate2-1.1.10
             rust-float-cmp-0.9.0
             rust-flume-0.12.0
             rust-fnv-1.0.7
             rust-foldhash-0.1.5
             rust-foldhash-0.2.0
             rust-font-types-0.12.5
             rust-fontique-0.12.0
             rust-foreign-types-0.3.2
             rust-foreign-types-0.5.0
             rust-foreign-types-macros-0.2.4
             rust-foreign-types-shared-0.1.1
             rust-foreign-types-shared-0.3.1
             rust-form-urlencoded-1.2.3
             rust-fs2-0.4.3
             rust-fst-0.4.7
             rust-futures-0.3.34
             rust-futures-channel-0.3.34
             rust-futures-core-0.3.34
             rust-futures-executor-0.3.34
             rust-futures-io-0.3.34
             rust-futures-lite-2.6.1
             rust-futures-macro-0.3.34
             rust-futures-sink-0.3.34
             rust-futures-task-0.3.34
             rust-futures-util-0.3.34
             rust-generic-array-0.14.7
             rust-gethostname-1.1.0
             rust-getrandom-0.2.17
             rust-getrandom-0.3.4
             rust-getrandom-0.4.3
             rust-gif-0.14.2
             rust-gimli-0.32.3
             rust-gl-generator-0.14.0
             rust-glob-0.3.4
             rust-glow-0.17.0
             rust-glutin-wgl-sys-0.6.1
             rust-gpu-allocator-0.28.0
             rust-half-2.7.1
             rust-harfrust-0.12.0
             rust-hashbrown-0.15.5
             rust-hashbrown-0.16.1
             rust-hashbrown-0.17.1
             rust-heck-0.5.0
             rust-hermit-abi-0.5.3
             rust-hex-0.4.3
             rust-hmac-sha256-1.1.15
             rust-hound-3.5.1
             rust-http-1.5.0
             rust-httparse-1.10.1
             rust-humantime-2.4.0
             rust-hybrid-array-0.4.15
             rust-iana-time-zone-0.1.65
             rust-iana-time-zone-haiku-0.1.2
             rust-icu-collections-2.3.0
             rust-icu-locale-core-2.3.0
             rust-icu-locale-fallback-2.3.0
             rust-icu-locale-fallback-data-2.3.0
             rust-icu-normalizer-2.3.0
             rust-icu-normalizer-data-2.3.0
             rust-icu-properties-2.3.0
             rust-icu-properties-data-2.3.0
             rust-icu-provider-2.3.1
             rust-icu-segmenter-2.3.0
             rust-icu-segmenter-data-2.3.0
             rust-ident-case-1.0.1
             rust-idna-1.1.0
             rust-idna-adapter-1.2.2
             rust-image-0.25.10
             rust-image-webp-0.2.4
             rust-imagesize-0.15.0
             rust-indenter-0.3.4
             rust-indexmap-2.14.2
             rust-indoc-2.0.7
             rust-instability-0.3.14
             rust-inventory-0.3.25
             rust-is-terminal-0.4.17
             rust-is-terminal-polyfill-1.70.2
             rust-itertools-0.14.0
             rust-itertools-0.15.0
             rust-itoa-1.0.18
             rust-jni-0.21.1
             rust-jni-0.22.4
             rust-jni-macros-0.22.4
             rust-jni-sys-0.3.1
             rust-jni-sys-0.4.1
             rust-jni-sys-macros-0.4.1
             rust-jobserver-0.1.35
             rust-jpeg-decoder-0.3.2
             rust-jpeg-encoder-0.6.1
             rust-js-sys-0.3.106
             rust-kasuari-0.4.12
             rust-khronos-api-3.1.0
             rust-khronos-egl-6.0.0
             rust-kurbo-0.13.1
             rust-lab-0.11.0
             rust-lazy-static-1.5.1
             rust-libc-0.2.191
             rust-libloading-0.8.9
             rust-libm-0.2.16
             rust-libredox-0.1.25
             rust-libwebp-sys-0.9.6
             rust-line-clipping-0.3.8
             rust-linebender-resource-handle-0.1.1
             rust-linux-raw-sys-0.12.1
             rust-linux-raw-sys-0.4.15
             rust-litemap-0.8.3
             rust-litrs-1.0.0
             rust-lock-api-0.4.14
             rust-log-0.4.34
             rust-lru-0.18.5
             rust-lzma-rust2-0.15.8
             rust-mac-address-1.2.0
             rust-mach2-0.6.0
             rust-maplit-1.0.2
             rust-matchers-0.2.0
             rust-matrixmultiply-0.3.11
             rust-memchr-2.8.3
             rust-memmap2-0.9.11
             rust-memmem-0.1.1
             rust-memoffset-0.9.1
             rust-metrics-0.24.6
             rust-minijinja-3.1.0
             rust-minimal-lexical-0.2.1
             rust-miniz-oxide-0.8.9
             rust-miniz-oxide-0.9.1
             rust-mio-1.2.3
             rust-moxcms-0.8.1
             rust-multiversion-no-op-1.0.0
             rust-munge-0.4.7
             rust-munge-macro-0.4.7
             rust-naga-30.0.1.21b8b99
             rust-naga-types-30.0.1
             rust-native-tls-0.2.18
             rust-ndarray-0.17.2
             rust-ndk-0.9.0
             rust-ndk-context-0.1.1
             rust-ndk-sys-0.6.0+11769913
             rust-nix-0.29.0
             rust-nix-0.30.1
             rust-nix-0.31.3
             rust-nom-7.1.3
             rust-nom-8.0.0
             rust-nom-language-0.1.0
             rust-nonmax-0.5.5
             rust-nu-ansi-term-0.50.3
             rust-num-bigint-0.4.8
             rust-num-bigint-0.5.1
             rust-num-complex-0.4.6
             rust-num-conv-0.2.2
             rust-num-derive-0.4.2
             rust-num-enum-0.7.6
             rust-num-enum-derive-0.7.6
             rust-num-integer-0.1.47
             rust-num-rational-0.4.2
             rust-num-threads-0.1.7
             rust-num-traits-0.2.19
             rust-objc-sys-0.3.5
             rust-objc2-0.5.3
             rust-objc2-0.6.5
             rust-objc2-app-kit-0.2.2
             rust-objc2-app-kit-0.3.2
             rust-objc2-audio-toolbox-0.3.2
             rust-objc2-av-foundation-0.3.2
             rust-objc2-avf-audio-0.3.2
             rust-objc2-cloud-kit-0.2.2
             rust-objc2-cloud-kit-0.3.2
             rust-objc2-contacts-0.2.2
             rust-objc2-core-audio-0.3.2
             rust-objc2-core-audio-types-0.3.2
             rust-objc2-core-data-0.2.2
             rust-objc2-core-data-0.3.2
             rust-objc2-core-foundation-0.3.2
             rust-objc2-core-graphics-0.3.2
             rust-objc2-core-image-0.2.2
             rust-objc2-core-image-0.3.2
             rust-objc2-core-location-0.2.2
             rust-objc2-core-media-0.3.2
             rust-objc2-core-text-0.3.2
             rust-objc2-core-video-0.3.2
             rust-objc2-encode-4.1.0
             rust-objc2-foundation-0.2.2
             rust-objc2-foundation-0.3.2
             rust-objc2-io-surface-0.3.2
             rust-objc2-link-presentation-0.2.2
             rust-objc2-metal-0.2.2
             rust-objc2-metal-0.3.2
             rust-objc2-quartz-core-0.2.2
             rust-objc2-quartz-core-0.3.2
             rust-objc2-symbols-0.2.2
             rust-objc2-ui-kit-0.2.2
             rust-objc2-uniform-type-identifiers-0.2.2
             rust-objc2-user-notifications-0.2.2
             rust-object-0.37.3
             rust-object-0.39.1
             rust-once-cell-1.21.4
             rust-once-cell-polyfill-1.70.2
             rust-openssl-0.10.81
             rust-openssl-macros-0.1.1
             rust-openssl-probe-0.2.1
             rust-openssl-sys-0.9.117
             rust-option-ext-0.2.0
             rust-opuscule-0.2.2
             rust-orbclient-0.3.55
             rust-ordered-float-4.6.0
             rust-ordered-stream-0.2.0
             rust-ort-2.0.0-rc.12
             rust-ort-sys-2.0.0-rc.12
             rust-os-pipe-1.2.3
             rust-owned-ttf-parser-0.25.1
             rust-owo-colors-4.4.0
             rust-oxc-allocator-0.156.0
             rust-oxc-ast-0.156.0
             rust-oxc-ast-macros-0.156.0
             rust-oxc-ast-visit-0.156.0
             rust-oxc-data-structures-0.156.0
             rust-oxc-diagnostics-0.156.0
             rust-oxc-ecmascript-0.156.0
             rust-oxc-estree-0.156.0
             rust-oxc-index-5.0.0
             rust-oxc-parser-0.156.0
             rust-oxc-regular-expression-0.156.0
             rust-oxc-span-0.156.0
             rust-oxc-str-0.156.0
             rust-oxc-syntax-0.156.0
             rust-palette-0.7.7
             rust-palette-derive-0.7.7
             rust-palette-math-0.7.7
             rust-parking-2.2.1
             rust-parking-lot-0.12.5
             rust-parking-lot-core-0.9.12
             rust-parlance-0.1.1
             rust-parley-0.12.0
             rust-parley-data-0.12.0
             rust-parley-emoji-0.12.0
             rust-parley-engine-0.12.0.21b8b99
             rust-pastey-0.2.3
             rust-pem-rfc7468-1.0.0
             rust-percent-encoding-2.3.2
             rust-pest-2.9.2
             rust-pest-derive-2.9.2
             rust-pest-generator-2.9.2
             rust-pest-meta-2.9.2
             rust-petgraph-0.8.3
             rust-phf-0.11.3
             rust-phf-0.13.1
             rust-phf-0.14.0
             rust-phf-codegen-0.11.3
             rust-phf-codegen-0.13.1
             rust-phf-generator-0.11.3
             rust-phf-generator-0.13.1
             rust-phf-generator-0.14.0
             rust-phf-macros-0.11.3
             rust-phf-macros-0.13.1
             rust-phf-macros-0.14.0
             rust-phf-shared-0.11.3
             rust-phf-shared-0.13.1
             rust-phf-shared-0.14.0
             rust-pico-args-0.5.0
             rust-pin-project-1.1.13
             rust-pin-project-internal-1.1.13
             rust-pin-project-lite-0.2.17
             rust-piper-0.2.5
             rust-pkcs8-0.10.2
             rust-pkg-config-0.3.34
             rust-plain-0.2.3
             rust-png-0.18.1
             rust-polling-3.11.0
             rust-pollster-1.0.1
             rust-polycool-0.4.0
             rust-portable-atomic-1.15.0
             rust-portable-atomic-util-0.2.8
             rust-potential-utf-0.1.6
             rust-powerfmt-0.2.0
             rust-presser-0.3.1
             rust-primal-check-0.3.4
             rust-proc-macro-crate-3.5.0
             rust-proc-macro2-1.0.107
             rust-procwatch-0.1.0.21b8b99
             rust-profiling-1.0.18
             rust-prost-0.14.6
             rust-prost-derive-0.14.6
             rust-psm-0.1.32
             rust-ptr-meta-0.3.2
             rust-ptr-meta-derive-0.3.2
             rust-pxfm-0.1.30
             rust-quick-error-2.0.1
             rust-quick-xml-0.41.0
             rust-quote-1.0.47
             rust-r-efi-5.3.0
             rust-r-efi-6.0.0
             rust-rancor-0.1.3
             rust-rand-0.10.4
             rust-rand-0.8.8
             rust-rand-core-0.10.1
             rust-rand-core-0.6.4
             rust-rand-distr-0.6.0
             rust-range-alloc-0.1.5
             rust-rapidhash-4.5.1
             rust-ratatui-0.30.2
             rust-ratatui-core-0.1.2
             rust-ratatui-crossterm-0.1.2
             rust-ratatui-macros-0.7.2
             rust-ratatui-termina-0.1.0
             rust-ratatui-termwiz-0.1.2
             rust-ratatui-widgets-0.3.2
             rust-raw-window-handle-0.6.2
             rust-raw-window-metal-1.1.0
             rust-rawpointer-0.2.1
             rust-rayon-1.12.0
             rust-rayon-core-1.13.0
             rust-read-fonts-0.41.0
             rust-realfft-3.5.0
             rust-redox-syscall-0.4.1
             rust-redox-syscall-0.5.18
             rust-redox-syscall-0.9.5
             rust-redox-users-0.5.3
             rust-ref-cast-1.0.27
             rust-ref-cast-impl-1.0.27
             rust-regex-1.13.1
             rust-regex-automata-0.4.18
             rust-regex-syntax-0.8.11
             rust-relative-path-2.0.3
             rust-rend-0.5.4
             rust-renderdoc-sys-1.1.0
             rust-resvg-0.50.0
             rust-rfd-0.17.2
             rust-rgb-0.8.53
             rust-rkyv-0.8.18
             rust-rkyv-derive-0.8.18
             rust-rmcp-3.5.1
             rust-rmcp-macros-3.5.1
             rust-rodio-0.23.0
             rust-roxmltree-0.21.2
             rust-rquickjs-0.14.0
             rust-rquickjs-core-0.14.0
             rust-rquickjs-sys-0.14.0
             rust-rubato-5.0.1
             rust-rune-0.0.1.21b8b99
             rust-rune-accesskit-atspi-common-0.21.1.21b8b99
             rust-rune-accesskit-macos-0.27.2.21b8b99
             rust-rune-accesskit-unix-0.24.1.21b8b99
             rust-rune-accesskit-windows-0.35.2.21b8b99
             rust-rune-core-0.0.1.21b8b99
             rust-rune-edit-0.0.1.21b8b99
             rust-rune-gpu-0.0.1.21b8b99
             rust-rune-headless-0.0.1.21b8b99
             rust-rune-image-0.0.1.21b8b99
             rust-rune-justify-0.1.0.21b8b99
             rust-rune-kit-0.0.1.21b8b99
             rust-rune-kit-core-0.0.1.21b8b99
             rust-rune-knobs-0.0.1.21b8b99
             rust-rune-media-0.0.1.21b8b99
             rust-rune-motion-0.1.0.21b8b99
             rust-rune-paint-0.0.1.21b8b99
             rust-rune-present-0.0.1.21b8b99
             rust-rune-preview-0.0.1.21b8b99
             rust-rune-render-0.0.1.21b8b99
             rust-rune-spell-0.0.1.21b8b99
             rust-rune-staging-0.0.1.21b8b99
             rust-rune-taffy-0.0.1.21b8b99
             rust-rune-text-0.0.1.21b8b99
             rust-rune-theme-opencode-0.0.1.21b8b99
             rust-rune-tiny-skia-path-0.11.4.21b8b99
             rust-rune-transfer-0.0.1.21b8b99
             rust-rustc-demangle-0.1.28
             rust-rustc-hash-1.1.0
             rust-rustc-hash-2.1.3
             rust-rustc-version-0.4.1
             rust-rustfft-6.4.1
             rust-rustix-0.38.44
             rust-rustix-1.1.6
             rust-rustls-pki-types-1.15.1
             rust-rustversion-1.0.23
             rust-ryu-1.0.23
             rust-same-file-1.0.6
             rust-schannel-0.1.29
             rust-schemars-1.2.2
             rust-schemars-derive-1.2.2
             rust-scoped-tls-1.0.1
             rust-scopeguard-1.2.0
             rust-screencapturekit-11.0.0
             rust-sctk-adwaita-0.10.1.21b8b99
             rust-security-framework-3.7.0
             rust-security-framework-sys-2.17.0
             rust-semver-1.0.28
             rust-seq-macro-0.3.6
             rust-serde-1.0.229
             rust-serde-core-1.0.229
             rust-serde-derive-1.0.229
             rust-serde-derive-internals-0.30.0
             rust-serde-json-1.0.151
             rust-serde-path-to-error-0.1.20
             rust-serde-repr-0.1.21
             rust-serde-spanned-1.1.1
             rust-sha2-0.10.9
             rust-sha2-0.11.0
             rust-sharded-slab-0.1.7
             rust-shlex-2.0.1
             rust-signal-hook-0.3.18
             rust-signal-hook-mio-0.2.5
             rust-signal-hook-registry-1.4.8
             rust-signature-2.2.0
             rust-simd-adler32-0.3.10
             rust-simd-cesu8-1.2.0
             rust-simdutf8-0.1.5
             rust-simplecss-0.2.2
             rust-siphasher-1.0.4
             rust-skrifa-0.44.0
             rust-slab-0.4.12
             rust-slotmap-1.1.1
             rust-smallvec-1.16.2
             rust-smawk-0.3.3
             rust-smithay-client-toolkit-0.19.2
             rust-smol-str-0.2.2
             rust-socket2-0.6.5
             rust-socks-0.3.4
             rust-spin-0.9.9
             rust-spirv-0.4.0+sdk-1.4.341.0
             rust-spki-0.7.3
             rust-stable-deref-trait-1.2.1
             rust-stacker-0.1.25
             rust-static-assertions-1.1.0
             rust-strength-reduce-0.2.4
             rust-strict-num-0.1.1
             rust-string-interner-0.20.0
             rust-strsim-0.11.1
             rust-strum-0.28.0
             rust-strum-macros-0.28.0
             rust-subtle-2.6.1
             rust-svgtypes-0.16.2
             rust-symphonia-0.5.5
             rust-symphonia-bundle-flac-0.5.5
             rust-symphonia-bundle-mp3-0.5.5
             rust-symphonia-codec-aac-0.5.5
             rust-symphonia-codec-alac-0.5.5
             rust-symphonia-codec-pcm-0.5.5
             rust-symphonia-codec-vorbis-0.5.5
             rust-symphonia-core-0.5.5
             rust-symphonia-format-caf-0.5.5
             rust-symphonia-format-isomp4-0.5.5
             rust-symphonia-format-mkv-0.5.5
             rust-symphonia-format-ogg-0.5.5
             rust-symphonia-format-riff-0.5.5
             rust-symphonia-metadata-0.5.5
             rust-symphonia-utils-xiph-0.5.5
             rust-syn-1.0.109
             rust-syn-2.0.119
             rust-syn-3.0.6
             rust-synstructure-0.14.0
             rust-taffy-0.15.0
             rust-tar-0.4.46
             rust-tempfile-3.27.0
             rust-termcolor-1.4.1
             rust-termina-0.3.3
             rust-terminfo-0.9.0
             rust-termios-0.3.3
             rust-termwiz-0.23.3
             rust-textwrap-0.16.4
             rust-thiserror-1.0.69
             rust-thiserror-2.0.21
             rust-thiserror-impl-1.0.69
             rust-thiserror-impl-2.0.21
             rust-thread-local-1.1.10
             rust-tiff-0.11.3
             rust-time-0.3.55
             rust-time-core-0.1.9
             rust-tiny-skia-0.11.4
             rust-tiny-skia-0.12.0
             rust-tiny-skia-path-0.11.4
             rust-tiny-skia-path-0.12.0
             rust-tinystr-0.8.4
             rust-tinyvec-1.13.3
             rust-tokio-1.54.1
             rust-tokio-macros-2.7.2
             rust-tokio-util-0.7.19
             rust-toml-1.1.6+spec-1.1.0
             rust-toml-datetime-1.1.1+spec-1.1.0
             rust-toml-edit-0.25.15+spec-1.1.0
             rust-toml-parser-1.1.3+spec-1.1.0
             rust-toml-writer-1.1.2+spec-1.1.0
             rust-tracing-0.1.44
             rust-tracing-attributes-0.1.31
             rust-tracing-core-0.1.36
             rust-tracing-error-0.2.1
             rust-tracing-log-0.2.0
             rust-tracing-subscriber-0.3.23
             rust-tract-core-0.23.11
             rust-tract-data-0.23.11
             rust-tract-extra-0.23.11
             rust-tract-hir-0.23.11
             rust-tract-linalg-0.23.11
             rust-tract-nnef-0.23.11
             rust-tract-onnx-0.23.11
             rust-tract-onnx-opl-0.23.11
             rust-transcribe-cpp-0.6.0.e5570b1
             rust-transcribe-cpp-sys-0.6.0.e5570b1
             rust-transcribe-cpp-types-0.6.0.e5570b1
             rust-transcribe-rs-0.3.11.e37c66b
             rust-transpose-0.2.3
             rust-tree-magic-mini-3.2.2
             rust-ttf-parser-0.25.1
             rust-typeid-1.0.3
             rust-typenum-1.20.1
             rust-ucd-trie-0.1.7
             rust-uds-windows-1.2.1
             rust-unicode-id-start-1.5.0
             rust-unicode-ident-1.0.26
             rust-unicode-normalization-0.1.25
             rust-unicode-segmentation-1.13.3
             rust-unicode-truncate-2.0.1
             rust-unicode-width-0.2.2
             rust-ureq-3.4.2
             rust-ureq-proto-0.6.4
             rust-url-2.5.9
             rust-usvg-0.50.0
             rust-utf8-iter-1.0.4
             rust-utf8-zero-0.8.1
             rust-utf8parse-0.2.2
             rust-uuid-1.26.1
             rust-valuable-0.1.1
             rust-vcpkg-0.2.15
             rust-version-check-0.9.5
             rust-visibility-0.1.1
             rust-vswhom-0.1.0
             rust-vswhom-sys-0.1.3
             rust-vtparse-0.6.2
             rust-walkdir-2.5.0
             rust-wasi-0.11.1+wasi-snapshot-preview1
             rust-wasip2-1.0.4+wasi-0.2.12
             rust-wasm-bindgen-0.2.129
             rust-wasm-bindgen-futures-0.4.79
             rust-wasm-bindgen-macro-0.2.129
             rust-wasm-bindgen-macro-support-0.2.129
             rust-wasm-bindgen-shared-0.2.129
             rust-wayland-backend-0.3.17
             rust-wayland-client-0.31.15
             rust-wayland-csd-frame-0.3.0
             rust-wayland-cursor-0.31.14
             rust-wayland-protocols-0.32.13
             rust-wayland-protocols-plasma-0.3.12
             rust-wayland-protocols-wlr-0.3.12
             rust-wayland-scanner-0.31.11
             rust-wayland-sys-0.31.11
             rust-web-sys-0.3.106
             rust-web-time-1.1.0
             rust-webp-0.3.1
             rust-webpki-root-certs-1.0.10
             rust-weezl-0.1.12
             rust-wezterm-bidi-0.2.3
             rust-wezterm-blob-leases-0.1.1
             rust-wezterm-color-types-0.3.0
             rust-wezterm-dynamic-0.2.1
             rust-wezterm-dynamic-derive-0.1.1
             rust-wezterm-input-types-0.1.0
             rust-wgpu-30.0.1
             rust-wgpu-core-30.0.1
             rust-wgpu-core-deps-apple-30.0.1
             rust-wgpu-core-deps-emscripten-30.0.2
             rust-wgpu-core-deps-windows-linux-android-30.0.1
             rust-wgpu-hal-30.0.1.21b8b99
             rust-wgpu-naga-bridge-30.0.1
             rust-wgpu-types-30.0.1
             rust-winapi-0.3.9
             rust-winapi-i686-pc-windows-gnu-0.4.0
             rust-winapi-util-0.1.11
             rust-winapi-x86-64-pc-windows-gnu-0.4.0
             rust-windowfunctions-0.1.1
             rust-windows-0.61.3
             rust-windows-0.62.2
             rust-windows-aarch64-gnullvm-0.42.2
             rust-windows-aarch64-gnullvm-0.52.6
             rust-windows-aarch64-gnullvm-0.53.1
             rust-windows-aarch64-msvc-0.42.2
             rust-windows-aarch64-msvc-0.52.6
             rust-windows-aarch64-msvc-0.53.1
             rust-windows-collections-0.2.0
             rust-windows-collections-0.3.2
             rust-windows-core-0.61.2
             rust-windows-core-0.62.2
             rust-windows-future-0.2.1
             rust-windows-future-0.3.2
             rust-windows-i686-gnu-0.42.2
             rust-windows-i686-gnu-0.52.6
             rust-windows-i686-gnu-0.53.1
             rust-windows-i686-gnullvm-0.52.6
             rust-windows-i686-gnullvm-0.53.1
             rust-windows-i686-msvc-0.42.2
             rust-windows-i686-msvc-0.52.6
             rust-windows-i686-msvc-0.53.1
             rust-windows-implement-0.60.2
             rust-windows-interface-0.59.3
             rust-windows-link-0.1.3
             rust-windows-link-0.2.1
             rust-windows-numerics-0.2.0
             rust-windows-numerics-0.3.1
             rust-windows-registry-0.6.1
             rust-windows-result-0.3.4
             rust-windows-result-0.4.1
             rust-windows-strings-0.4.2
             rust-windows-strings-0.5.1
             rust-windows-sys-0.45.0
             rust-windows-sys-0.52.0
             rust-windows-sys-0.59.0
             rust-windows-sys-0.60.2
             rust-windows-sys-0.61.2
             rust-windows-targets-0.42.2
             rust-windows-targets-0.52.6
             rust-windows-targets-0.53.5
             rust-windows-threading-0.1.0
             rust-windows-threading-0.2.1
             rust-windows-x86-64-gnu-0.42.2
             rust-windows-x86-64-gnu-0.52.6
             rust-windows-x86-64-gnu-0.53.1
             rust-windows-x86-64-gnullvm-0.42.2
             rust-windows-x86-64-gnullvm-0.52.6
             rust-windows-x86-64-gnullvm-0.53.1
             rust-windows-x86-64-msvc-0.42.2
             rust-windows-x86-64-msvc-0.52.6
             rust-windows-x86-64-msvc-0.53.1
             rust-winit-0.30.13.21b8b99
             rust-winnow-1.0.4
             rust-winreg-0.55.0
             rust-wit-bindgen-0.57.1
             rust-wl-clipboard-rs-0.9.4
             rust-writeable-0.6.4
             rust-x11-clipboard-0.9.3
             rust-x11-dl-2.21.0
             rust-x11rb-0.13.2
             rust-x11rb-0.14.0
             rust-x11rb-protocol-0.13.2
             rust-x11rb-protocol-0.14.0
             rust-xattr-1.6.1
             rust-xcursor-0.3.11
             rust-xkbcommon-0.9.0
             rust-xkbcommon-dl-0.4.2
             rust-xkeysym-0.2.1
             rust-xml-rs-0.8.29
             rust-yeslogic-fontconfig-sys-6.0.1
             rust-yoke-0.8.3
             rust-yoke-derive-0.8.4
             rust-zbus-5.19.0
             rust-zbus-6.1.0
             rust-zbus-lockstep-0.5.2
             rust-zbus-lockstep-macros-0.5.2
             rust-zbus-macros-5.19.0
             rust-zbus-macros-6.1.0
             rust-zbus-names-4.3.5
             rust-zbus-utils-6.0.0
             rust-zbus-xml-5.2.1
             rust-zcheapstr-1.1.0
             rust-zeno-0.3.3
             rust-zerocopy-0.8.59
             rust-zerocopy-derive-0.8.59
             rust-zerofrom-0.1.8
             rust-zerofrom-derive-0.1.8
             rust-zeroize-1.9.0
             rust-zerotrie-0.2.5
             rust-zerovec-0.11.8
             rust-zerovec-derive-0.11.6
             rust-zlib-rs-0.6.8
             rust-zmij-1.0.23
             rust-zruntime-0.2.1
             rust-zune-core-0.5.3
             rust-zune-jpeg-0.5.15
             rust-zvariant-5.15.1
             rust-zvariant-derive-5.15.1
             rust-zvariant-utils-4.2.0)))
