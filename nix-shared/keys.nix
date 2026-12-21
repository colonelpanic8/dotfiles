rec {
  giteaSecret = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHRNHlKPGVnOATsbnkPccyK+C15TWGKbBwqNKt0UcQ81 imalison@adele";
  jimiHendnixHostKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIIoHW29TmS5FgK12N+bCXhGWASDdmzqSEA0QxbyGaJ+j jimi-hendnix.local";
  strixiMinajHostKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOYAoN3l15Avweu5fcfcnlRzmFPHtlYIpo02sxBHANZ+ strixy-minaj.local";
  hostKeys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIG3UqIYs/NY0okKuiIO+dU2OM7A8vv3b6//GedagvLoX ryzen-shine.local"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAINFbM1sL/vlDhrqPV1OMIGi4dKG0tMKhWSXx95ccbfyM biskcomp.local"
    jimiHendnixHostKey
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIIaA0tRVTqwBDxY6X03wx+50pbB37y5e8gqFpFMDa/Bj adele.local"
    strixiMinajHostKey
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFTYwBuQ3CNbkj6gAQ0oqxhPlKZ+X6tUaZotccowzjCW justin-bieber-creek.local"
  ];
  kanivanKeys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHEsLV27EteTsuVl1gLAZRCklpMFBMhakKbQ2+MkN5rm JuiceSSH"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAICzGkqGJm+nrMvsrfuWOLVxXHvi0UL1ULJmyfzS9sKpy imalison@biskcomp"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOuO/tc728fKyctlufiehZQuKsD0XDiS/5x7TImk0Ip4 imalison@ivanm-dfinity-razer"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIDt/rcYuGGlXBcRUJvzUCgOW8PNVkJJ5TwEOha1/KGM4 imalison@stevie-nixos"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIJr9kVlYIZIPXfXom4Fi7S2yvp5sWJ6BSM5m3uLh+8y5 imalison@adele"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOOFkA5JZkq8mRd7St0jP2P6WyYYhW2CChmQoY20N45f imalison@ryzen-shine"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAICJ7S93cC2gsu/JbnDsa6X1omJzn1mI6ppKd2k+yV4aD imalison@jimi-hendnix"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIIiZd2FiyTJvuvDh5hH0L3BqZV3E/kwwyau57QD7pz7C cardno:000614590850" # Dfinity Admin
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHOEt0T+Hxxat5tbkD9mSu8T271QjRrLr2EA0rIDXUNL cardno:000614590748" # Dfinity Read-Only
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIMCJ08qswd3OoApAIHQwojEUJ4sre89vSngbM3x5pBP2 imalison@jay-lenovo.local" # Kat's Lenovo Legion
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOVGIGnpkU7HNQ/zl/Ffi562M+laWY9/yIjB63BCMiTS kat@nixcomp.local"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIO3tlMePru6ZlSuf8yUii3N1dy3WwJnSQAt3EgETkctK kat@jay-lenovo.local"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFrOYD3ReFc2+xFUylBFHREcm1lO7BRJGW5JrOoY3I8s ivanm@strixi-minaj"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAINYy93265G59aA1ksckjqlfeHq0vpEpzC8BwqCrpeXdh kat@Kats-Mac-mini.local"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIG60q//rVd2JESQT59XLvLdsH9AdYfQXTkXMjx9pH3xp imalison@justin-bieber-creek"
  ];
  katKeys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIJeLirVLkEa+lTAK1Deib8QJ7qEUE0HzjBhAeF1PsDIe kat@kats-MacBook-Neo"
  ];
  # Not in hostKeys: these hosts only decrypt secrets that name them.
  katsMacbookNeoHostKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIJAqN6CiClqgA28ozWj1FGt8GPRx/9Y9VG+D/YGNxCWv kats-macbook-neo";
  alexandersMacbookAirHostKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFteByp8YTphfqwiYsVfmmQh06IXdbfIi85wYJYtg5wd alexanders-macbook-air";
  msiElliottHostKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAy9LuSLd3zS8nDLazPT2NJkQyU2OIwaJWllZdV3R5Vl msi-elliott";
  marqueeHostKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAICulxkuHjiEj3wvvH8lPHfQO2L122k2FavvzLMR6Ateu marquee";
  rescueKeys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIEa3QDgHe6/QWK+H34a1rR0+gSCj54OORyLovHZc4Eqd imalison@nixos-rescue-usb-2026-08-18"
  ];
  deanKeys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAICDvbEVL+y7eV4+mtxOuHwyomBBQ6uYMesctstua20+e deanwenstrand@deans-mbp-2.lan"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFeXvPyHIYBPtn6QJtOrjlBUsZjDonVRfmWqTTM2ITWx nixos@nixos"
  ];
  alexKeys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIP2SQkJenAX67Ze99SKOVpKDD1XvAZnxQ8RLP0dL/Ej2 alexm@MALISONSERVER"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIMzEQf/e7YhaAtY43+5u8RSdfPzTR9B77lXYRrrDWRv/ alex@alexanders-macbook-air"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIEOGz/k84zmZoBbdWz+Pu0nRPJeP7mO1+Qabl1Hv5tfD alex@msi-elliott"
  ];
  malisonLaptopSshKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIKHJRLIJ4xLlxQIBYrI0O6HeOYjIfSATONxECYTQIb5r alex-fleet@MALISONLAPTOP";
  mikeKeys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIPnXd6c9xwr1yxBmxauj/FF3gnY8G11ospoM8i11mD2n countablecloud.com"
  ];
  andyKeys = [
    "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABAQCqBnDZXcZIMtOTPxg4pJWyMyNp84kpU2uH88aCkrhMBY2TI4dqAXGY4h1DOyOEyQo9nTgyvdlv4M1Hlp5tzfbuapdTWtt36gb+FKpsTUy8dz45fhKJerUszNbVQ+SpZu4ZFN4Nv9eP3AHO+Mzjcvbf666VMDEzZWu2totd7jxyI9PdK78TD5AOi+kGTtbEgqMpJCcZmJlzJ9NJJ2ejhPCRwcfDrShHcfMeEwWL5MmnzT+WstkRwJAM0f9/ks77jWDnB1Eu55rQykU8zVZ1nz1GiXZcxUpm6B0IRhwn8NGH6nVzSLITtO5eJ7LPQR9XNUODpbrsVGNK6jgGql9gZpYp andy@nixos"
  ];
  willKeys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIDqBw9QBC0t1TGu7JdryJ6vX3hkBjNnDLe4GFptN2Y3k willgester@gmail.com"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILgLjW6R+dTEmlUoPfE4GA8gRn93UlcSJqlJP1xw0KWl willgester@gmail.com"
  ];
  loewyKeys = [
    "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABAQDROb8zcXAgqR3xNpStjt8kSL2Tnic+aWVlQRkmmLveay0RDPatHVKiWtscBoFYvL19xwpi692nZjyPAGQBLMquVx8rexHUFVbs6UVM41Y/QV0UZLSlVM7xNl3nL/dQoxT8OC2a9WJThNm41EjFzzKAuUaWqjm4+uEsC9felBIzndlA5/bIn6EUkMb2X8qmOOIOod1UeVZeK0fWMoDdKsHtQjiQrrP4nLjOmrTQ+BF2yUHwFbW6SCQiXT1Jzq4zymnI717ZraTK0nXzl8amLrGGrh36TrR7pv9hWLeNIMCARvOtABMdQmrT1dI4FxLK1uKM696uzfoaZDUn58G2VGrd loewy gitlab"
  ];
  sshClientKeys = kanivanKeys ++ rescueKeys;
  agenixKeys = hostKeys ++ sshClientKeys;
  # Unlock identity is backed up in pass: t3code/fleet-enrollment-age-identity.
  t3codeFleetEnrollmentRecipients = [
    "age17uve8xv09jpn4wsks2njc9nwpaqgvgnvwyxyvy5nfr50fkl0jynqf6tclu"
  ];
  # Alex's phone; identity generated on msi-elliott, backed up in
  # nixos/secrets/t3code-fleet-enrollment-key.alex.age.
  alexT3codeFleetEnrollmentRecipients = [
    "age1cc97qrx0xh90pcul525zl9jeteuct5g6etnpa9n8p29guct9dfzqf0zeq5"
  ];
  # Post-quantum hybrid ML-KEM-768 + X25519 identity for Vaultwarden backups.
  # Secret key generated on jimi-hendnix at ~/.config/age/vaultwarden-backup.txt.
  vaultwardenBackupRecipients = [
    "age1pq13c6u2j2yg6hwgy6gjzn07c6c2e5xwxs3z30gkt8dyxux9c6k94ygjj7kssmpjnm6cr9nef7pxy5zynxnfzuuxs8mhy4nq4n70aqqtcg5dfq0f9yrgvzp9kj686pn056jn8jfr3vdtsk8vpxwmpz4tw59ndzkwrkcqn95xfjjemdydzn2n8jpjql2mjn5ceqycmwtuwqq6qmq2truess8egt3wx440je63krm3g9nwsj9zry7d6g8g2k9nhyt923md0y8qqdwxtfrhqjmps5rv750wpwc0uju2jq87pfyqe85808h5nz8fsjz6xppkd9tsyp2h32eswvmm4ts0qq27q6nzs7y0d9pqzjqqrxwwgjml0wgyuj34putf3pku7pydkytaypk22f3shu8uajnm9ql04ppscfhcwgtp3pkty8hy9dm2ujprkku368w4933rp3vuyf8dmp9ppt8229mjche4p6kgcf6nfchx8fjgn8xfs4z8jj4w6ztpunq5683cgygqrh9wcp25kvx86kgq6gc90e5gjnj3wfejd6u5mr3klaf5lsjj32zxz5gvk7rlwd469lhs2d69fvqw430feemkq4su79rxf6qjwpyx3fy76qz7f4s698czjytgjga4w5m2lzest2j4t8vqwcwwhxdep73x5cnc2y9c2efw3v2v4e6hvx95jmrt3gfy2gsh46sz0g2jyml7kq2uj9y3v7yxz3nq79szcvvndw0fxv39rqx8hx68s9e9ny6mfc74zsrl6tcfucx5w00qw28ldzpvppuufyhvu4azxrmf2hvjl9pveqmzp7q88arc8e4rycm6pygay5m0v0f3v72f95y269fw6tud9v3pzge8daqgejlj422cw23yemmru9hyl3g2nalyxsv6vqj073ywgkfg5fmp3dpw67zayz7mfmkq0k6rnvxftg682y3yxu3s87t7ydfn8ndctfnczard6us7q6xhwah0y2a3j7wsfd7kgwq4v5vyfs398lshv8d5yp03qyrdcjv00a2reqezw79hv7azjqq9k9rutr9sr8y3w3ygc5la7e8yx9sg46ery9lgvmdqkq3azpqgljxj522rdzyz69lj7mfk9ca96r9atazypl5v33k76sh7fy5xcg966qpfua8kzg5nz2m6k6c4xmzcvaveasawu8r7qgghqyjsr94rj6yf9zx26sq08zmfcyd40gtezfxhzt4y34hy0qv5sa29acehgpskcds0g5hj7xysk4avps5chnf9lz0ze72tvvm4ktuv85ymq83cg0zc7k3pyeyl3xpvpytq8njwqcfkdetygsat3er666ydrggzmlr5ylqajlsgs7xnurupzrr3jgdh8jv7vgp4vuzsk9rypctvru8pwjxuq85nde2kwt8ks8yeuaugsmvw3uggryyurzez466fd0t5wyx332v22dm5j5yqdjetjepeggmu26ueqcdgwuj277r0fhvf8xq8zymzjzevmdj6uc60t3ty9hdq0y724c4vmtcd4nnkajqwn9kw4r9vdwzyrwx65nmswgfpd4glqlwwzu24fqf0fj4txlmpy73ly6zcgvud35genyn2yg9c3330z3utsarzarsyh92hqyqzcamcgsdtaw88rp30yh3ys208n2tscezt8z8phyqmyc38s2gsg93vqxcagmztfef66mcjlm2yk56z3e9q9p4t0jku9qeyatynsx08yy653a63c7psu4rrh7lcaune26xk7ved7v55m8cff5wdt64r2tya09rkrm5aw6nts4vscexdvts9fj0xn4ts6z8tuh0j54g6alhpq47jjfxe98x9emscptv8fnuc2rmlf08vrwqxd9at25qpsumls6zqtlpl8zzfeum79tvdpp8yqd8tvlrl7vzew6yyw0gn7uyawpjgsdmtnqt"
  ];
  allKeys = loewyKeys ++ mikeKeys ++ sshClientKeys ++ deanKeys ++ alexKeys ++ hostKeys;
  userKeys = {
    imalison = sshClientKeys;
    kat = sshClientKeys;
    dean = sshClientKeys ++ deanKeys;
    alex = kanivanKeys ++ alexKeys;
    loewy = sshClientKeys ++ loewyKeys;
    ben = benKeys ++ sshClientKeys;
    connor = connorKeys ++ sshClientKeys;
  };
  railbird-sf = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIDozY/3Cd9npaYPCgIn/E7MjW9c7Zb5/wTO5Qi7yRU45 root@railbird-sf"
  ];
  benKeys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAJ6lD0c+frh2vzQjvsrsmJpwM1ovaY59m5NNPml5G+E benjamin.j.corner@gmail.com"
  ];
  connorKeys = [
    "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVANjVzWueCEfMTqeONqN1fb65nUYAfc9c7YQVjWRihT4ZcfWJEsgf2TbBkB/yKh3WhyF6ssTlLuNwuRwH7LtkmiWDp4r3lTePpKf+kfMsPj8/5O3BknjRRv/J4H+bAGu0ITapNIi1J8GUKpiUArQ5gpNflr6eQp+vHSZL4YYdOZBwsUjanLiDc4qPi7rU0DJM8NY/88KttUQV/dxzsxmRX2JcDlaIj5ZnBhvUFifIyQGJTv32O/sG0O4zu6cNsdWZMwfl/PQc4Ylc7qmmRWkGitCfmINsM8v9D8rd5h1thkt50C+9O3ERylhYniRHrPLzasJv5T6SBeO3JPnVSscvhOBmXiaOeLaSI7yyIixpK/H3kBt4rw/fJdYm9tUf+g/i55on8kASs6+oaeAMnnzJJ5z+ApRNUCqCgQ+yw43gwteOVRKfsU4W5aQsgk1unP17Cz2Qb4sgCoEpJywwDg6dk+zBc+u6srmqnVCKYAEVtwL0mdx79b8i3Q0gdtL7xxsfGiZq0cR5Nc6YjpadWG/mXIctRMViPhApcd6qYZYIirG3kx8Rvpv4VBEucIPxMytYwNJEMgjJt/cpjWshyW2FLiLv46oGXZHC9YO8dXh9J2tqiuFVm79Kyl4UwrTEn43FKjXpp7xSMvzfRoHGF8A4PhyPgKChf3htPeXaU/tq5MFzV2TDWl5d0/0fX8xPWKDvYXTGADDxKW6mm+mWDB7KRFZHpptsQ8/RXTgaGua25X5273NnTt2wMYAIEUxY/BJlHku3Ph9vBPolJOyV5GcRSq81zFujynd035twSNcNE7piP6jqtesa1NXXOyS5JB5j6gASVbCJxfuRzNMP1Wp7P5VvVf94HgR3zzMbG5Ik4po+bCQOKERA5hqyxl6nA8yDyXD8iVLN5zWGhAXPTXY9mLxwTmWfV8KEVcwLGJdLIUpM1vbHouhJLqxY9BbT25SgDATiBEOutnSHz/DJnNf1F0GfeMf+/q/EozhnVOA2PbKSxgzxRGktvAgThXE7efQD8xowkYf33kCul5wo1t+4iZF/iOtadWG1JRPjyO8yGYOuWNWgiV8zXyeHxMq8vz6td+2Fv6f6i6FhwCu5FPQiRDxWooH7Ijdp+wHMftJP+qI3vBSRUFKtSHrDv3tdi5EbxPUnxoIWJ5Fy5+PBDeIsftxECdYvY8Mi4I0HYWuCERjAHvhHu/xMpWvMpCh0cLjRX6Z9ixfOEk45jVB0VtGnIsrrHHt1nsZyIyuXOQNYkNNlLSEwxMUAhASCARsBuisf2BaQaN2kNkNGJTX3uknihcQIHu+inTaiiowAKZJgfC1achf2brsRUJHtadMWwq571JszDjaKNBwxenJBdsAhafXIngaH+50JoICOZpO0BvjONv4KPFXCEe0Rq+iSZW9bHWry1YQanU2TpqsH8Ueyl20V7nww+J7Vbk3Wno3EGBWQzNvaCprk8Fk1VYAdcAYiGxQD944RzEUvhf3xnFitGH/mGCFZTqHoHEQgmQsAzIM2RU8Ir02lC5G+1dRlbZbYULDlUVPmQnYEoW3ROD/Y4jx68wMqElSFN9u6GF33JC+D1sca7Ayt7vUzl8BqLS/MTaUBheUwpyEG3mU2sGoRyZbQKsUpapcI0ZrHG5BMBM0utaJzyF4KG7aLowhmdqLM6h3kUb4AHCHPLGRtIbS58cjBazp5oNRc4A93CrguqD4S9msnIbt6vyQg8kSBS6XFfs1TAZ9iWKf/iMp9rez0dtVRKrgfV0cCnGHZX5l3f8cFkTJPq8H+Lpq7JIcLE58en connorsavagereilly@gmail.com"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIDWsljWYaDi4yaQ93TIp6IDyF6mMwah1QPupYtYevhFe connor@marquee"
  ];
  interviewKeys = [
  ];
}
