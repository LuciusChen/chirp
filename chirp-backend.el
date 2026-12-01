;;; chirp-backend.el --- Backend adapters for Chirp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Lucius Chen
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Adapt X web responses into Chirp's normalized model, share short-lived read
;; results, and orchestrate authenticated write workflows.

;;; Code:

(require 'cl-lib)
(require 'puny)
(require 'rx)
(require 'seq)
(require 'parse-time)
(require 'subr-x)
(require 'ucs-normalize)
(require 'warnings)
(require 'chirp-core)
(require 'chirp-x)

(defconst chirp-backend--lists-cache-key '(:lists)
  "Cache key for the authenticated account's list catalog.")

(defconst chirp-backend-long-post-limit 25000
  "Maximum weighted length of a long post.")

(defconst chirp-backend--standard-tweet-weight-limit 280
  "Maximum weighted length routed through CreateTweet.")

(defconst chirp-backend--transformed-url-length 23
  "Weighted length assigned to each URL by X.")

(defconst chirp-backend--weight-one-ranges
  '((#x0000 . #x10ff)
    (#x2000 . #x200d)
    (#x2010 . #x201f)
    (#x2032 . #x2037))
  "Unicode ranges whose ordinary X text weight is one.")

(defconst chirp-backend--emoji-base-ranges
  '((#x2190 . #x21ff)
    (#x2300 . #x23ff)
    (#x2600 . #x27bf)
    (#x1f000 . #x1faff)
    (#x1fc00 . #x1ffff))
  "Unicode ranges recognized as emoji sequence bases.")

(defconst chirp-backend--emoji-bases
  '(#x00a9 #x00ae #x203c #x2049 #x2122 #x2139
           #x3030 #x303d #x3297 #x3299)
  "Individual Unicode code points recognized as emoji sequence bases.")

(defconst chirp-backend--valid-tlds
  (let ((table (make-hash-table :test #'equal :size 1600)))
    (dolist (tld
             (split-string
              (concat
               "aaa aarp abarth abb abbott abbvie abc able abogado abudhabi ac academy "
               "accenture accountant accountants aco active actor ad adac ads adult ae "
               "aeg aero aetna af afamilycompany afl africa ag agakhan agency ai aig "
               "aigo airbus airforce airtel akdn al alfaromeo alibaba alipay allfinanz "
               "allstate ally alsace alstom am americanexpress americanfamily amex amfam "
               "amica amsterdam an analytics android anquan anz ao aol apartments app "
               "apple aq aquarelle ar arab aramco archi army arpa art arte as asda asia "
               "associates at athleta attorney au auction audi audible audio auspost "
               "author auto autos avianca aw aws ax axa az azure ba baby baidu banamex "
               "bananarepublic band bank bar barcelona barclaycard barclays barefoot "
               "bargains baseball basketball bauhaus bayern bb bbc bbt bbva bcg bcn bd "
               "be beats beauty beer bentley berlin best bestbuy bet bf bg bh bharti bi "
               "bible bid bike bing bingo bio biz bj bl black blackfriday blanco "
               "blockbuster blog bloomberg blue bm bms bmw bn bnl bnpparibas bo boats "
               "boehringer bofa bom bond boo book booking boots bosch bostik boston bot "
               "boutique box bq br bradesco bridgestone broadway broker brother brussels "
               "bs bt budapest bugatti build builders business buy buzz bv bw by bz bzh "
               "ca cab cafe cal call calvinklein cam camera camp cancerresearch canon "
               "capetown capital capitalone car caravan cards care career careers cars "
               "cartier casa case caseih cash casino cat catering catholic cba cbn cbre "
               "cbs cc cd ceb center ceo cern cf cfa cfd cg ch chanel channel charity "
               "chase chat cheap chintai chloe christmas chrome chrysler church ci "
               "cipriani circle cisco citadel citi citic city cityeats ck cl claims "
               "cleaning click clinic clinique clothing cloud club clubmed cm cn co "
               "coach codes coffee college cologne com comcast commbank community "
               "company compare computer comsec condos construction consulting contact "
               "contractors cooking cookingchannel cool coop corsica country coupon "
               "coupons courses cpa cr credit creditcard creditunion cricket crown crs "
               "cruise cruises csc cu cuisinella cv cw cx cy cymru cyou cz dabur dad "
               "dance data date dating datsun day dclk dds de deal dealer deals degree "
               "delivery dell deloitte delta democrat dental dentist desi design dev dhl "
               "diamonds diet digital direct directory discount discover dish diy dj dk "
               "dm dnp do docs doctor dodge dog doha domains doosan dot download drive "
               "dtv dubai duck dunlop duns dupont durban dvag dvr dz earth eat ec eco "
               "edeka edu education ee eg eh email emerck energy engineer engineering "
               "enterprises epost epson equipment er ericsson erni es esq estate "
               "esurance et etisalat eu eurovision eus events everbank exchange expert "
               "exposed express extraspace fage fail fairwinds faith family fan fans "
               "farm farmers fashion fast fedex feedback ferrari ferrero fi fiat "
               "fidelity fido film final finance financial fire firestone firmdale fish "
               "fishing fit fitness fj fk flickr flights flir florist flowers flsmidth "
               "fly fm fo foo food foodnetwork football ford forex forsale forum "
               "foundation fox fr free fresenius frl frogans frontdoor frontier ftr "
               "fujitsu fujixerox fun fund furniture futbol fyi ga gal gallery gallo "
               "gallup game games gap garden gay gb gbiz gd gdn ge gea gent genting "
               "george gf gg ggee gh gi gift gifts gives giving gl glade glass gle "
               "global globo gm gmail gmbh gmo gmx gn godaddy gold goldpoint golf goo "
               "goodhands goodyear goog google gop got gov gp gq gr grainger graphics "
               "gratis green gripe grocery group gs gt gu guardian gucci guge guide "
               "guitars guru gw gy hair hamburg hangout haus hbo hdfc hdfcbank health "
               "healthcare help helsinki here hermes hgtv hiphop hisamitsu hitachi hiv "
               "hk hkt hm hn hockey holdings holiday homedepot homegoods homes homesense "
               "honda honeywell horse hospital host hosting hot hoteles hotels hotmail "
               "house how hr hsbc ht htc hu hughes hyatt hyundai ibm icbc ice icu id ie "
               "ieee ifm iinet ikano il im imamat imdb immo immobilien in inc industries "
               "infiniti info ing ink institute insurance insure int intel international "
               "intuit investments io ipiranga iq ir irish is iselect ismaili ist "
               "istanbul it itau itv iveco iwc jaguar java jcb jcp je jeep jetzt jewelry "
               "jio jlc jll jm jmp jnj jo jobs joburg jot joy jp jpmorgan jprs juegos "
               "juniper kaufen kddi ke kerryhotels kerrylogistics kerryproperties kfh kg "
               "kh ki kia kim kinder kindle kitchen kiwi km kn koeln komatsu kosher kp "
               "kpmg kpn kr krd kred kuokgroup kw ky kyoto kz la lacaixa ladbrokes "
               "lamborghini lamer lancaster lancia lancome land landrover lanxess "
               "lasalle lat latino latrobe law lawyer lb lc lds lease leclerc lefrak "
               "legal lego lexus lgbt li liaison lidl life lifeinsurance lifestyle "
               "lighting like lilly limited limo lincoln linde link lipsy live living "
               "lixil lk llc llp loan loans locker locus loft lol london lotte lotto "
               "love lpl lplfinancial lr ls lt ltd ltda lu lundbeck lupin luxe luxury lv "
               "ly ma macys madrid maif maison makeup man management mango map market "
               "marketing markets marriott marshalls maserati mattel mba mc mcd "
               "mcdonalds mckinsey md me med media meet melbourne meme memorial men menu "
               "meo merckmsd metlife mf mg mh miami microsoft mil mini mint mit "
               "mitsubishi mk ml mlb mls mm mma mn mo mobi mobile mobily moda moe moi "
               "mom monash money monster montblanc mopar mormon mortgage moscow moto "
               "motorcycles mov movie movistar mp mq mr ms msd mt mtn mtpc mtr mu museum "
               "mutual mutuelle mv mw mx my mz na nab nadex nagoya name nationwide "
               "natura navy nba nc ne nec net netbank netflix network neustar new "
               "newholland news next nextdirect nexus nf nfl ng ngo nhk ni nico nike "
               "nikon ninja nissan nissay nl no nokia northwesternmutual norton now "
               "nowruz nowtv np nr nra nrw ntt nu nyc nz obi observer off office okinawa "
               "olayan olayangroup oldnavy ollo om omega one ong onion onl online "
               "onyourside ooo open oracle orange org organic orientexpress origins "
               "osaka otsuka ott ovh pa page pamperedchef panasonic panerai paris pars "
               "partners parts party passagens pay pccw pe pet pf pfizer pg ph pharmacy "
               "phd philips phone photo photography photos physio piaget pics pictet "
               "pictures pid pin ping pink pioneer pizza pk pl place play playstation "
               "plumbing plus pm pn pnc pohl poker politie porn post pr pramerica praxi "
               "press prime pro prod productions prof progressive promo properties "
               "property protection pru prudential ps pt pub pw pwc py qa qpon quebec "
               "quest qvc racing radio raid re read realestate realtor realty recipes "
               "red redstone redumbrella rehab reise reisen reit reliance ren rent "
               "rentals repair report republican rest restaurant review reviews rexroth "
               "rich richardli ricoh rightathome ril rio rip rmit ro rocher rocks rodeo "
               "rogers room rs rsvp ru rugby ruhr run rw rwe ryukyu sa saarland safe "
               "safety sakura sale salon samsclub samsung sandvik sandvikcoromant sanofi "
               "sap sapo sarl sas save saxo sb sbi sbs sc sca scb schaeffler schmidt "
               "scholarships school schule schwarz science scjohnson scor scot sd se "
               "search seat secure security seek select sener services ses seven sew sex "
               "sexy sfr sg sh shangrila sharp shaw shell shia shiksha shoes shop "
               "shopping shouji show showtime shriram si silk sina singles site sj sk "
               "ski skin sky skype sl sling sm smart smile sn sncf so soccer social "
               "softbank software sohu solar solutions song sony soy space spiegel sport "
               "spot spreadbetting sr srl srt ss st stada staples star starhub statebank "
               "statefarm statoil stc stcgroup stockholm storage store stream studio "
               "study style su sucks supplies supply support surf surgery suzuki sv "
               "swatch swiftcover swiss sx sy sydney symantec systems sz tab taipei talk "
               "taobao target tatamotors tatar tattoo tax taxi tc tci td tdk team tech "
               "technology tel telecity telefonica temasek tennis teva tf tg th thd "
               "theater theatre tiaa tickets tienda tiffany tips tires tirol tj tjmaxx "
               "tjx tk tkmaxx tl tm tmall tn to today tokyo tools top toray toshiba "
               "total tours town toyota toys tp tr trade trading training travel "
               "travelchannel travelers travelersinsurance trust trv tt tube tui tunes "
               "tushu tv tvs tw tz ua ubank ubs uconnect ug uk um unicom university uno "
               "uol ups us uy uz va vacations vana vanguard vc ve vegas ventures "
               "verisign vermögensberater vermögensberatung versicherung vet vg vi "
               "viajes video vig viking villas vin vip virgin visa vision vista "
               "vistaprint viva vivo vlaanderen vn vodka volkswagen volvo vote voting "
               "voto voyage vu vuelos wales walmart walter wang wanggou warman watch "
               "watches weather weatherchannel webcam weber website wed wedding weibo "
               "weir wf whoswho wien wiki williamhill win windows wine winners wme "
               "wolterskluwer woodside work works world wow ws wtc wtf xbox xerox "
               "xfinity xihuan xin xperia xxx xyz yachts yahoo yamaxun yandex ye "
               "yodobashi yoga yokohama you youtube yt yun za zappos zara zero zip zippo "
               "zm zone zuerich zw ελ ευ бг бел дети ею католик ком мкд мон москва "
               "онлайн орг рус рф сайт срб укр қаз հայ קום ابوظبي اتصالات ارامكو الاردن "
               "البحرين الجزائر السعودية العليان المغرب امارات ایران بارت بازار بيتك "
               "بھارت تونس سودان سورية شبكة عراق عرب عمان فلسطين قطر كاثوليك كوم مصر "
               "مليسيا موبايلي موريتانيا موقع همراه پاکستان ڀارت कॉम नेट भारत भारतम् "
               "भारोत संगठन বাংলা ভারত ভাৰত ਭਾਰਤ ભારત ଭାରତ இந்தியா இலங்கை சிங்கப்பூர் "
               "భారత్ ಭಾರತ ഭാരതം ලංකා คอม ไทย ລາວ გე みんな クラウド グーグル コム ストア セール ファッション "
               "ポイント 世界 中信 中国 中國 中文网 企业 佛山 信息 健康 八卦 公司 公益 台湾 台灣 商城 商店 商标 嘉里 嘉里大酒店 在线 "
               "大众汽车 大拿 天主教 娱乐 家電 工行 广东 微博 慈善 我爱你 手机 手表 招聘 政务 政府 新加坡 新闻 时尚 書籍 机构 淡马锡 游戏 "
               "澳門 点看 珠宝 移动 组织机构 网址 网店 网站 网络 联通 诺基亚 谷歌 购物 通販 集团 電訊盈科 飞利浦 食品 餐厅 香格里拉 香港 "
               "닷넷 닷컴 삼성 한국"))
             table)
      (puthash tld t table)))
  "Top-level domains recognized by X's twitter-text.")

(defconst chirp-backend--tweet-url-regexp
  (rx-let ((latin-accent (in (#x00c0 . #x00d6) (#x00d8 . #x00f6) (#x00f8 . #x00ff)
                             (#x0100 . #x024f) (#x1e00 . #x1eff)))
           (ascii-alnum (in "A-Za-z0-9"))
           (bare-char (or ascii-alnum latin-accent))
           (bare-sub-label (seq (+ bare-char) (* (+ (in "_-")) (+ bare-char))))
           (bare-dom-label (seq (+ bare-char) (* (+ "-") (+ bare-char))))
           (bare-host (seq (* (seq bare-sub-label ".")) bare-dom-label))
           (proto-char (not (in " \t\n\r\f\v" space cntrl punct
                                #x061c (#x200e . #x200f) (#x202a . #x202e)
                                (#x2066 . #x2069) #xfeff #xfffe #xffff)))
           (proto-sub-label (seq (+ proto-char) (* (+ (in "_-")) (+ proto-char))))
           (proto-dom-label (seq (+ proto-char) (* (+ "-") (+ proto-char))))
           (proto-host (seq (* (seq proto-sub-label ".")) proto-dom-label))
           (punycode-tld (seq "xn--" (+ ascii-alnum) (* (seq "-" (+ ascii-alnum)))))
           (ascii-tld (or punycode-tld (>= 2 (in "A-Za-z"))))
           (idn-tld (regexp (let (idns)
                              (maphash (lambda (tld _)
                                         (when (string-match-p "[^[:ascii:]]" tld)
                                           (push tld idns)))
                                       chirp-backend--valid-tlds)
                              (regexp-opt idns))))
           (port (opt ":" (+ digit)))
           (path-char (or (in "A-Za-z0-9!*';:=+,.$%#[]_~&|@()/-"
                              (#x0400 . #x052f)
                              (#x2010 . #x2015))
                          latin-accent))
           (query-char (in "A-Za-z0-9!?*'();:&=+$/%#[]_.,~|@-"))
           (proto-path (seq (opt "/" (* path-char))
                            (opt "?" (* query-char))
                            (opt "#" (* (or path-char "?")))))
           (bare-path (opt "/" (* path-char)
                           (opt "?" (* query-char))
                           (opt "#" (* (or path-char "?")))))
           (tld-end (or string-end
                        (not (in "A-Za-z0-9@+_.-"))
                        (seq "." (or string-end (not alnum))))))
    (rx (or
         (seq (or string-start (not (in "A-Za-z0-9@＠$#＃_")))
              (group-n 1 "http" (opt "s") "://"
                       (group-n 3 proto-host "." (or idn-tld ascii-tld))
                       port proto-path)
              tld-end)
         (seq (or string-start (not (in "A-Za-z0-9@＠$#＃_./-")))
              (group-n 2 (group-n 3 bare-host "." (or idn-tld ascii-tld))
                       port bare-path)
              tld-end))))
  "Linear-time URL regexp used only for tweet operation routing.")

(defconst chirp-backend--tweet-features
  '(("rweb_cashtags_enabled" . t)
    ("profile_label_improvements_pcf_label_in_post_enabled" . t)
    ("responsive_web_profile_redirect_enabled" . t)
    ("creator_subscriptions_tweet_preview_api_enabled" . t)
    ("responsive_web_graphql_timeline_navigation_enabled" . t)
    ("communities_web_enable_tweet_community_results_fetch" . t)
    ("c9s_tweet_anatomy_moderator_badge_enabled" . t)
    ("rweb_cashtags_composer_attachment_enabled" . t)
    ("responsive_web_jetfuel_frame" . t)
    ("responsive_web_grok_share_attachment_enabled" . t)
    ("responsive_web_grok_annotations_enabled" . t)
    ("articles_preview_enabled" . t)
    ("responsive_web_edit_tweet_api_enabled" . t)
    ("graphql_is_translatable_rweb_tweet_is_translatable_enabled" . t)
    ("view_counts_everywhere_api_enabled" . t)
    ("longform_notetweets_consumption_enabled" . t)
    ("responsive_web_twitter_article_tweet_consumption_enabled" . t)
    ("content_disclosure_indicator_enabled" . t)
    ("content_disclosure_ai_generated_indicator_enabled" . t)
    ("responsive_web_grok_show_grok_translated_post" . t)
    ("responsive_web_grok_analysis_button_from_backend" . t)
    ("freedom_of_speech_not_reach_fetch_enabled" . t)
    ("standardized_nudges_misinfo" . t)
    ("tweet_with_visibility_results_prefer_gql_limited_actions_policy_enabled" . t)
    ("longform_notetweets_rich_text_read_enabled" . t)
    ("responsive_web_grok_image_annotation_enabled" . t)
    ("responsive_web_grok_imagine_annotation_enabled" . t)
    ("responsive_web_grok_community_note_auto_translation_is_enabled" . t))
  "Feature switches documented for current tweet GraphQL operations.")

(defconst chirp-backend--timeline-field-toggles
  '(("withPayments" . t)
    ("withAuxiliaryUserLabels" . t)
    ("withArticleRichContentState" . t)
    ("withArticlePlainText" . t)
    ("withArticleSummaryText" . t)
    ("withArticleVoiceOver" . t)
    ("withGrokAnalyze" . t)
    ("withDisallowedReplyControls" . t))
  "Field toggles documented for HomeTimeline operations.")

(defconst chirp-backend--note-tweet-features
  (append '(("longform_notetweets_creation_enabled" . t) ("longform_notetweets_richtext_consumption_enabled" . t))
          chirp-backend--tweet-features)
  "Feature switches required by CreateNoteTweet.")

(defconst chirp-backend--user-features
  '(("hidden_profile_subscriptions_enabled" . t)
    ("rweb_tipjar_consumption_enabled" . t)
    ("responsive_web_graphql_exclude_directive_enabled" . t)
    ("subscriptions_verification_info_is_identity_verified_enabled" . t)
    ("subscriptions_verification_info_verified_since_enabled" . t)
    ("highlights_tweets_tab_ui_enabled" . t)
    ("responsive_web_twitter_article_notes_tab_enabled" . t)
    ("subscriptions_feature_can_gift_premium" . t)
    ("creator_subscriptions_tweet_preview_api_enabled" . t)
    ("responsive_web_graphql_timeline_navigation_enabled" . t))
  "Feature switches used to resolve an X profile.")

(defconst chirp-backend--pin-features
  '(("profile_label_improvements_pcf_label_in_post_enabled" . t)
    ("responsive_web_profile_redirect_enabled" . t)
    ("responsive_web_graphql_timeline_navigation_enabled" . t))
  "Feature switches for reading and updating timeline pins.")

(defconst chirp-backend--operations
  `((home
     :query-id "wp06oo3fRGU4P1sK8rECqQ" :name "HomeTimeline"
     :features ,chirp-backend--tweet-features
     :field-toggles ,chirp-backend--timeline-field-toggles)
    (following
     :query-id "BLQWpfVqtgBqAqwRRJcJjA" :name "HomeLatestTimeline"
     :features ,chirp-backend--tweet-features
     :field-toggles ,chirp-backend--timeline-field-toggles)
    (user
     :query-id "1VOOyvKkiI3FMmkeDNxM9A" :name "UserByScreenName"
     :features ,chirp-backend--user-features)
    (profile-following
     :query-id "eDqlbOS46zda8jDT8dEQ_Q" :name "Following"
     :features ,chirp-backend--tweet-features)
    (followers
     :query-id "Xe3y9_ndZ9-RtWz8zd_wpg" :name "Followers"
     :features ,chirp-backend--tweet-features)
    (viewer
     :query-id "5XShkXk2oO2J7SYmTu6pvw" :name "Viewer"
     :features (("profile_label_improvements_pcf_label_in_post_enabled" . t)
                ("responsive_web_profile_redirect_enabled" . t)
                ("creator_subscriptions_tweet_preview_api_enabled" . t)
                ("responsive_web_graphql_timeline_navigation_enabled" . t)))
    (user-tweets
     :query-id "q6xj5bs0hapm9309hexA_g" :name "UserTweets"
     :features ,chirp-backend--tweet-features)
    (user-replies
     :query-id "fpl-c0_APDI3nZ1CeeBMbg" :name "UserRepliesTimeline"
     :features ,chirp-backend--tweet-features
     :field-toggles (("withPayments" . :json-false) ("withArticlePlainText" . :json-false)))
    (user-highlights
     :query-id "70Yf8aSyhGOXaKRLJdVA2A" :name "UserHighlightsTweets"
     :features ,chirp-backend--tweet-features)
    (user-media
     :query-id "1H9ibIdchWO0_vz3wJLDTA" :name "UserMedia"
     :features ,chirp-backend--tweet-features)
    (likes
     :query-id "lIDpu_NWL7_VhimGGt0o6A" :name "Likes"
     :features ,chirp-backend--tweet-features)
    (search
     :query-id "VhUd6vHVmLBcw0uX-6jMLA" :name "SearchTimeline" :method post :query t
     :features ,chirp-backend--tweet-features)
    (bookmarks
     :query-id "2neUNDqrrFzbLui8yallcQ" :name "Bookmarks"
     :features ,chirp-backend--tweet-features)
    (notifications
     :query-id "-S_pMlnJKTY3uUdlVKpK9w" :name "NotificationsTimeline"
     :features ,chirp-backend--tweet-features)
    (list
     :query-id "RlZzktZY_9wJynoepm8ZsA" :name "ListLatestTweetsTimeline"
     :features ,chirp-backend--tweet-features)
    (pinned :query-id "8J1r9u3VjUveEdTY4WUTwQ" :name "PinnedTimelines"
            :features ,chirp-backend--pin-features)
    (timeline-menu :query-id "9GXlcvTyuEyONW2ua63Zfw" :name "PinnedTimelinesManagementSheetQuery")
    (update-pins :query-id "J6-7gyMkcVWna0u0KkPU7g" :name "UpdatePinnedTimelines"
                 :method post :features ,chirp-backend--pin-features)
    (community :query-id "bKYFeT4aNUQDMHx4gyXIoQ" :name "CommunityTweetsTimeline"
               :features ,chirp-backend--tweet-features
               :field-toggles ,chirp-backend--timeline-field-toggles)
    (thread
     :query-id "XMOz5h24KAZ86qKffKTLdQ" :name "TweetDetail"
     :features ,chirp-backend--tweet-features
     :field-toggles (("withArticleRichContentState" . t)))
    (article
     :query-id "GZsN2Pc4knAoit6pXa4HSA" :name "TweetResultByRestId"
     :features ,chirp-backend--tweet-features
     :field-toggles (("withArticleRichContentState" . t)
                     ("withArticlePlainText" . t)))
    (create-tweet
     :query-id "l4hk8uVGvR-a8kzQ4nOhPA" :name "CreateTweet" :method post
     :features ,(append '(("post_ctas_fetch_enabled" . t)
                          ("responsive_web_grok_analyze_post_followups_enabled" . t)
                          ("responsive_web_nested_quote_preview_enabled" . t)
                          ("rweb_sports_post_context_enabled" . t)
                          ("x_elections_post_context_enabled" . t))
                        (cl-remove "creator_subscriptions_tweet_preview_api_enabled"
                                   chirp-backend--tweet-features :key #'car :test #'equal)))
    (create-note-tweet
     :query-id "dAlh5Gh9rR5pKk4HU4vW8g" :name "CreateNoteTweet" :method post
     :features ,chirp-backend--note-tweet-features)
    (delete-tweet
     :query-id "VaenaVgh5q5ih7kvyVjgtg" :name "DeleteTweet" :method post)
    (favorite
     :query-id "lI07N6Otwv1PhnEgXILM7A" :name "FavoriteTweet" :method post)
    (unfavorite
     :query-id "ZYKSe-w7KEslx3JhSIk5LA" :name "UnfavoriteTweet" :method post)
    (retweet
     :query-id "ojPdsZsimiJrUGLR1sjUtA" :name "CreateRetweet" :method post)
    (unretweet
     :query-id "iQtK4dl5hBmXewYZuEOKVw" :name "DeleteRetweet" :method post)
    (bookmark
     :query-id "aoDbu3RHznuiSkQ9aNM67Q" :name "CreateBookmark" :method post)
    (unbookmark
     :query-id "Wlmlj2-xzyS1GN3a6cj-mQ" :name "DeleteBookmark" :method post))
  "Persisted X web operations used by Chirp's direct backend.")

(defconst chirp-backend--user-timeline-paths
  '(("data" "user" "result" "timeline" "timeline")
    ("data" "user" "result" "timeline_v2" "timeline"))
  "Alternative paths to an X user timeline object.")

(defun chirp-backend--operation (key)
  "Return the persisted X operation identified by KEY."
  (or (cdr (assq key chirp-backend--operations))
      (error "Unknown X operation: %S" key)))

(defcustom chirp-backend-read-cache-ttl 15
  "Seconds to keep successful thread/profile/article reads in memory.

When zero or negative, the in-memory read cache is disabled."
  :type 'number
  :group 'chirp)

(defvar chirp-backend--read-cache (make-hash-table :test #'equal)
  "In-memory cache for successful Chirp read responses.")

(defvar chirp-backend--pending-read-requests (make-hash-table :test #'equal)
  "Map cache keys to queued Chirp read callbacks while a request is in flight.")

(defvar chirp-backend--read-session nil
  "Session owning the cached and pending reads.")

(defvar chirp-backend--read-session-generation 0
  "Monotonic counter incremented when the active read session changes.")

(defvar chirp-backend--viewer-identity nil
  "Cached `(SESSION-KEY . HANDLE)' pair from the most recent `whoami' response.")

(defun chirp-backend-clear-cache (&optional session-change)
  "Clear the read cache and detach in-flight work, dropping it on SESSION-CHANGE."
  (interactive)
  (when session-change
    (cl-incf chirp-backend--read-session-generation)
    (setq chirp-backend--viewer-identity nil))
  (chirp-cache-clear chirp-backend--read-cache)
  (clrhash chirp-backend--pending-read-requests))

(defun chirp-backend--normalize-handle (handle)
  "Return HANDLE normalized for cache lookup."
  (downcase (string-remove-prefix "@" (format "%s" handle))))

(defun chirp-backend--tweet-id-from-target (target)
  "Return a likely tweet id extracted from TARGET, or nil."
  (cond
   ((null target) nil)
   ((and (stringp target)
         (string-match "/status/\\([0-9]+\\)" target))
    (match-string 1 target))
   ((stringp target)
    target)
   ((listp target)
    (or (plist-get target :id)
        (and-let* ((url (plist-get target :url)))
          (chirp-backend--tweet-id-from-target url))))
   (t
    (format "%s" target))))

(defun chirp-backend--article-cache-key (tweet-id)
  "Return the cache key for TWEET-ID article fetches."
  (list :article (format "%s" tweet-id)))

(defun chirp-backend-list-id (target)
  "Return a likely list id extracted from TARGET, or TARGET as-is."
  (let ((text (string-trim (format "%s" target))))
    (if (string-match "/lists?/\\([0-9]+\\)" text)
        (match-string 1 text)
      text)))

(defun chirp-backend--invalidate-pages (kind target)
  "Forget cached and pending pages for KIND and TARGET across page sizes."
  (dolist (table (list chirp-backend--read-cache
                       chirp-backend--pending-read-requests))
    (maphash (lambda (key _)
               (when (and (eq (car key) kind) (equal (cadr key) target))
                 (remhash key table)))
             table)))

(defun chirp-backend-invalidate-thread (tweet-or-url)
  "Drop cached thread and article data for TWEET-OR-URL."
  (when-let* ((id (chirp-backend--tweet-id-from-target tweet-or-url)))
    (chirp-backend--invalidate-pages :thread id)
    (chirp-backend-invalidate-article id)))

(defun chirp-backend-invalidate-article (tweet-id)
  "Drop cached and pending article data for TWEET-ID."
  (let ((key (chirp-backend--article-cache-key tweet-id)))
    (remhash key chirp-backend--read-cache)
    (remhash key chirp-backend--pending-read-requests)))

(defun chirp-backend-invalidate-user (handle)
  "Drop cached profile metadata, posts, and user lists for HANDLE."
  (chirp-backend--invalidate-pages :user (chirp-backend--normalize-handle handle)))

(defun chirp-backend--cache-entry-live-p (entry now)
  "Return non-nil when cached ENTRY is still fresh at NOW."
  (and entry
       (> chirp-backend-read-cache-ttl 0)
       (numberp (plist-get entry :expires-at))
       (> (plist-get entry :expires-at) now)))

(defun chirp-backend--cached-result (key)
  "Return KEY's cached result plist, or nil when absent or expired."
  (let* ((now (float-time))
         (entry (gethash key chirp-backend--read-cache)))
    (cond
     ((chirp-backend--cache-entry-live-p entry now)
      entry)
     (entry
      (remhash key chirp-backend--read-cache)
      nil)
     (t nil))))

(defun chirp-backend--dispatch-read (requesters outcome &rest args)
  "Notify REQUESTERS of OUTCOME (`success' or `error') with ARGS."
  (let ((shared (cdr requesters)))
    (dolist (requester requesters)
      (condition-case err
          (if-let* ((callback (if (eq outcome 'success)
                                  (car requester)
                                (cdr requester))))
              (apply callback (if shared (copy-tree args) args))
            (message "%s" (car args)))
        (error
         (display-warning 'chirp-backend
                          (format "Read callback failed: %s" (error-message-string err))))))))

(defun chirp-backend--cached-read (key fetcher callback &optional errback)
  "Fetch KEY via FETCHER and serve CALLBACK from the short-lived read cache.

A nil KEY fetches without caching or coalescing.  ERRBACK handles failures.
FETCHER is called with success and error callbacks."
  (when key
    (let ((session (chirp-x-session-key)))
      (unless (equal session chirp-backend--read-session)
        (chirp-backend-clear-cache t)
        (setq chirp-backend--read-session session))))
  (let ((entry (and key (chirp-backend--cached-result key)))
        (pending (gethash key chirp-backend--pending-read-requests))
        (waiters (list (cons callback errback))))
    (cond
     ((null key) (funcall fetcher callback (or errback #'chirp--message-error)))
     (entry (funcall callback (copy-tree (plist-get entry :value))
                     (copy-tree (plist-get entry :envelope))))
     (pending (nconc (plist-get pending :waiters) waiters))
     (t
      (let ((session-generation chirp-backend--read-session-generation)
            (request (list :waiters waiters :consumed nil)))
        (puthash key request chirp-backend--pending-read-requests)
        (cl-labels
            ((take-waiters ()
               (unless (plist-get request :consumed)
                 (plist-put request :consumed t)
                 (let ((current (eq request (gethash key chirp-backend--pending-read-requests))))
                   (when current
                     (remhash key chirp-backend--pending-read-requests))
                   (when (= session-generation chirp-backend--read-session-generation)
                     (cons current (plist-get request :waiters))))))
             (fail (reason)
               (when-let* ((active (cdr (take-waiters))))
                 (chirp-backend--dispatch-read active 'error reason))))
          (condition-case err
              (funcall
               fetcher
               (lambda (value envelope)
                 (when-let* ((taken (take-waiters)))
                   (when (and (car taken) (> chirp-backend-read-cache-ttl 0))
                     (let ((now (float-time)))
                       (when (>= (hash-table-count chirp-backend--read-cache) 64)
                         (chirp-cache-sweep
                          chirp-backend--read-cache
                          (lambda (_ entry)
                            (not (chirp-backend--cache-entry-live-p entry now)))))
                       (chirp-cache-put key
                                        (list :value (copy-tree value)
                                              :envelope (copy-tree envelope)
                                              :expires-at (+ now chirp-backend-read-cache-ttl))
                                        chirp-backend--read-cache)))
                   (chirp-backend--dispatch-read (cdr taken) 'success value envelope)))
               #'fail)
            (error (fail (error-message-string err))))))))))

(defun chirp-backend--codepoint-in-ranges-p (codepoint ranges)
  "Return non-nil when CODEPOINT belongs to one of RANGES."
  (cl-some (lambda (range) (<= (car range) codepoint (cdr range))) ranges))

(defun chirp-backend--emoji-base-p (codepoint)
  "Return non-nil when CODEPOINT can start an emoji sequence."
  (or (memq codepoint chirp-backend--emoji-bases)
      (chirp-backend--codepoint-in-ranges-p
       codepoint chirp-backend--emoji-base-ranges)))

(defun chirp-backend--consume-emoji-suffix (text index limit)
  "Return the end of emoji suffix characters in TEXT from INDEX to LIMIT."
  (while (and (< index limit)
              (let ((codepoint (aref text index)))
                (or (memq codepoint '(#xfe0e #xfe0f))
                    (<= #x1f3fb codepoint #x1f3ff)
                    (<= #xe0020 codepoint #xe007f))))
    (setq index (1+ index)))
  index)

(defun chirp-backend--registered-emoji-sequence-end (text index)
  "Return the registered Unicode emoji sequence end in TEXT at INDEX."
  (let ((rules (char-table-range composition-function-table
                                 (aref text index)))
        end)
    (dolist (rule rules end)
      (when (and (vectorp rule)
                 (> (length rule) 2)
                 (stringp (aref rule 0))
                 (memq (aref rule 2) '(compose-gstring-for-graphic compose-gstring-and-emoji)))
        (save-match-data
          (when (and (string-match (aref rule 0) text index)
                     (= (match-beginning 0) index))
            (setq end (max (or end 0) (match-end 0)))))))))

(defun chirp-backend--emoji-sequence-end (text index limit)
  "Return the emoji sequence end in TEXT at INDEX before LIMIT, or nil."
  (let ((codepoint (aref text index)))
    (cond
     ((memq codepoint '(35 42 48 49 50 51 52 53 54 55 56 57))
      (let ((cursor (1+ index)))
        (when (and (< cursor limit) (= (aref text cursor) #xfe0f))
          (setq cursor (1+ cursor)))
        (and (< cursor limit)
             (= (aref text cursor) #x20e3)
             (1+ cursor))))
     ((<= #x1f1e6 codepoint #x1f1ff)
      (if (and (< (1+ index) limit)
               (<= #x1f1e6 (aref text (1+ index)) #x1f1ff))
          (+ index 2)
        (1+ index)))
     ((chirp-backend--emoji-base-p codepoint)
      (or (let ((registered-end
                 (chirp-backend--registered-emoji-sequence-end text index)))
            (and registered-end
                 (<= registered-end limit)
                 registered-end))
          (chirp-backend--consume-emoji-suffix
           text (1+ index) limit))))))

(defun chirp-backend--tweet-character-weight (codepoint)
  "Return X's ordinary text weight for CODEPOINT."
  (if (chirp-backend--codepoint-in-ranges-p
       codepoint chirp-backend--weight-one-ranges)
      1
    2))

(defun chirp-backend--weighted-text-segment (text start end)
  "Return X's weighted length for TEXT between START and END."
  (let ((index start)
        (weight 0))
    (while (< index end)
      (let ((cp (aref text index)))
        ;; Skip emoji matching for ASCII except keycap starters (#, *, 0-9).
        (if (and (< cp 128)
                 (not (or (= cp ?#) (= cp ?*) (<= ?0 cp ?9))))
            (setq weight (1+ weight)
                  index (1+ index))
          (if-let* ((emoji-end
                     (chirp-backend--emoji-sequence-end text index end)))
              (setq weight (+ weight 2)
                    index emoji-end)
            (setq weight
                  (+ weight
                     (chirp-backend--tweet-character-weight cp))
                  index (1+ index))))))
    weight))

(defun chirp-backend--trim-tweet-url-end (text start end)
  "Return URL END in TEXT after trimming prose punctuation from START."
  (while (and (> end start)
              (memq (aref text (1- end))
                    '(46 44 33 63 58 59 39 34)))
    (setq end (1- end)))
  (dolist (pair '((40 . 41) (91 . 93) (123 . 125)))
    (while (and (> end start)
                (= (aref text (1- end)) (cdr pair))
                (> (cl-count (cdr pair) text :start start :end end)
                   (cl-count (car pair) text :start start :end end)))
      (setq end (1- end))))
  end)

(defun chirp-backend--valid-url-host-p (host)
  "Return non-nil when HOST has a valid TLD and Punycode DNS label lengths."
  (when (and (<= (length host) 255)
             (not (string-match-p "\\(?:\\`\\|\\.\\)xn--[^.]*[^[:ascii:]]" host)))
    (let* ((lower (downcase host))
           (tld (car (last (split-string lower "\\.")))))
      (when (or (gethash tld chirp-backend--valid-tlds)
                (string-prefix-p "xn--" tld))
        (let ((encoded (if (string-match-p "[^[:ascii:]]" lower)
                           (puny-encode-domain lower)
                         lower)))
          (and (<= (length encoded) 255)
               (cl-loop for label in (split-string encoded "\\.")
                        always (<= (length label) 63))))))))

(defun chirp-backend--tweet-url-spans (text)
  "Return likely URL (START . END) spans in TEXT."
  (let ((case-fold-search t)
        (cursor 0)
        spans)
    (while (and (< cursor (length text))
                (string-match chirp-backend--tweet-url-regexp text cursor))
      (let* ((proto-p (match-beginning 1))
             (start (or proto-p (match-beginning 2)))
             (end (or (match-end 1) (match-end 2)))
             (host (match-string 3 text))
             (host-start (match-beginning 3))
             (trimmed
              (cond
               ((chirp-backend--valid-url-host-p host)
                (chirp-backend--trim-tweet-url-end text start end))
               ((and proto-p
                     (string-match
                      "\\`\\([A-Za-z0-9._-]+\\.[A-Za-z]\\{2,\\}\\)[^[:ascii:]]"
                      host))
                (let ((prefix (match-string 1 host)))
                  (and (not (string-match-p
                             "\\(?:\\`\\|\\.\\)[-_]\\|[-_]\\(?:\\.\\|\\'\\)"
                             prefix))
                       (chirp-backend--valid-url-host-p prefix)
                       (+ host-start (length prefix))))))))
        (when (and trimmed
                   (string-match
                    "\\`https?://t\\.co/\\([A-Za-z0-9]+\\)\\(?:\\?.*\\)?"
                    (substring text start trimmed)))
          (setq trimmed (and (<= (- (match-end 1) (match-beginning 1)) 40)
                             (+ start (match-end 0)))))
        (if (and trimmed (> trimmed start))
            (progn
              (push (cons start trimmed) spans)
              (setq cursor (max (1+ start) trimmed)))
          (setq cursor (max (1+ start) end)))))
    (nreverse spans)))

(defun chirp-backend-tweet-weighted-length (text)
  "Return the X weighted length used to select a create operation for TEXT."
  (let* ((normalized (ucs-normalize-NFC-string text))
         (cursor 0)
         (weight 0))
    (dolist (span (chirp-backend--tweet-url-spans normalized))
      (setq weight
            (+ weight
               (chirp-backend--weighted-text-segment
                normalized cursor (car span))
               chirp-backend--transformed-url-length)
            cursor (cdr span)))
    (+ weight
       (chirp-backend--weighted-text-segment
        normalized cursor (length normalized)))))

(defun chirp-backend--compose-variables
    (kind text target-id media-ids note-tweet-p &optional target-handle)
  "Build X create variables for KIND, TEXT, TARGET-ID, and MEDIA-IDS.

When NOTE-TWEET-P is non-nil, include the long-form-only variables.  Optional
TARGET-HANDLE formats quote attachment URLs with the author's handle."
  (let ((variables
         `(("tweet_text" . ,text)
           ("media" .
            (("media_entities" .
              ,(vconcat
                (mapcar
                 (lambda (media-id)
                   `(("media_id" . ,media-id) ("tagged_users" . [])))
                 media-ids)))
             ("possibly_sensitive" . :json-false)))
           ("semantic_annotation_ids" . [])
           ("dark_request" . :json-false)
           ("includePromotedContent" . :json-false))))
    (pcase kind
      ('reply
       (push `("reply" .
               (("in_reply_to_tweet_id" . ,target-id)
                ("exclude_reply_user_ids" . [])))
             variables))
      ('quote
       (let ((handle (and (stringp target-handle)
                          (let ((clean (string-remove-prefix "@" (string-trim target-handle))))
                            (and (string-match-p "\\`[A-Za-z0-9_]+\\'" clean)
                                 clean)))))
         (push `("attachment_url" . ,(format "https://x.com/%s/status/%s"
                                             (or handle "i") target-id))
               variables))))
    (when note-tweet-p
      (push '("disallowed_reply_options" . nil) variables))
    variables))

(defun chirp-backend--upload-compose-media (files callback errback)
  "Upload FILES sequentially and call CALLBACK with their media IDs.

ERRBACK receives the first failure, including a session change during upload."
  (let ((session (and files (chirp-x-session-key))))
    (cl-labels ((upload (remaining ids)
                  (if (null remaining)
                      (funcall callback (nreverse ids))
                    (chirp-x-upload-media
                     (car remaining)
                     (lambda (id)
                       (if (equal session (chirp-x-session-key))
                           (upload (cdr remaining) (cons id ids))
                         (funcall errback "X session changed during media upload")))
                     :errback errback))))
      (upload files nil))))

(defun chirp-backend--validate-post (text attachments)
  "Validate TEXT and ATTACHMENTS and return the weighted length of the post."
  (unless (and (stringp text) (or attachments (not (string-blank-p text))))
    (user-error "Add text or attach an image"))
  (let ((weight (chirp-backend-tweet-weighted-length text)))
    (when (> weight chirp-backend-long-post-limit)
      (user-error "Post exceeds the %d-character limit" chirp-backend-long-post-limit))
    weight))

(cl-defun chirp-backend-compose
    (&key kind text target-id target-handle attachments callback errback)
  "Publish a KIND draft containing TEXT and ATTACHMENTS through X.

KIND is `post', `reply', or `quote'.  TARGET-ID is required for replies and
quotes; optional TARGET-HANDLE sets the author path on quote URLs.  CALLBACK
receives a plist containing the created tweet ID and the raw GraphQL envelope.
ERRBACK receives upload or create failures.  Create and upload mutations are
never retried automatically."
  (unless (functionp callback)
    (error "Compose callback is not callable"))
  (let ((error-fn (or errback (lambda (message) (message "%s" message)))))
    (unless (functionp error-fn)
      (error "Compose error callback is not callable"))
    (condition-case err
        (let ((weight (chirp-backend--validate-post text attachments)))
          (unless (memq kind '(post reply quote))
            (error "Compose kind is invalid: %S" kind))
          (when (memq kind '(reply quote))
            (unless (and target-id
                         (string-match-p "\\`[0-9]+\\'"
                                         (format "%s" target-id)))
              (error "%s requires a numeric target tweet ID"
                     (capitalize (symbol-name kind)))))
          (unless (and (listp attachments) (<= (length attachments) 4))
            (error "Compose attachments must contain at most four files"))
          (dolist (file attachments)
            (unless (and (stringp file) (file-regular-p file)
                         (file-readable-p file))
              (error "Image file is not readable: %s" file)))
          (chirp-backend--upload-compose-media
           attachments
           (lambda (media-ids)
             (let* ((note-tweet-p
                     (> weight chirp-backend--standard-tweet-weight-limit))
                    (operation-key
                     (if note-tweet-p 'create-note-tweet 'create-tweet))
                    (variables
                     (chirp-backend--compose-variables
                      kind text (and target-id (format "%s" target-id))
                      media-ids note-tweet-p target-handle)))
               (chirp-x-graphql-request
                (chirp-backend--operation operation-key)
                variables
                (lambda (payload)
                  (if-let* ((tweet-id
                             (chirp-x-created-tweet-id payload)))
                      (funcall callback (list :id tweet-id) payload)
                    (funcall error-fn (chirp-x-unknown-write-outcome
                                       "X did not return a created tweet ID"))))
                :errback error-fn)))
           error-fn))
      (error
       (funcall error-fn (error-message-string err))
       nil))))

(defun chirp-backend--mutation-request (args)
  "Return a direct X mutation request for action ARGS, or nil."
  (pcase (car args)
    ("like"
     (list :operation 'favorite
           :variables `(("tweet_id" . ,(cadr args)))))
    ("unlike"
     (list :operation 'unfavorite
           :variables `(("tweet_id" . ,(cadr args))
                        ("dark_request" . :json-false))))
    ("retweet"
     (list :operation 'retweet
           :variables `(("tweet_id" . ,(cadr args))
                        ("dark_request" . :json-false))))
    ("unretweet"
     (list :operation 'unretweet
           :variables `(("source_tweet_id" . ,(cadr args))
                        ("dark_request" . :json-false))))
    ("bookmark"
     (list :operation 'bookmark
           :variables `(("tweet_id" . ,(cadr args)))))
    ("unbookmark"
     (list :operation 'unbookmark
           :variables `(("tweet_id" . ,(cadr args)))))
    ("delete"
     (list :operation 'delete-tweet
           :variables `(("tweet_id" . ,(cadr args))
                        ("dark_request" . :json-false))))))

(defun chirp-backend--relationship-request
    (command handle callback &optional errback)
  "Run follow relationship COMMAND for HANDLE and call CALLBACK.
ERRBACK receives request failures."
  (let ((session (chirp-x-session-key))
        (error-fn (or errback (lambda (message) (message "%s" message)))))
    (if (not (and (stringp handle) (not (string-empty-p handle))))
        (funcall error-fn "Follow action requires a user handle")
      (chirp-backend-user
       handle
       (lambda (user _envelope)
         (let ((user-id (plist-get user :id)))
           (cond
            ((not (equal session (chirp-x-session-key)))
             (funcall error-fn "X account changed"))
            ((not (and user-id (string-match-p "\\`[0-9]+\\'" user-id)))
             (funcall error-fn "X profile did not include a numeric user ID"))
            (t
             (chirp-x-api-request
              'web
              (format "1.1/friendships/%s.json"
                      (if (equal command "follow") "create" "destroy"))
              (lambda (payload)
                (funcall callback payload nil))
              :method 'post
              :form `(("user_id" . ,user-id)
                      ("include_profile_interstitial_type" . "1"))
              :errback error-fn)))))
       error-fn))))

(defun chirp-backend-block-state (handle callback errback)
  "Read the signed-in account's block state for HANDLE.
Call CALLBACK with `blocked' or `unblocked', or ERRBACK with a failure."
  (chirp-x-api-request
   'web "1.1/friendships/lookup.json"
   (lambda (rows)
     (let* ((row (car rows))
            (connections (assoc-string "connections" row)))
       (if (and connections
                (string-equal-ignore-case handle (or (chirp-get row "screen_name") "")))
           (funcall callback (if (member "blocking" (cdr connections)) 'blocked 'unblocked))
         (funcall errback (format "X did not return the relationship for @%s" handle)))))
   :query `(("screen_name" . ,handle)) :errback errback))

(defun chirp-backend-request (args callback &optional errback)
  "Run direct backend action ARGS and call CALLBACK.

ERRBACK receives a single human-readable string."
  (let ((error-fn (or errback (lambda (message) (message "%s" message)))))
    (pcase (car args)
      ((or "follow" "unfollow")
       (chirp-backend--relationship-request
        (car args) (cadr args) callback error-fn))
      ((or "list-add-member" "list-remove-member" "list-update")
       (pcase-let ((`(,_ ,id ,fields) args))
         (chirp-x-api-request
          'web (pcase (car args)
                 ("list-add-member" "1.1/lists/members/create.json")
                 ("list-remove-member" "1.1/lists/members/destroy.json")
                 (_ "1.1/lists/update.json"))
          (lambda (payload) (funcall callback payload nil))
          :method 'post :form (cons (cons "list_id" id) fields)
          :errback error-fn)))
      ((or "block" "unblock")
       (chirp-x-api-request
        'web (if (equal (car args) "block")
                 "1.1/blocks/create.json"
               "1.1/blocks/destroy.json")
        (lambda (payload) (funcall callback payload nil))
        :method 'post :form `(("screen_name" . ,(cadr args)))
        :errback error-fn))
      (_
       (if-let* ((request (chirp-backend--mutation-request args)))
           (chirp-x-graphql-request
            (chirp-backend--operation (plist-get request :operation))
            (plist-get request :variables)
            (lambda (payload)
              (funcall callback payload nil))
            :errback error-fn)
         (funcall error-fn
                  (format "Unknown Chirp backend action: %s" (car args))))))))

(defun chirp-backend-envelope-next-cursor (envelope)
  "Return the next pagination cursor from ENVELOPE, or nil."
  (or (chirp-get-in envelope '("pagination" "nextCursor"))
      (chirp-get envelope "nextCursor")))

(defun chirp-backend--timeline-limit (max-results)
  "Return a valid positive timeline limit from MAX-RESULTS."
  (let ((limit (or max-results chirp-default-max-results)))
    (unless (and (integerp limit) (> limit 0))
      (error "Timeline result limit must be a positive integer: %S" limit))
    limit))

(defun chirp-backend--timeline-tweet (result promoted-p &optional related-p)
  "Return the raw tweet in RESULT, tagged for PROMOTED-P or RELATED-P."
  (when (and result related-p) (push '("timelineContext" . "related") result))
  (when (and result promoted-p) (push '("isPromoted" . t) result))
  result)

(defun chirp-backend--timeline-entry-tweets (entry)
  "Return raw tweets carried directly or inside module ENTRY."
  (let* ((content (chirp-get entry "content"))
         (item-content (or (chirp-get content "itemContent")
                           (chirp-get-in entry '("item" "itemContent"))))
         (entry-id (chirp-get entry "entryId"))
         (related (string-prefix-p "tweetdetailrelatedtweets-" (or entry-id "")))
         (promoted-p (or (chirp-get item-content "promotedMetadata")
                         (and (stringp entry-id)
                              (string-prefix-p "promoted-" entry-id))))
         tweets)
    (when-let* ((result (chirp-get-in item-content
                                      '("tweet_results" "result"))))
      (push (chirp-backend--timeline-tweet result promoted-p related) tweets))
    (dolist (nested (chirp-get content "items"))
      (when-let* ((nested-content (chirp-get-in nested
                                                '("item" "itemContent")))
                  (result (chirp-get-in nested-content
                                        '("tweet_results" "result"))))
        (push (chirp-backend--timeline-tweet
               result
               (or (chirp-get nested-content "promotedMetadata")
                   (let ((nested-id (chirp-get nested "entryId")))
                     (and (stringp nested-id)
                          (string-prefix-p "promoted-" nested-id))))
               related)
              tweets)))
    (nreverse tweets)))

(defun chirp-backend--timeline-entries (instructions)
  "Return timeline entries from add, replace, and module data in INSTRUCTIONS."
  (cl-loop for instruction in instructions
           append (or (chirp-get instruction "entries")
                      (when-let* ((items (chirp-get instruction "moduleItems")))
                        (list (list (cons "entryId" (chirp-get instruction "moduleEntryId"))
                                    (list "content" (cons "items" items)))))
                      (when-let* ((entry (chirp-get instruction "entry")))
                        (list entry)))))

(defun chirp-backend--timeline-next-cursor (entries)
  "Return the bottom cursor or a continuation for collapsed replies in ENTRIES."
  (let (more)
    (catch 'bottom
      (dolist (entry entries)
        (let* ((content (chirp-get entry "content"))
               (items (cons content
                            (mapcar (lambda (node) (chirp-get-in node '("item" "itemContent")))
                                    (chirp-get content "items")))))
          (dolist (item items)
            (pcase (chirp-get item "cursorType")
              ("Bottom" (throw 'bottom (chirp-get item "value")))
              ((or "ShowMore" "ShowMoreThreads")
               (unless more (setq more (chirp-get item "value"))))))))
      more)))

(defun chirp-backend--timeline-page (payload paths label &optional users)
  "Return normalized tweets paired with the bottom cursor from PAYLOAD.
PATHS locates the timeline.  LABEL names it in errors.
When USERS is non-nil, collect profile entries instead of posts."
  (let* ((timeline
          (cl-loop for path in paths
                   for value = (chirp-get-in payload path)
                   when (and value (chirp-object-p value))
                   return value))
         (instructions (and timeline (chirp-get timeline "instructions"))))
    (unless (and (assoc-string "instructions" timeline) (listp instructions))
      (error "X did not return %s" label))
    (let ((entries (chirp-backend--timeline-entries instructions)))
      (cons (if users
                (cl-loop for entry in entries
                         for result = (chirp-get-in entry '("content" "itemContent" "user_results" "result"))
                         for user = (and result (chirp-normalize-user result))
                         when user collect user)
              (chirp-collect-top-level-tweets
               (cl-mapcan #'chirp-backend--timeline-entry-tweets entries)))
            (chirp-backend--timeline-next-cursor entries)))))

(defun chirp-backend--deliver-page (items remote limit callback)
  "Pass up to LIMIT ITEMS to CALLBACK, retaining the rest before REMOTE."
  (let* ((rest (nthcdr limit items))
         (next (if rest (list :remaining rest :remote remote) remote)))
    (funcall callback (if rest (seq-take items limit) items)
             (and next `(("pagination" . (("nextCursor" . ,next))))))))

(defun chirp-backend--with-local-cursor (cursor limit callback remote-fn)
  "Serve local buffered CURSOR page up to LIMIT to CALLBACK, else run REMOTE-FN."
  (if (consp cursor)
      (chirp-backend--deliver-page (plist-get cursor :remaining)
                                   (plist-get cursor :remote)
                                   limit callback)
    (funcall remote-fn)))

(defun chirp-backend-refreshed-page (items cursor previous)
  "Return (POSTS . CONTINUATION) for refreshed ITEMS and CURSOR.
Include the entire downloaded response in POSTS.  Keep unread items from
PREVIOUS ahead of the refreshed feed's remote continuation."
  (when (consp cursor)
    (setq items (append items (plist-get cursor :remaining))
          cursor (plist-get cursor :remote)))
  (cons items (if (consp previous)
                  (plist-put (copy-sequence previous) :remote cursor)
                cursor)))

(cl-defun chirp-backend--request-timeline
    (operation-key variables paths limit callback &key errback label focus-id users)
  "Request OPERATION-KEY and adapt its timeline at PATHS.
VARIABLES specify the request.  LIMIT caps the tweets passed to CALLBACK.
The continuation holds any unconsumed tweets and the remote bottom cursor.
ERRBACK receives errors.  LABEL names the timeline in errors.  When supplied,
FOCUS-ID identifies the post that must appear first on this page.
USERS selects profile entries."
  (let* ((cursor (cdr (assoc "cursor" variables)))
         (error-fn (or errback #'chirp--message-error)))
    (chirp-backend--with-local-cursor
     cursor limit callback
     (lambda ()
       (let ((operation (chirp-backend--operation operation-key)))
         (chirp-x-graphql-request
          operation variables
          (lambda (payload)
            (condition-case err
                (pcase-let ((`(,tweets . ,next)
                             (chirp-backend--timeline-page
                              payload paths (or label (plist-get operation :name)) users)))
                  (when focus-id
                    (if-let* ((focus (seq-find (lambda (tweet)
                                                 (or (equal (plist-get tweet :id) focus-id)
                                                     (equal (plist-get tweet :wrapper-id) focus-id)))
                                               tweets)))
                        (pcase-let ((`(,parents . ,others)
                                     (chirp-thread-context focus (remq focus tweets))))
                          ;; Keep the returned conversation context on the first page.
                          (setq tweets (cons focus (append parents others))
                                limit (max limit (1+ (length parents)))))
                      (error "X did not return tweet %s in its thread" focus-id)))
                  (chirp-backend--deliver-page
                   tweets (chirp-next-page-cursor cursor next) limit callback))
              (error (funcall error-fn (error-message-string err)))))
          :errback error-fn))))))

(defun chirp-backend-feed
    (callback &optional following errback max-results cursor tag)
  "Fetch a Home or Following timeline through X's web GraphQL API.

CALLBACK receives normalized tweets and a pagination envelope.  FOLLOWING
selects the chronological Following timeline.  ERRBACK handles transport or
response failures, MAX-RESULTS limits the response, CURSOR continues
pagination.  TAG selects a topic on Home."
  (let ((limit (chirp-backend--timeline-limit max-results)))
    (chirp-backend--request-timeline
     (if following 'following 'home)
     (append `(("count" . ,limit)
               ("includePromotedContent" . :json-false)
               ("latestControlAvailable" . t)
               ("requestContext" . "launch"))
             (when tag (list (cons "tag" tag)))
             (when cursor
               `(("cursor" . ,cursor))))
     '(("data" "home" "home_timeline_urt"))
     limit callback :errback errback :label "a home timeline")))

(defconst chirp-backend--notification-kinds
  '(("heart_icon" . "like")
    ("person_icon" . "follow")
    ("retweet_icon" . "retweet")
    ("mention_icon" . "mention")
    ("reply_icon" . "reply")
    ("quote_icon" . "quote"))
  "Map X notification icon identifiers to Chirp activity kinds.")

(defun chirp-backend--notification-tweet-id (item)
  "Return the first target tweet ID referenced by notification ITEM."
  (cl-loop for target in (chirp-get-in item '("template" "target_objects"))
           for result = (chirp-get-in target '("tweet_results" "result"))
           for tweet = (and result (chirp-normalize-tweet result))
           when tweet return (plist-get tweet :id)))

(defun chirp-backend--notification-time-ms (stamp)
  "Return epoch milliseconds for an X notification or tweet STAMP."
  (let ((ms (cond ((integerp stamp) stamp)
                  ((not (stringp stamp)) nil)
                  ((string-match-p "\\`[0-9]+\\'" stamp) (string-to-number stamp))
                  (t (when-let* ((time (ignore-errors (parse-iso8601-time-string stamp t))))
                       (car (time-convert time 1000)))))))
    (and ms (> ms 0) ms)))

(defun chirp-backend--post-notification (result viewer-id)
  "Return the notification for tweet RESULT in VIEWER-ID's activity feed."
  (when-let* ((tweet (chirp-normalize-tweet result))
              (id (plist-get tweet :id)))
    (let* ((handle (plist-get tweet :author-handle))
           (name (plist-get tweet :author-name))
           (legacy (chirp-get (or (chirp-get result "tweet") result) "legacy"))
           (body (chirp-first-nonblank (plist-get tweet :text) (plist-get tweet :raw-text)))
           (kind (cond ((or (plist-get tweet :reply-to-id)
                            (plist-get tweet :reply-to-handle)) "reply")
                       ((or (plist-get tweet :quoted-tweet)
                            (chirp-get legacy "quoted_status_id_str")
                            (chirp-boolean-value (chirp-get legacy "is_quote_status")))
                        "quote")
                       (t "mention"))))
      (when (or name handle body)
        `(("id" . ,id) ("tweetId" . ,id) ("type" . ,kind)
          ("tweet" . ,tweet)
          ("replyToViewer" . ,(and viewer-id
                                   (equal viewer-id (chirp-get legacy "in_reply_to_user_id_str"))))
          ("message" . ,(string-join (delq nil (list (if handle (concat "@" handle) name) body)) "  "))
          ("timestampMs" . ,(chirp-backend--notification-time-ms
                             (plist-get tweet :created-at))))))))

(defun chirp-backend--entry-notifications (entry viewer-id)
  "Return activity cards or posts from timeline ENTRY for VIEWER-ID."
  (let ((item (chirp-get-in entry '("content" "itemContent"))))
    (if-let* ((message (chirp-first-nonblank (chirp-get-in item '("rich_message" "text"))))
              (id (chirp-first-nonblank (chirp-get item "id") (chirp-get entry "entryId"))))
        (let ((kind (cdr (assoc-string (chirp-get item "notification_icon")
                                       chirp-backend--notification-kinds))))
          (list `(("id" . ,id) ("type" . ,(or kind "unknown"))
                  ("message" . ,(chirp-clean-text message))
                  ("actors" . ,(cl-loop for source in (chirp-get-in item '("template" "from_users"))
                                        for user = (chirp-normalize-user
                                                    (chirp-get-in source '("user_results" "result")))
                                        when user collect user))
                  ("tweetId" . ,(chirp-backend--notification-tweet-id item))
                  ("timestampMs" . ,(chirp-backend--notification-time-ms
                                     (chirp-get item "timestamp_ms"))))))
      (delq nil (mapcar (lambda (result) (chirp-backend--post-notification result viewer-id))
                        (chirp-backend--timeline-entry-tweets entry))))))

(defun chirp-backend-notifications (callback &optional errback max-results cursor tab)
  "Fetch account activity notifications and call CALLBACK.
ERRBACK handles failures, MAX-RESULTS limits the page, and CURSOR continues it.
TAB selects All (the default), Mentions, or Verified."
  (let ((limit (chirp-backend--timeline-limit max-results))
        (error-fn (or errback #'chirp--message-error)))
    (chirp-backend--with-local-cursor
     cursor limit callback
     (lambda ()
       (chirp-x-graphql-request
        (chirp-backend--operation 'notifications)
        `(("timeline_type" . ,(or tab "All"))
          ("count" . ,limit)
          ,@(when cursor `(("cursor" . ,cursor))))
        (lambda (payload)
          (if-let* ((viewer (chirp-get-in payload '("data" "viewer_v2" "user_results" "result")))
                    (timeline (chirp-get-in viewer '("notification_timeline" "timeline")))
                    (instructions (assoc-string "instructions" timeline)))
              (let* ((viewer-id (chirp-get viewer "rest_id"))
                     (entries (chirp-backend--timeline-entries (cdr instructions)))
                     (notifications (cl-mapcan (lambda (entry)
                                                 (chirp-backend--entry-notifications entry viewer-id))
                                               entries))
                     (next-cursor (chirp-backend--timeline-next-cursor entries)))
                (chirp-backend--deliver-page
                 notifications (chirp-next-page-cursor cursor next-cursor) limit callback))
            (funcall error-fn "X did not return a notification timeline")))
        :errback error-fn)))))

(defun chirp-backend--saved-page (state-key callback tweets envelope)
  "Mark TWEETS with STATE-KEY and pass them and ENVELOPE to CALLBACK."
  (dolist (tweet tweets) (plist-put tweet state-key t))
  (funcall callback tweets envelope))

(defun chirp-backend-bookmarks (callback &optional errback max-results cursor)
  "Fetch bookmarks for CALLBACK, reporting failures to ERRBACK.
MAX-RESULTS bounds the page size and CURSOR continues a previous page."
  (let ((limit (chirp-backend--timeline-limit max-results)))
    (chirp-backend--request-timeline
     'bookmarks
     `(,@(when cursor (list (cons "cursor" cursor))) ("count" . ,limit)
       ("includePromotedContent" . :json-false)
       ("latestControlAvailable" . t)
       ("requestContext" . "launch"))
     '(("data" "bookmark_timeline" "timeline")
       ("data" "bookmark_timeline_v2" "timeline"))
     limit (apply-partially #'chirp-backend--saved-page :bookmarked-p callback)
     :errback errback :label "the bookmarks timeline")))

(defun chirp-backend-search
    (query callback &optional errback max-results cursor product)
  "Search for QUERY and call CALLBACK, or ERRBACK on failure.
MAX-RESULTS sets the page size, CURSOR selects the next page, and
PRODUCT selects X search ordering (defaults to \"Top\")."
  (let ((limit (chirp-backend--timeline-limit max-results)))
    (chirp-backend--request-timeline
     'search
     `(,@(when cursor (list (cons "cursor" cursor))) ("count" . ,limit)
       ("rawQuery" . ,query)
       ("querySource" . "typed_query")
       ("product" . ,(or product "Top")))
     '(("data" "search_by_raw_query" "search_timeline" "timeline"))
     limit callback :errback errback :label "the search timeline")))

(defun chirp-backend-search-users
    (query callback &optional errback max-results)
  "Search users matching QUERY and call CALLBACK with up to MAX-RESULTS users.
ERRBACK receives request failures."
  (let* ((clean-query (string-trim (string-remove-prefix "@" query)))
         (limit (or max-results 10))
         (error-fn (or errback (lambda (message) (message "%s" message)))))
    (cond
     ((string-empty-p clean-query)
      (funcall callback nil nil))
     ((not (and (integerp limit) (> limit 0)))
      (funcall error-fn "User search limit must be a positive integer"))
     (t
      (chirp-x-api-request
       'web "1.1/search/typeahead.json"
       (lambda (payload)
         (let ((seen (make-hash-table :test #'equal))
               (matches (chirp-get payload "users"))
               users)
           (while (and (consp matches) (< (hash-table-count seen) limit))
             (let* ((user (chirp-normalize-user (pop matches)))
                    (key (or (plist-get user :id) (plist-get user :handle))))
               (when (and key (not (gethash key seen)))
                 (puthash key t seen)
                 (push user users))))
           (funcall callback (nreverse users) nil)))
       :query `(("q" . ,clean-query)
                ("src" . "search_box")
                ("result_type" . "users")
                ("count" . ,limit))
       :errback error-fn)))))

(defun chirp-backend-translate (tweet-id language callback &optional errback)
  "Translate TWEET-ID into LANGUAGE and call CALLBACK, or ERRBACK on failure."
  (chirp-backend--cached-read
   (list :translation (chirp-x-session-key) tweet-id language)
   (lambda (done fail)
     (chirp-backend--request-translation tweet-id language done fail))
   callback errback))

(defun chirp-backend--request-translation (tweet-id language callback error-fn)
  "Request TWEET-ID in LANGUAGE and deliver it to CALLBACK or ERROR-FN."
  (cond
   ((not (and (stringp tweet-id)
              (string-match-p "\\`[0-9]+\\'" tweet-id)))
    (funcall error-fn "Tweet translation requires a numeric tweet ID"))
   ((not (and (stringp language)
              (string-match-p
               "\\`[[:alpha:]]\\{2,3\\}\\(?:-[[:alnum:]]\\{2,8\\}\\)*\\'"
               language)))
    (funcall error-fn "Tweet translation requires an ISO language code"))
   (t
    (chirp-x-api-request
     'web
     (format
      (concat
       "1.1/strato/column/None/tweetId=%s,destinationLanguage=Some(%s),"
       "translationSource=Some(Google),feature=None,timeout=None,"
       "onlyCached=None/translation/service/translateTweet")
      tweet-id language)
     (lambda (payload)
       (if-let* ((translation
                  (chirp-first-nonblank
                   (chirp-get payload "translation"))))
           (funcall
            callback
            (append
             `(("id" . ,(or (chirp-first-nonblank
                             (chirp-get payload "id_str" "id"))
                            tweet-id))
               ("translation" . ,(chirp-clean-text translation)))
             (cl-loop for key in '("sourceLanguage"
                                   "localizedSourceLanguage"
                                   "destinationLanguage"
                                   "translationSource"
                                   "translationState")
                      for value = (chirp-get payload key)
                      when value collect (cons key value)))
            nil)
         (let ((state (chirp-get payload "translationState")))
           (funcall error-fn
                    (if state
                        (format "X did not return a translation (%s)" state)
                      "X did not return a translation")))))
     :errback error-fn))))

(defun chirp-backend-viewer-handle ()
  "Return the current session's verified handle, when already known."
  (and chirp-backend--viewer-identity
       (equal (car chirp-backend--viewer-identity) (chirp-x-session-key))
       (cdr chirp-backend--viewer-identity)))

(defun chirp-backend--viewer-request (callback errback &optional credentials)
  "Fetch the authenticated Viewer profile and pass it to CALLBACK or ERRBACK.

Optional CREDENTIALS overrides `chirp-x-credentials'."
  (let ((session (chirp-x-session-key credentials)))
    (chirp-x-graphql-request
     (chirp-backend--operation 'viewer) nil
     (lambda (payload)
       (let ((user (chirp-normalize-user
                    (chirp-get-in payload '("data" "viewer" "user_results" "result")))))
         (if user
             (progn
               (when-let* ((handle (plist-get user :handle)))
                 (setq chirp-backend--viewer-identity (cons session handle)))
               (funcall callback user nil))
           (funcall (or errback #'chirp--message-error)
                    "X did not return the authenticated profile"))))
     :errback errback :credentials credentials)))

(defun chirp-backend-verify-credentials (credentials callback &optional errback)
  "Verify CREDENTIALS against X's Viewer endpoint.

CALLBACK receives the normalized user plist and nil envelope; ERRBACK receives
a human-readable error message."
  (chirp-backend--viewer-request callback errback credentials))

(defun chirp-backend-whoami (callback &optional errback)
  "Fetch the authenticated user profile and call CALLBACK, or ERRBACK on failure."
  (chirp-backend--cached-read
   '(:whoami)
   (lambda (success error)
     (chirp-backend--viewer-request success error))
   callback
   errback))

(defun chirp-backend-likes (handle callback &optional errback max-results cursor)
  "Fetch liked tweets for HANDLE and call CALLBACK, or ERRBACK on failure.
MAX-RESULTS sets the page size and CURSOR selects the next page."
  (chirp-backend--profile-timeline
   'likes handle (apply-partially #'chirp-backend--saved-page :liked-p callback)
   errback (or max-results chirp-default-max-results) cursor))

(defun chirp-backend--normalize-list-info (item source)
  "Normalize X list ITEM tagged with SOURCE, or return nil."
  (when-let* ((id (chirp-first-nonblank
                   (chirp-get item "id_str" "id"))))
    (let ((owner (chirp-get item "user")))
      `(("id" . ,id)
        ("name" . ,(or (chirp-get item "name") id))
        ("slug" . ,(or (chirp-get item "slug") ""))
        ("description" . ,(or (chirp-get item "description") ""))
        ("mode" . ,(or (chirp-get item "mode") ""))
        ("memberCount" . ,(or (chirp-get item "member_count") 0))
        ("subscriberCount" . ,(or (chirp-get item "subscriber_count") 0))
        ("uri" . ,(or (chirp-get item "uri") ""))
        ("fullName" . ,(or (chirp-get item "full_name") ""))
        ("owner" . (("name" . ,(or (chirp-get owner "name") ""))
                    ("screenName" . ,(or (chirp-get owner "screen_name") ""))
                    ("profileImageUrl" .
                     ,(or (chirp-get owner "profile_image_url_https"
                                     "profile_image_url")
                          ""))))
        ("following" . ,(chirp-boolean-value
                         (chirp-get item "following")))
        ("sources" . (,source))))))

(defun chirp-backend--request-list-collection
    (endpoint source user-id callback errback
              &optional cursor page accumulated)
  "Fetch list collection ENDPOINT tagged SOURCE for USER-ID.

CALLBACK receives all normalized pages.  ERRBACK receives request failures.
CURSOR, PAGE, and ACCUMULATED carry private pagination state."
  (let ((cursor (or cursor "-1"))
        (page (or page 0)))
    (chirp-x-api-request
     'web (format "1.1/lists/%s.json" endpoint)
     (lambda (payload)
       (let* ((items
               (delq nil
                     (mapcar (lambda (item)
                               (chirp-backend--normalize-list-info item source))
                             (chirp-get payload "lists"))))
              (all-items (append accumulated items))
              (next (chirp-get payload "next_cursor_str" "next_cursor")))
         (if (and next
                  (not (equal (format "%s" next) "0"))
                  (not (equal (format "%s" next) cursor))
                  (< page 19))
             (chirp-backend--request-list-collection
              endpoint source user-id callback errback
              (format "%s" next) (1+ page) all-items)
           (funcall callback all-items))))
     :query `(("user_id" . ,user-id)
              ("count" . 1000)
              ("cursor" . ,cursor))
     :errback errback)))

(defun chirp-backend--merge-list-collections (owned subscribed)
  "Merge OWNED and SUBSCRIBED list metadata without duplicate IDs."
  (let ((by-id (make-hash-table :test #'equal))
        result)
    (dolist (item (append owned subscribed))
      (let* ((id (chirp-get item "id"))
             (existing (and id (gethash id by-id))))
        (if existing
            (setcdr (assoc-string "sources" existing t)
                    (delete-dups
                     (append (chirp-get existing "sources")
                             (chirp-get item "sources"))))
          (when id
            (puthash id item by-id)
            (push item result)))))
    (nreverse result)))

(defun chirp-backend-lists (callback &optional errback)
  "Fetch lists you own or follow and call CALLBACK, or ERRBACK on failure."
  (chirp-backend--cached-read
   chirp-backend--lists-cache-key
   (lambda (success error)
     (chirp-backend-whoami
      (lambda (user _envelope)
        (if-let* ((user-id (plist-get user :id)))
            (let ((remaining 2)
                  owned subscribed failures)
              (cl-labels
                  ((complete (source items)
                     (pcase source
                       ('owned (setq owned items))
                       ('subscribed (setq subscribed items)))
                     (when (zerop (cl-decf remaining))
                       (if (= (length failures) 2)
                           (funcall error (car failures))
                         (when failures (message "Some X lists could not be loaded: %s" (car failures)))
                         (funcall success
                                  (chirp-backend--merge-list-collections owned subscribed)
                                  nil))))
                   (fail (reason)
                     (push reason failures)
                     (complete nil nil)))
                (chirp-backend--request-list-collection
                 "ownerships" "owned" user-id
                 (lambda (items) (complete 'owned items)) #'fail)
                (chirp-backend--request-list-collection
                 "subscriptions" "subscribed" user-id
                 (lambda (items) (complete 'subscribed items)) #'fail)))
          (funcall error "X profile did not include a user ID")))
      error))
   callback
   errback))

(defun chirp-backend-community (id callback errback limit cursor)
  "Fetch community ID for CALLBACK with ERRBACK, LIMIT and CURSOR."
  (chirp-backend--request-timeline
   'community `(("communityId" . ,id) ("count" . ,limit) ("rankingMode" . "Relevance")
                ("withCommunity" . t) ,@(when cursor (list (cons "cursor" cursor))))
   '(("data" "communityResults" "result" "ranked_community_timeline" "timeline"))
   limit callback :errback errback :label "the community timeline"))

(defun chirp-backend--pin-kind (item)
  "Return the timeline kind for X management ITEM."
  (pcase (chirp-get item "__typename")
    ("TagPinnedTimeline"
     (when-let* ((id (chirp-get item "tag")))
       (list 'topic id (or (chirp-get item "tab_label" "name") id))))
    ((and type (or "ListPinnedTimeline" "CommunityPinnedTimeline"))
     (let* ((list-p (equal type "ListPinnedTimeline"))
            (source (if list-p (chirp-get item "list")
                      (chirp-get-in item '("community_results" "result")))))
       (when-let* ((id (chirp-get source "rest_id")))
         (list (if list-p 'list 'community) id (or (chirp-get source "name") id)))))))

(defun chirp-backend-timeline-menu (adding callback)
  "Fetch pinned timelines and candidates for CALLBACK, bypassing cache when ADDING."
  (chirp-backend--cached-read
   (unless adding (list :timeline-menu (chirp-x-session-key)))
   (lambda (success fail)
     (chirp-x-graphql-request
      (chirp-backend--operation (if adding 'timeline-menu 'pinned)) nil
      (lambda (payload)
        (let* ((data (chirp-get payload "data"))
               (pins (assoc-string "pinned_timelines" (chirp-get data "pinned_timelines")))
               (available (assoc-string "pinnable_timelines" (chirp-get data "pinnable_timelines")))
               (kinds (mapcar #'chirp-backend--pin-kind (cdr pins))))
          (if (and pins (or (not adding) (and available (not (memq nil kinds)))))
              (funcall success (delq nil kinds)
                       (delq nil (mapcar #'chirp-backend--pin-kind (cdr available))))
            (funcall fail "X returned incomplete timeline settings"))))
      :errback fail))
   callback
   (lambda (reason)
     (message "%s" reason)
     (unless adding (funcall callback nil nil)))))

(defun chirp-backend-save-pins (kinds callback errback)
  "Save ordered KINDS and call CALLBACK with confirmed pins, or ERRBACK."
  (let ((session (chirp-x-session-key)))
    (chirp-x-graphql-request
     (chirp-backend--operation 'update-pins)
     `(("pinnedTimelineItems" .
        ,(vconcat (mapcar (pcase-lambda (`(,type ,id ,_))
                            (pcase type
                              ('topic `(("pinned_timeline_type" . "Tag") ("id" . "0") ("str_id" . ,id)))
                              (_ `(("pinned_timeline_type" . ,(if (eq type 'list) "List" "Community"))
                                   ("id" . ,id)))))
                          kinds))))
     (lambda (payload)
       (let* ((key (list :timeline-menu session))
              (pins (assoc-string "pinned_timelines"
                                  (chirp-get-in payload '("data" "update_pinned_timelines"))))
              (confirmed (delq nil (mapcar #'chirp-backend--pin-kind (cdr pins))))
              (pending (gethash key chirp-backend--pending-read-requests))
              (waiters (and pending (not (plist-get pending :consumed))
                            (progn
                              (plist-put pending :consumed t)
                              (plist-get pending :waiters)))))
         (remhash key chirp-backend--read-cache)
         (remhash key chirp-backend--pending-read-requests)
         (if pins
             (progn
               (chirp-backend--dispatch-read waiters 'success confirmed nil)
               (funcall callback confirmed))
           (let ((reason "X did not confirm the new timeline order"))
             (chirp-backend--dispatch-read waiters 'error reason)
             (funcall errback reason)))))
     :errback errback)))

(defun chirp-backend-list (list-target callback &optional errback max-results cursor)
  "Fetch LIST-TARGET timeline data and call CALLBACK, or ERRBACK on failure.
MAX-RESULTS sets the page size and CURSOR selects the next page."
  (let ((limit (chirp-backend--timeline-limit max-results)))
    (chirp-backend--request-timeline
     'list
     `(,@(when cursor (list (cons "cursor" cursor))) ("listId" . ,(chirp-backend-list-id list-target))
       ("count" . ,limit))
     '(("data" "list" "tweets_timeline" "timeline"))
     limit callback :errback errback :label "the list timeline")))

(defun chirp-backend-thread (tweet-or-url callback &optional errback cursor)
  "Fetch TWEET-OR-URL for CALLBACK, reporting failures to ERRBACK.
The initial page starts with the requested post.
CURSOR continues a previously fetched thread."
  (let ((tweet-id (chirp-backend--tweet-id-from-target tweet-or-url))
        (limit (chirp-backend--timeline-limit chirp-thread-max-results)))
    (chirp-backend--cached-read
     (unless cursor (list :thread tweet-id limit))
     (lambda (success error)
       (if (not tweet-id)
           (funcall error "Tweet target does not contain a numeric ID")
         (chirp-backend--request-timeline
          'thread
          `(,@(when cursor (list (cons "cursor" cursor))) ("focalTweetId" . ,tweet-id)
            ("count" . ,limit)
            ("referrer" . "tweet")
            ("with_rux_injections" . :json-false)
            ("includePromotedContent" . t)
            ("rankingMode" . "Relevance")
            ("withCommunity" . :json-false)
            ("withQuickPromoteEligibilityTweetFields" . :json-false)
            ("withBirdwatchNotes" . :json-false)
            ("withVoice" . :json-false))
          '(("data" "tweetResult" "result" "timeline")
            ("data" "threaded_conversation_with_injections_v2"))
          limit success :focus-id (unless cursor tweet-id)
          :errback error :label "the tweet conversation")))
     callback
     errback)))

(defun chirp-backend--fetch-tweet-result (tweet-id callback &optional errback)
  "Fetch single post TWEET-ID via `TweetResultByRestId'.
CALLBACK receives the normalized tweet and ERRBACK receives errors."
  (chirp-backend--cached-read
   (chirp-backend--article-cache-key tweet-id)
   (lambda (success error)
     (chirp-x-graphql-request
      (chirp-backend--operation 'article)
      `(("tweetId" . ,tweet-id)
        ("withCommunity" . :json-false)
        ("includePromotedContent" . :json-false)
        ("withVoice" . :json-false))
      (lambda (payload)
        (let ((tweet (chirp-normalize-tweet
                      (chirp-get-in
                       payload '("data" "tweetResult" "result")))))
          (if (plist-get tweet :id)
              (funcall success tweet nil)
            (funcall error "X did not return tweet details"))))
      :errback error))
   callback
   errback))

(defun chirp-backend-tweet (tweet-id callback &optional errback)
  "Fetch TWEET-ID and call CALLBACK, or ERRBACK on failure.
Coalesces onto an active or cached thread fetch for TWEET-ID when present;
otherwise uses the lightweight single-tweet operation."
  (let* ((id (chirp-backend--tweet-id-from-target tweet-id))
         (limit (chirp-backend--timeline-limit chirp-thread-max-results))
         (thread-key (and id (list :thread id limit))))
    (cond
     ((not id)
      (funcall (or errback #'chirp--message-error)
               "Tweet target does not contain a numeric ID"))
     ((and (equal (chirp-x-session-key) chirp-backend--read-session)
           (or (chirp-backend--cached-result thread-key)
               (gethash thread-key chirp-backend--pending-read-requests)))
      (chirp-backend-thread
       id
       (lambda (tweets envelope) (funcall callback (car tweets) envelope))
       errback))
     (t
      (chirp-backend--fetch-tweet-result id callback errback)))))

(defun chirp-backend-article (tweet-id callback &optional errback)
  "Fetch article content for TWEET-ID and call CALLBACK, or ERRBACK on failure."
  (let ((error-fn (or errback #'chirp--message-error)))
    (chirp-backend--fetch-tweet-result
     tweet-id
     (lambda (tweet envelope)
       (if (chirp-tweet-article-body tweet)
           (funcall callback tweet envelope)
         (funcall error-fn "X did not return article content")))
     error-fn)))

(defun chirp-backend-user (handle callback &optional errback)
  "Fetch profile data for HANDLE and call CALLBACK, or ERRBACK on failure."
  (let ((clean-handle (string-remove-prefix "@" handle)))
    (chirp-backend--cached-read
     (list :user (chirp-backend--normalize-handle clean-handle))
     (lambda (success error)
       (chirp-x-graphql-request
        (chirp-backend--operation 'user)
        `(("screen_name" . ,clean-handle)
          ("withSafetyModeUserFields" . t))
        (lambda (payload)
          (let ((user (chirp-normalize-user
                       (chirp-get-in payload '("data" "user" "result")))))
            (if user
                (funcall success user nil)
              (funcall error (format "X did not return profile @%s"
                                     clean-handle)))))
        :errback error))
     callback
     errback)))

(defun chirp-backend--profile-timeline-variables
    (operation-key user-id limit cursor)
  "Return profile OPERATION-KEY variables for USER-ID, LIMIT, and CURSOR."
  `(("userId" . ,user-id) ("count" . ,limit)
    ("includePromotedContent" . ,(if (eq operation-key 'user-highlights) t :json-false))
    ,@(unless (memq operation-key '(followers profile-following)) '(("withVoice" . t)))
    ,@(pcase operation-key
        ((or 'followers 'profile-following) '(("withGrokTranslatedBio" . t)))
        ('user-tweets '(("latestControlAvailable" . t) ("requestContext" . "launch")
                        ("withQuickPromoteEligibilityTweetFields" . t)))
        ('user-replies '(("withCommunity" . t)))
        ((or 'user-media 'likes) '(("withClientEventToken" . :json-false)
                                   ("withBirdwatchNotes" . :json-false)))
        ('user-highlights nil)
        (_ (error "Unknown profile timeline operation: %S" operation-key)))
    ,@(when cursor (list (cons "cursor" cursor)))))

(defun chirp-backend--profile-timeline (operation handle callback errback max-results cursor)
  "Fetch profile OPERATION for HANDLE and pass a page to CALLBACK.
ERRBACK receives failures.  MAX-RESULTS and CURSOR select the page."
  (let ((limit (chirp-backend--timeline-limit (or max-results chirp-profile-post-limit)))
        (users (memq operation '(followers profile-following))))
    (chirp-backend--with-local-cursor
     cursor limit callback
     (lambda ()
       (chirp-backend--cached-read
        (when (or users (and (null cursor) (not (eq operation 'likes))))
          (list :user (chirp-backend--normalize-handle handle) operation limit cursor))
        (lambda (success fail)
          (chirp-backend-user
           handle
           (lambda (user _envelope)
             (if-let* ((id (plist-get user :id)))
                 (chirp-backend--request-timeline
                  operation (chirp-backend--profile-timeline-variables operation id limit cursor)
                  chirp-backend--user-timeline-paths limit success :errback fail :users users)
               (funcall fail "X profile did not include a user ID")))
           fail))
        callback errback)))))

(defun chirp-backend-user-posts (handle callback &optional errback max-results cursor)
  "Fetch posts for HANDLE and call CALLBACK, reporting failures to ERRBACK.
MAX-RESULTS sets the page size, and CURSOR selects the next page."
  (chirp-backend--profile-timeline 'user-tweets handle callback errback max-results cursor))

(defun chirp-backend-user-replies (handle callback &optional errback max-results cursor)
  "Fetch replies for HANDLE and call CALLBACK, reporting failures to ERRBACK.
MAX-RESULTS sets the page size, and CURSOR selects the next page."
  (chirp-backend--profile-timeline 'user-replies handle callback errback max-results cursor))

(defun chirp-backend-user-highlights (handle callback &optional errback max-results cursor)
  "Fetch highlighted posts for HANDLE and call CALLBACK, or ERRBACK on error.
MAX-RESULTS sets the page size, and CURSOR selects the next page."
  (chirp-backend--profile-timeline 'user-highlights handle callback errback max-results cursor))

(defun chirp-backend-user-media (handle callback &optional errback max-results cursor)
  "Fetch media for HANDLE and call CALLBACK, reporting failures to ERRBACK.
MAX-RESULTS sets the page size, and CURSOR selects the next page."
  (chirp-backend--profile-timeline 'user-media handle callback errback max-results cursor))

(defun chirp-backend-followers (handle callback &optional errback cursor)
  "Fetch followers for HANDLE at CURSOR, calling CALLBACK or ERRBACK."
  (chirp-backend--profile-timeline 'followers handle callback errback chirp-default-max-results cursor))

(defun chirp-backend-following-users (handle callback &optional errback cursor)
  "Fetch accounts followed by HANDLE at CURSOR, calling CALLBACK or ERRBACK."
  (chirp-backend--profile-timeline 'profile-following handle callback errback chirp-default-max-results cursor))

(provide 'chirp-backend)

;;; chirp-backend.el ends here
