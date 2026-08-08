module Cloudflare.Site.Html where

import Cloudflare.Site.Config
import qualified Cloudflare.Site.Proforma as P

page :: String -> [String] -> String
page title bodyLines =
  unlines $
    [ "<!doctype html>"
    , "<html>"
    , "<head>"
    , "  <meta charset=\"utf-8\">"
    , "  <meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
    , "  <title>" ++ escapeHtml title ++ "</title>"
    , "  <link rel=\"stylesheet\" href=\"/static/site.css?v=20260724-connector\">"
    , "</head>"
    , "<body>"
    ]
    ++ bodyLines ++
    [ "</body>"
    , "</html>"
    ]

indexHtml :: SiteConfig -> P.SiteProforma -> String
indexHtml cfg proforma =
  case chatPages proforma of
    sitePage : _ -> chatPaneShell (siteTitle cfg) sitePage (Just (publicMarker cfg))
    [] -> fallbackIndexHtml cfg proforma

fallbackIndexHtml :: SiteConfig -> P.SiteProforma -> String
fallbackIndexHtml cfg proforma =
  page (siteTitle cfg)
    (  [ "<main>"
       , "  <h1>" ++ escapeHtml (siteTitle cfg) ++ "</h1>"
       , "  <p id=\"site-marker\">" ++ escapeHtml (publicMarker cfg) ++ "</p>"
       , "  <nav class=\"site-nav\" aria-label=\"Primary\">"
       , "    <a href=\"/login.html\">Sign in</a>"
       , "    <a href=\"/playground.html\">Playground</a>"
       , "    <a href=\"/downloads.html\">Downloads</a>"
       ]
    ++ map pageNavLink (P.proformaPages proforma)
    ++ [ "  </nav>"
       , "</main>"
       ])

chatPages :: P.SiteProforma -> [P.Page]
chatPages proforma =
  [sitePage | sitePage <- P.proformaPages proforma, P.pageKind sitePage == "chat-pane"]

pageNavLink :: P.Page -> String
pageNavLink sitePage =
  "    <a href=\"/" ++ escapeHtml (P.pagePath sitePage) ++ "\">" ++ escapeHtml (P.pageNav sitePage) ++ "</a>"

downloadsHtml :: SiteConfig -> P.SiteProforma -> String
downloadsHtml _cfg proforma =
  page "Downloads"
    (  [ "<main>"
       , "  <h1>Downloads</h1>"
       , "  <p class=\"lede\">Installers, product pages, and local toolchain entry points for the llambda stack.</p>"
       , "  <section class=\"install-panel\">"
       , "    <h2>Haskell toolchain prerequisite</h2>"
       , "    <p>Run this first on Windows in a non-admin PowerShell session.</p>"
       ]
    ++ commandBox "ghcup-command" (P.proformaGhcupCommand proforma)
    ++ [ "  </section>"
       , "  <section class=\"product-grid\">"
       ]
    ++ concatMap productCard (P.proformaProducts proforma)
    ++ [ "  </section>"
       , "</main>"
       , "  <script src=\"/static/downloads.js?v=20260616-products\"></script>"
       ])

sitePageHtml :: P.Page -> String
sitePageHtml sitePage =
  case P.pageKind sitePage of
    "chat-pane" -> chatPaneHtml sitePage
    _ -> unsupportedPageHtml sitePage

unsupportedPageHtml :: P.Page -> String
unsupportedPageHtml sitePage =
  page (P.pageTitle sitePage)
    [ "<main>"
    , "  <p><a href=\"/\">Home</a></p>"
    , "  <h1>" ++ escapeHtml (P.pageTitle sitePage) ++ "</h1>"
    , "  <p class=\"lede\">" ++ escapeHtml (P.pageSummary sitePage) ++ "</p>"
    , "  <pre>Unsupported page kind: " ++ escapeHtml (P.pageKind sitePage) ++ "</pre>"
    , "</main>"
    ]

chatPaneHtml :: P.Page -> String
chatPaneHtml sitePage =
  chatPaneShell (P.pageTitle sitePage) sitePage Nothing

chatPaneShell :: String -> P.Page -> Maybe String -> String
chatPaneShell htmlTitle sitePage marker =
  page htmlTitle
    (  [ "<div class=\"app-layout\">"
       , "  <aside class=\"sidebar\">"
       , "    <a class=\"sidebar-brand\" href=\"/\">llambda.net</a>"
       ]
    ++ maybe [] (\value -> ["    <p id=\"site-marker\" class=\"sidebar-marker\">" ++ escapeHtml value ++ "</p>"]) marker
    ++ [ "    <nav class=\"sidebar-nav\" aria-label=\"Primary\">"
       , "      <a href=\"/\">Chat</a>"
       , "      <a href=\"/login.html\">Login</a>"
       , "      <a href=\"/downloads.html\">Downloads</a>"
       , "      <a href=\"/playground.html\">Car test</a>"
       , "      <a href=\"/account.html\">Account</a>"
       , "    </nav>"
       , "  </aside>"
       , "  <main class=\"chat-shell\">"
    , "  <header class=\"chat-header\">"
    , "    <div>"
    , "      <h1>" ++ escapeHtml (P.pageTitle sitePage) ++ "</h1>"
    , "      <p class=\"lede\">" ++ escapeHtml (P.pageSummary sitePage) ++ "</p>"
    , "    </div>"
    , "    <dl class=\"chat-meta\">"
    , "      <div><dt>Agent</dt><dd>" ++ escapeHtml (P.pageAgent sitePage) ++ "</dd></div>"
    , "      <div><dt>Adapter</dt><dd>" ++ escapeHtml (P.pageAdapter sitePage) ++ "</dd></div>"
    , "    </dl>"
    , "  </header>"
    , "  <section class=\"chat-pane\" data-api=\"" ++ escapeHtml (P.pageApi sitePage) ++ "\" data-agent=\"" ++ escapeHtml (P.pageAgent sitePage) ++ "\" data-adapter=\"" ++ escapeHtml (P.pageAdapter sitePage) ++ "\" data-installer=\"/install/llambda-local-connector-setup.cmd\" data-local-origins=\"http://127.0.0.1:48731 http://localhost:48731\">"
    , "    <div id=\"connector-state\" class=\"connector-state\" role=\"status\">Checking Windows local connector...</div>"
    , "    <section class=\"interaction-panel\" aria-label=\"Shared interaction\">"
    , "      <div><strong>Interaction</strong> <span id=\"interaction-state\">Sign in to open your interaction.</span></div>"
    , "      <div class=\"toolbar\"><button id=\"interaction-share\" type=\"button\" disabled>Enable ChatGPT access</button><input id=\"interaction-share-url\" type=\"text\" readonly aria-label=\"ChatGPT interaction URL\" placeholder=\"A revocable read-only URL will appear here\"></div>"
    , "      <div id=\"result-inbox\" class=\"result-inbox\" aria-live=\"polite\"><p>No local compilation reports uploaded yet.</p></div>"
    , "    </section>"
    , "    <div id=\"chat-log\" class=\"chat-log\" aria-live=\"polite\">"
    , "      <article class=\"chat-message system\"><p>" ++ escapeHtml (P.pagePlaceholder sitePage) ++ "</p></article>"
    , "    </div>"
    , "    <form id=\"chat-form\" class=\"chat-form\">"
    , "      <label for=\"chat-input\">Message</label>"
    , "      <textarea id=\"chat-input\" name=\"message\" rows=\"4\" spellcheck=\"true\" placeholder=\"Type a Batman REPL-style command or a llambda-agent prompt\"></textarea>"
    , "      <div class=\"toolbar\">"
    , "        <button id=\"chat-submit\" class=\"button-primary\" type=\"submit\">Send</button>"
    , "        <span id=\"chat-status\" class=\"status\">Ready</span>"
    , "      </div>"
    , "    </form>"
    , "  </section>"
    , "  </main>"
    ]
    ++ peripheralEnvironment sitePage
    ++
    [ "  </aside>"
    , "</div>"
    , firebaseCoreScripts
    , "  <script src=\"/static/auth.js?v=20260616-products\"></script>"
    , "  <script src=\"/static/interaction-crypto.js?v=20260808-encrypted-interactions\"></script>"
    , "  <script src=\"/static/chat.js?v=20260808-encrypted-interactions\"></script>"
    ])

peripheralEnvironment :: P.Page -> [String]
peripheralEnvironment sitePage =
  [ "  <aside class=\"periphery\" aria-label=\"Peripheral operating environment\">"
  , "    <header class=\"periphery-header\">"
  , "      <p class=\"eyebrow\">Operating environment</p>"
  , "      <h2>Current context</h2>"
  , "    </header>"
  , "    <section class=\"periphery-section\">"
  , "      <h3>Session</h3>"
  , "      <dl class=\"object-facts\">"
  , "        <div><dt>Surface</dt><dd>" ++ escapeHtml (P.pageNav sitePage) ++ "</dd></div>"
  , "        <div><dt>Agent</dt><dd>" ++ escapeHtml (P.pageAgent sitePage) ++ "</dd></div>"
  , "        <div><dt>Adapter</dt><dd>" ++ escapeHtml (P.pageAdapter sitePage) ++ "</dd></div>"
  , "        <div><dt>Status</dt><dd>Windows connector required</dd></div>"
  , "      </dl>"
  , "    </section>"
  , "    <section class=\"periphery-section\">"
  , "      <h3>Canonical objects</h3>"
  , "      <div class=\"object-list\">"
  , "        <button type=\"button\">Session</button>"
  , "        <button type=\"button\">Execution</button>"
  , "        <button type=\"button\">Artefact</button>"
  , "        <button type=\"button\">Evidence</button>"
  , "        <button type=\"button\">Provider</button>"
  , "        <button type=\"button\">Account</button>"
  , "      </div>"
  , "    </section>"
  , "    <section class=\"periphery-section\">"
  , "      <h3>Execution</h3>"
  , "      <ol class=\"phase-list\">"
  , "        <li><span>Request</span><strong>ready</strong></li>"
  , "        <li><span>Plan</span><strong>waiting</strong></li>"
  , "        <li><span>Run</span><strong>local machine</strong></li>"
  , "        <li><span>Verify</span><strong>pending</strong></li>"
  , "      </ol>"
  , "    </section>"
  , "    <section class=\"periphery-section\">"
  , "      <h3>Local connector</h3>"
  , "      <p>If this browser cannot find local tooling, install the Windows connector, then return here and check again.</p>"
  , "      <p><a class=\"periphery-action\" href=\"/install/llambda-local-connector-setup.cmd\">Download Windows setup</a></p>"
  , "    </section>"
  , "    <section class=\"periphery-section\">"
  , "      <h3>Nemotron key</h3>"
  , "      <p>Get an NVIDIA NIM API key, then store it in the Windows connector installed by MSIX. The hosted site should not receive the key.</p>"
  , "      <p><a class=\"periphery-action\" href=\"https://build.nvidia.com/settings/api-keys\" target=\"_blank\" rel=\"noopener\">Get NVIDIA API key</a></p>"
  , "    </section>"
  , "    <section class=\"periphery-section\">"
  , "      <h3>Evidence</h3>"
  , "      <p>Claims, patches, tool calls, and verification records will open here as concrete session objects.</p>"
  , "    </section>"
  , "    <section class=\"periphery-section\">"
  , "      <h3>llambda-web kernel</h3>"
  , "      <p>Core model: request, response, route, middleware, HTML, form decoding, WAI adapter, and signed Windows MSIX connector boundary.</p>"
  , "    </section>"
  ]

productHtml :: P.Product -> String
productHtml siteProduct =
  page (P.productName siteProduct)
    (  [ "<main>"
       , "  <p><a href=\"/downloads.html\">Downloads</a></p>"
       , "  <h1>" ++ escapeHtml (P.productName siteProduct) ++ "</h1>"
       , "  <p class=\"lede\">" ++ escapeHtml (P.productSummary siteProduct) ++ "</p>"
       ]
    ++ productHero siteProduct
    ++ [ "  <section class=\"install-panel\">"
       , "    <div class=\"product-header\">"
       , "      <h2>Install</h2>"
       , "      <span class=\"badge\">" ++ escapeHtml (P.productStatus siteProduct) ++ "</span>"
       , "    </div>"
       , "    <p>" ++ escapeHtml (P.productInstallNote siteProduct) ++ "</p>"
       ]
    ++ commandBox ("install-" ++ P.productSlug siteProduct) (P.productInstallCommand siteProduct)
    ++ commandList "Expanded commands" (P.productCommands siteProduct)
    ++ [ "  </section>"
       , "  <section class=\"install-panel\">"
       , "    <h2>What this provides</h2>"
       , "    <ul class=\"plain-list\">"
       ]
    ++ map (\item -> "      <li>" ++ escapeHtml item ++ "</li>") (P.productProvides siteProduct)
    ++ [ "    </ul>"
       , "  </section>"
       , "  <section class=\"install-panel\">"
       , "    <h2>Current packaging state</h2>"
       , "    <p>" ++ escapeHtml (P.productPackaging siteProduct) ++ "</p>"
       , "  </section>"
       , "</main>"
       , "  <script src=\"/static/downloads.js?v=20260616-products\"></script>"
       ])

playgroundHtml :: SiteConfig -> String
playgroundHtml _cfg =
  page "Car Test Bench"
    (  [ "<main>"
       , "  <h1>Car test bench</h1>"
       , "  <p id=\"auth-status\" class=\"status\">Checking sign-in...</p>"
       , "  <form id=\"car-test-form\">"
       , "    <div class=\"grid\">"
       , "      <div>"
       , "        <label for=\"car-name\">Name</label>"
       , "        <input id=\"car-name\" name=\"name\" value=\"default-smoother-stack\">"
       , "      </div>"
       , "      <div>"
       , "        <label for=\"test-mode\">Mode</label>"
       , "        <select id=\"test-mode\" name=\"mode\">"
       , "          <option value=\"bore-analyze\">Bore analyze</option>"
       , "          <option value=\"matrix-test\">Matrix test</option>"
       , "        </select>"
       , "      </div>"
       , "      <div>"
       , "        <label for=\"matrix-size\">Matrix size</label>"
       , "        <select id=\"matrix-size\" name=\"matrixSize\">"
       , "          <option value=\"smoke\">Smoke</option>"
       , "          <option value=\"standard\">Standard</option>"
       , "          <option value=\"wide\">Wide</option>"
       , "        </select>"
       , "      </div>"
       , "    </div>"
       , "    <div class=\"grid\">"
       ]
    ++ textarea "datatype-block" "Datatype" defaultDatatypeBlock
    ++ textarea "stateful-block" "Stateful" defaultStatefulBlock
    ++ textarea "parametric-block" "Parametric" defaultParametricBlock
    ++ textarea "parameters-block" "Parameters" defaultParametersBlock
    ++ [ "    </div>"
       , "    <div class=\"toolbar\">"
       , "      <button id=\"submit-car-test\" class=\"button-primary\" type=\"submit\" disabled>Run test</button>"
       , "      <a href=\"/account.html\">Account</a>"
       , "    </div>"
       , "  </form>"
       , "  <pre id=\"result\"></pre>"
       , "</main>"
       , firebaseCoreScripts
       , "  <script src=\"/static/auth.js?v=20260616-products\"></script>"
       , "  <script src=\"/static/car-test.js?v=20260616-products\"></script>"
       ])

textarea :: String -> String -> String -> [String]
textarea fieldId label content =
  [ "      <div>"
  , "        <label for=\"" ++ fieldId ++ "\">" ++ escapeHtml label ++ "</label>"
  , "        <textarea id=\"" ++ fieldId ++ "\" spellcheck=\"false\">" ++ escapeHtml content ++ "</textarea>"
  , "      </div>"
  ]

productHero :: P.Product -> [String]
productHero siteProduct =
  [ "  <figure class=\"product-hero\">"
  , "    <img src=\"/static/images/" ++ P.productImage siteProduct ++ "\" alt=\"" ++ escapeHtml (P.productName siteProduct) ++ " product illustration\">"
  , "  </figure>"
  ]

productCardImage :: P.Product -> [String]
productCardImage siteProduct =
  [ "      <figure class=\"product-card-image\">"
  , "        <img src=\"/static/images/" ++ P.productImage siteProduct ++ "\" alt=\"" ++ escapeHtml (P.productName siteProduct) ++ " product illustration\">"
  , "      </figure>"
  ]

productCard :: P.Product -> [String]
productCard siteProduct =
  [ "    <article class=\"product-card\" id=\"" ++ P.productSlug siteProduct ++ "\">"
  , "      <div class=\"product-header\">"
  , "        <h2>" ++ escapeHtml (P.productName siteProduct) ++ "</h2>"
  , "        <span class=\"badge\">" ++ escapeHtml (P.productStatus siteProduct) ++ "</span>"
  , "      </div>"
  ]
  ++ productCardImage siteProduct
  ++ [ "      <p>" ++ escapeHtml (P.productSummary siteProduct) ++ "</p>"
  , "      <p><a href=\"/products/" ++ P.productSlug siteProduct ++ ".html\">Product page</a></p>"
  ]
  ++ commandBox ("install-" ++ P.productSlug siteProduct) (P.productInstallCommand siteProduct)
  ++ [ "    </article>" ]

commandList :: String -> [(String, String)] -> [String]
commandList title commands =
  [ "    <h3>" ++ escapeHtml title ++ "</h3>" ]
  ++ concatMap renderCommand commands
  where
    renderCommand (label, command) =
      [ "    <div class=\"command-group\">"
      , "      <p class=\"command-label\">" ++ escapeHtml label ++ "</p>"
      ]
      ++ commandBox ("cmd-" ++ commandId label) command
      ++ [ "    </div>" ]

commandId :: String -> String
commandId =
  map normalize
  where
    normalize c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | c >= 'a' && c <= 'z' = c
      | c >= '0' && c <= '9' = c
      | otherwise = '-'

commandBox :: String -> String -> [String]
commandBox fieldId command =
  [ "    <div class=\"command-row\">"
  , "      <textarea id=\"" ++ fieldId ++ "\" class=\"command-text\" readonly spellcheck=\"false\">" ++ escapeHtml command ++ "</textarea>"
  , "      <button class=\"copy-button\" type=\"button\" data-copy-target=\"" ++ fieldId ++ "\" aria-label=\"Copy command\">Copy</button>"
  , "    </div>"
  ]

defaultDatatypeBlock :: String
defaultDatatypeBlock =
  unlines
    [ "data WheelCar = WheelCar"
    , "  { wcPos :: Double"
    , "  , wcVel :: Double"
    , "  } deriving (Read, Show, Eq)"
    ]

defaultStatefulBlock :: String
defaultStatefulBlock =
  unlines
    [ "data Smoother = Smoother"
    , "  { smootherAlpha :: Double"
    , "  , smootherValue :: Double"
    , "  } deriving (Read, Show, Eq)"
    , ""
    , "data StatefulCar = StatefulCar"
    , "  { preSmoothers :: [Smoother]"
    , "  , postSmoothers :: [Smoother]"
    , "  , previousSmoothedInput :: Maybe Double"
    , "  , unStateful :: WheelCar"
    , "  } deriving (Read, Show, Eq)"
    , ""
    , "initialState :: StatefulCar"
    , "initialState = StatefulCar [Smoother 0.35 0, Smoother 0.2 0] [Smoother 0.5 0, Smoother 0.25 0] Nothing (WheelCar 0 0)"
    , ""
    , "stepSmoother :: Double -> Smoother -> (Smoother, Double)"
    , "stepSmoother input (Smoother alpha old) ="
    , "  let value = old + alpha * (input - old)"
    , "  in (Smoother alpha value, value)"
    , ""
    , "runSmootherStack :: [Smoother] -> Double -> ([Smoother], Double)"
    , "runSmootherStack [] value = ([], value)"
    , "runSmootherStack (smoother:rest) value ="
    , "  let (smoother', value') = stepSmoother value smoother"
    , "      (rest', output) = runSmootherStack rest value'"
    , "  in (smoother' : rest', output)"
    , ""
    , "stepState :: Double -> StatefulCar -> StatefulCar"
    , "stepState accel (StatefulCar preStack postStack previous (WheelCar p v)) ="
    , "  let (preStack', smoothedInput) = runSmootherStack preStack accel"
    , "      gradient = case previous of"
    , "        Nothing -> 0"
    , "        Just old -> smoothedInput - old"
    , "      (postStack', smoothedGradient) = runSmootherStack postStack gradient"
    , "      v' = v + smoothedGradient"
    , "  in StatefulCar preStack' postStack' (Just smoothedInput) (WheelCar (p + v') v')"
    , ""
    , "getWheelCar :: StatefulCar -> WheelCar"
    , "getWheelCar = unStateful"
    ]

defaultParametricBlock :: String
defaultParametricBlock =
  unlines
    [ "data Params = Params { mass :: Double, drag :: Double } deriving (Show, Read, Eq)"
    , ""
    , "applyParams :: Params -> WheelCar -> WheelCar"
    , "applyParams (Params m d) (WheelCar p v) ="
    , "  let v' = (v - d * v) / m"
    , "  in WheelCar p v'"
    ]

defaultParametersBlock :: String
defaultParametersBlock =
  unlines
    [ "parametersVector :: [Double]"
    , "parametersVector = [0.32712120153009894,-0.5,0.1974897487089038,0.5896522298455239,0.0,-5.484528131783012e-2,0.0,0.1,0.34078283854745767,0.790040553547442,0.5368317777290942,0.11576319765299567,0.16780070029199126,0.45190566591918474,0.7326758002461449,0.0,0.3358222281560302,0.6019360696896912,0.36108614038676023,0.0,1.0]"
    ]

loginHtml :: SiteConfig -> String
loginHtml _cfg =
  page "Sign in"
    [ "<main>"
    , "  <h1>Sign in</h1>"
    , "  <form id=\"login-form\" class=\"auth-panel\">"
    , "    <label for=\"login-email\">Email</label>"
    , "    <input id=\"login-email\" name=\"email\" type=\"email\" autocomplete=\"email\" required>"
    , "    <label for=\"login-password\">Password</label>"
    , "    <input id=\"login-password\" name=\"password\" type=\"password\" autocomplete=\"current-password\" required>"
    , "    <div class=\"toolbar\">"
    , "      <button id=\"login-submit\" class=\"button-primary\" type=\"submit\">Sign in</button>"
    , "      <button id=\"google-login\" class=\"copy-button\" type=\"button\">Google</button>"
    , "    </div>"
    , "    <div class=\"auth-actions\">"
    , "      <button id=\"create-account\" type=\"button\">Create account</button>"
    , "      <button id=\"reset-password\" type=\"button\">Reset password</button>"
    , "    </div>"
    , "    <p id=\"login-status\" class=\"status\">Use your existing account to sign in.</p>"
    , "  </form>"
    , "</main>"
    , firebaseCoreScripts
    , "  <script src=\"/static/auth.js?v=20260616-products\"></script>"
    ]

accountHtml :: SiteConfig -> String
accountHtml _cfg =
  page "Account"
    [ "<main>"
    , "  <h1>Account</h1>"
    , "  <p id=\"account-state\">Checking sign-in...</p>"
    , "  <button id=\"logout-button\">Sign out</button>"
    , "</main>"
    , firebaseCoreScripts
    , "  <script src=\"/static/auth.js?v=20260616-products\"></script>"
    ]

-- | The visible inbox: what the local machine has reported, and the control for
-- letting ChatGPT read it.
--
-- The page is the bridge in this architecture. It reads landing results from the
-- connector on 127.0.0.1 and uploads them to the signed-in user's interaction,
-- which is the only path by which anything leaves the machine. ChatGPT then
-- reads the interaction over MCP and never touches the machine at all.
interactionHtml :: SiteConfig -> String
interactionHtml _cfg =
  page "Interaction"
    [ "<main>"
    , "  <h1>Your llambda interaction</h1>"
    , "  <p id=\"interaction-state\">Checking sign-in...</p>"
    , "  <section id=\"interaction-detail\" hidden>"
    , "    <p>Your board URL, for an agent to read: <code id=\"board-url\"></code></p>"
    , "    <p id=\"board-access\">Agent access: checking...</p>"
    , "    <p id=\"connector-state\">Local connector: checking...</p>"
    , "    <p>"
    , "      <button id=\"sync-button\">Upload local results</button>"
    , "      <button id=\"chatgpt-button\">Enable agent access</button>"
    , "    </p>"
    , "    <div id=\"board-detail\" hidden>"
    , "      <p>Give this URL to the agent. It returns your recent messages;"
    , "         add <code>?format=json</code> for a machine-readable version.</p>"
    , "      <p><a id=\"board-link\" href=\"#\"></a></p>"
    , "    </div>"
    , "    <h2>Inbox</h2>"
    , "    <ul id=\"interaction-events\"></ul>"
    , "  </section>"
    , "</main>"
    , firebaseCoreScripts
    , "  <script type=\"module\" src=\"/static/interaction.js?v=20260808-interaction\"></script>"
    ]

firebaseCoreScripts :: String
firebaseCoreScripts =
  unlines
    [ "  <script src=\"https://www.gstatic.com/firebasejs/12.14.0/firebase-app-compat.js\"></script>"
    , "  <script src=\"https://www.gstatic.com/firebasejs/12.14.0/firebase-auth-compat.js\"></script>"
    ]

escapeHtml :: String -> String
escapeHtml =
  concatMap escapeChar

escapeChar :: Char -> String
escapeChar char =
  case char of
    '<' -> "&lt;"
    '>' -> "&gt;"
    '&' -> "&amp;"
    '"' -> "&quot;"
    '\'' -> "&#39;"
    _ -> [char]
