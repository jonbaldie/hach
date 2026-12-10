module Hach.ChatGPTAuthSpec (spec) where

import Crypto.Hash (SHA256(..))
import Crypto.Number.Serialize (i2osp)
import qualified Crypto.PubKey.RSA as RSA
import qualified Crypto.PubKey.RSA.PKCS15 as PKCS15
import Data.Aeson (Value, encode, object, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Base64.URL as Base64
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Hach.ChatGPT.Protocol
import Test.Hspec

spec :: Spec
spec = do
  describe "ChatGPT OAuth authorization" $ do
    it "computes the RFC 7636 S256 challenge" $
      pkceChallenge "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk"
        `shouldBe` "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"

    it "ignores a callback with missing, incorrect, or duplicate state" $ do
      let callback = authorizationCallback "expected" Nothing
      map (isNothing . callback)
        [ "?code=code&client_id=oaiapp_hach"
        , "?state=wrong&code=code&client_id=oaiapp_hach"
        , "?state=expected&state=expected&code=code&client_id=oaiapp_hach"
        ] `shouldBe` [True, True, True]

    it "requires an issued client ID for registration and preserves it on reauthorization" $ do
      let observe = fmap (fmap (\result -> (issuedClientId result, authorizationCode result)))
          callback expected = observe . authorizationCallback "expected" expected
      callback Nothing "?state=expected&code=code%2Bvalue&client_id=oaiapp_hach"
        `shouldBe` Just (Right ("oaiapp_hach", "code+value"))
      callback (Just "oaiapp_hach") "?state=expected&code=code"
        `shouldBe` Just (Right ("oaiapp_hach", "code"))
      map (callback Nothing)
        [ "?state=expected&code=code"
        , "?state=expected&code=code&client_id=dynamic_agent_client"
        , "?state=expected&code=old&code=new&client_id=oaiapp_hach"
        ] `shouldSatisfy` all (maybe False isLeft)
      callback (Just "oaiapp_hach") "?state=expected&code=code&client_id=oaiapp_other"
        `shouldSatisfy` maybe False isLeft

    it "fails closed after a valid state when consent was denied" $
      fmap (fmap issuedClientId)
        (authorizationCallback "expected" Nothing "?state=expected&error=access_denied&code=code&client_id=oaiapp_hach")
          `shouldSatisfy` maybe False isLeft

  describe "ChatGPT credentials" $ do
    let now = posixSecondsToUTCTime 1790032532
        lifetime = ["token_type" .= ("Bearer" :: Text), "expires_in" .= (3600 :: Int)]
        replacement = "refresh_token" .= ("replacement" :: Text)
        access = "access_token" .= ("access" :: Text)
        wireFields = access : replacement : lifetime
        granted = "scope" .= T.unwords planScopes
        signedIdentity = "id_token" .= ("header.claims.signature" :: Text)
        result = fmap (\fields -> (refreshToken (credentials fields), identityToken fields))
    it "requires a verified identity candidate and confirmed scopes after login" $ do
      result (tokenGrant now Nothing (object (granted : signedIdentity : wireFields)))
        `shouldBe` Right ("replacement", Just "header.claims.signature")
      result (tokenGrant now Nothing (object (signedIdentity : wireFields))) `shouldSatisfy` isLeft
      result (tokenGrant now Nothing (object (granted : wireFields))) `shouldSatisfy` isLeft

    it "retains omitted refresh scopes and rejects an explicitly reduced grant" $ do
      let refresh = result . tokenGrant now (Just planScopes) . object
      refresh wireFields `shouldBe` Right ("replacement", Nothing)
      refresh (("scope" .= ("openid offline_access resource.invoke" :: Text)) : wireFields)
        `shouldSatisfy` isLeft

    it "rejects a missing replacement token or a token with a header delimiter" $ do
      let refresh = result . tokenGrant now (Just planScopes) . object
      refresh (access : lifetime) `shouldSatisfy` isLeft
      refresh (("access_token" .= ("bad\r\nheader" :: Text)) : replacement : lifetime)
        `shouldSatisfy` isLeft

  describe "ChatGPT identity verification" $
    it "accepts a valid RS256 signature only for the expected issuer, client, nonce and lifetime" $ do
      (publicKey, privateKey) <- RSA.generate 256 65537
      let jwks = object ["keys" .= [object
            [ "kty" .= ("RSA" :: Text), "kid" .= ("fixture" :: Text)
            , "n" .= jwkNumber (RSA.public_n publicKey), "e" .= jwkNumber (RSA.public_e publicKey)
            ]]]
          now = posixSecondsToUTCTime 1790032532
          check = verifyIdentity now "oaiapp_hach" (Just "generated-nonce") jwks
          sign = fixtureToken privateKey
          baseline = sign (claims issuer "oaiapp_hach" "generated-nonce" 1790036132)
      case baseline of
        Left _ -> expectationFailure "synthetic key could not sign the ID token"
        Right token -> do
          check token `shouldBe` Right "fixture-subject"
          check (token <> "x") `shouldSatisfy` isLeft
      map (fmap check . sign)
        [ claims "https://example.com" "oaiapp_hach" "generated-nonce" 1790036132
        , claims issuer "oaiapp_other" "generated-nonce" 1790036132
        , claims issuer "oaiapp_hach" "other-nonce" 1790036132
        , claims issuer "oaiapp_hach" "generated-nonce" 1790032520
        ] `shouldSatisfy` all (either (const False) isLeft)

  describe "ChatGPT plan model discovery" $
    it "preserves listed slugs and their order, and skips incomplete entries" $ do
      let model visibility slug = object
            ["visibility" .= (visibility :: Text), "slug" .= (slug :: Text), "display_name" .= slug]
      modelCatalog (object ["models" .= [object ["visibility" .= ("list" :: Text)], model "list" "available-z", model "hidden" "hidden-id", model "list" "available-a"]])
        `shouldBe` Right ["available-z", "available-a"]
      modelOptions (object ["models" .= [object
        ["visibility" .= ("list" :: Text), "slug" .= ("available" :: Text)
        , "display_name" .= ("Available" :: Text), "supported_reasoning_levels" .= (False :: Bool)]]])
        `shouldBe` Right [("available", Nothing)]
      modelOptions (object ["models" .= [object
        ["visibility" .= ("list" :: Text), "slug" .= ("available" :: Text)
        , "display_name" .= ("Available" :: Text), "supported_reasoning_levels" .= ([] :: [Value])]]])
        `shouldBe` Right [("available", Just [])]
      modelCatalog (object ["models" .= [object ["visibility" .= ("list" :: Text)]]])
        `shouldBe` Right []

jwkNumber :: Integer -> Text
jwkNumber = TE.decodeUtf8 . Base64.encodeUnpadded . i2osp

claims :: Text -> Text -> Text -> Integer -> [Pair]
claims tokenIssuer audience nonce expiration =
  [ "iss" .= tokenIssuer, "aud" .= audience, "nonce" .= nonce
  , "sub" .= ("fixture-subject" :: Text), "exp" .= expiration, "iat" .= (1790032500 :: Integer)
  ]

fixtureToken :: RSA.PrivateKey -> [Pair] -> Either RSA.Error Text
fixtureToken key fields = do
  let header = jsonSegment (object ["alg" .= ("RS256" :: Text), "kid" .= ("fixture" :: Text)])
      message = header <> "." <> jsonSegment (object fields)
  signature <- PKCS15.sign Nothing (Just SHA256) key message
  pure (TE.decodeUtf8 (message <> "." <> Base64.encodeUnpadded signature))

jsonSegment :: Value -> ByteString
jsonSegment = Base64.encodeUnpadded . BL.toStrict . encode
