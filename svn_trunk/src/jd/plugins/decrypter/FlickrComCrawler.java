//jDownloader - Downloadmanager
//Copyright (C) 2009  JD-Team support@jdownloader.org
//
//This program is free software: you can redistribute it and/or modify
//it under the terms of the GNU General Public License as published by
//the Free Software Foundation, either version 3 of the License, or
//(at your option) any later version.
//
//This program is distributed in the hope that it will be useful,
//but WITHOUT ANY WARRANTY; without even the implied warranty of
//MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
//GNU General Public License for more details.
//
//You should have received a copy of the GNU General Public License
//along with this program.  If not, see <http://www.gnu.org/licenses/>.
package jd.plugins.decrypter;

import java.io.IOException;
import java.text.DecimalFormat;
import java.text.ParseException;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Random;
import java.util.concurrent.TimeUnit;

import org.appwork.storage.TypeRef;
import org.appwork.utils.StringUtils;
import org.appwork.utils.Time;
import org.appwork.utils.formatter.TimeFormatter;
import org.appwork.utils.parser.UrlQuery;
import org.jdownloader.plugins.controller.LazyPlugin;
import org.jdownloader.scripting.JavaScriptEngineFactory;

import jd.PluginWrapper;
import jd.config.SubConfiguration;
import jd.controlling.AccountController;
import jd.controlling.ProgressController;
import jd.http.Browser;
import jd.http.URLConnectionAdapter;
import jd.nutils.encoding.Encoding;
import jd.parser.Regex;
import jd.plugins.Account;
import jd.plugins.AccountInvalidException;
import jd.plugins.CryptedLink;
import jd.plugins.DecrypterException;
import jd.plugins.DecrypterPlugin;
import jd.plugins.DownloadLink;
import jd.plugins.FilePackage;
import jd.plugins.LinkStatus;
import jd.plugins.Plugin;
import jd.plugins.PluginException;
import jd.plugins.PluginForDecrypt;
import jd.plugins.PluginForHost;
import jd.plugins.components.PluginJSonUtils;
import jd.plugins.hoster.FlickrCom;

@DecrypterPlugin(revision = "$Revision: 54357 $", interfaceVersion = 3, names = { "flickr.com" }, urls = { "https?://(?:secure\\.|www\\.)?flickr\\.com/(?:photos|groups|gp)/.+" })
public class FlickrComCrawler extends PluginForDecrypt {
    public FlickrComCrawler(PluginWrapper wrapper) {
        super(wrapper);
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.IMAGE_GALLERY };
    }

    private static final String                  TYPE_FAVORITES           = "^https?://[^/]+/photos/([^<>\"/]+)/favorites(/.+)?";
    private static final String                  TYPE_GROUPS              = "^https?://[^/]+/groups/([^<>\"/]+)([^<>\"]+)?";
    private static final String                  TYPE_SET_SINGLE          = "^https?://[^/]+/photos/([^<>\"/]+)/(?:sets|albums)/(\\d+).*";
    private static final String                  TYPE_GALLERY             = "^https?://[^/]+/photos/([^<>\"/]+)/galleries/(\\d+).*";
    private static final String                  TYPE_SETS_OF_USER_ALL    = "^https?://[^/]+/photos/([^/]+)/(?:albums|sets)/?$";
    private static final String                  TYPE_PHOTO               = "https?://[^/]+/photos/.*?";
    private static final String                  TYPE_USER                = "^https?://[^/]+/photos/([^/]+)/?$";
    private static final String                  INVALIDLINKS             = "^https?://[^/]+/(photos/(me|upload|tags.*?)|groups/[^<>\"/]+/rules|groups/[^<>\"/]+/discuss.*?)";
    public static final String                   API_BASE                 = "https://api.flickr.com/";
    private static final int                     api_max_entries_per_page = 500;
    private static LinkedHashMap<String, String> INTERNAL_USERNAME_CACHE  = new LinkedHashMap<String, String>() {
                                                                              @Override
                                                                              protected boolean removeEldestEntry(Map.Entry<String, String> eldest) {
                                                                                  return size() > 200;
                                                                              };
                                                                          };
    private static LinkedHashMap<String, String> INTERNAL_GROUPNAME_CACHE = new LinkedHashMap<String, String>() {
                                                                              @Override
                                                                              protected boolean removeEldestEntry(Map.Entry<String, String> eldest) {
                                                                                  return size() > 200;
                                                                              };
                                                                          };
    private static HashMap<String, Object>       api                      = new HashMap<String, Object>();

    private Browser prepBrowserAPI(final Browser br) {
        br.setFollowRedirects(true);
        br.setLoadLimit(br.getLoadLimit() * 3);
        return br;
    }

    /**
     * Using API: https://www.flickr.com/services/api/ - with websites public apikey.
     */
    @SuppressWarnings("deprecation")
    public ArrayList<DownloadLink> decryptIt(final CryptedLink param, ProgressController progress) throws Exception {
        final String contenturl = correctAddedURL(param);
        if (contenturl.matches(INVALIDLINKS) || contenturl.matches("(?i)^https://[^/]+/photos/groups/$") || contenturl.contains("/map")) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        prepBrowserAPI(this.br);
        final PluginForHost flickrHostPlugin = this.getNewPluginForHostInstance(this.getHost());
        Account account = AccountController.getInstance().getValidAccount(this.getHost());
        if (account != null) {
            /* Login whenever possible */
            logger.info("Account available -> Logging in");
            try {
                ((jd.plugins.hoster.FlickrCom) flickrHostPlugin).login(account, true);
            } catch (final Throwable e) {
                logger.log(e);
                logger.info("Can't use existing account because login failed");
                /* Must be called with the account BEFORE it is set to null, otherwise the account can't be flagged as faulty. */
                this.handleAccountException(account, e);
                account = null;
            }
        }
        if (flickrHostPlugin.canHandle(contenturl)) {
            /* Pass to hostplugin */
            final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
            ret.add(createDownloadlink(contenturl));
            return ret;
        } else {
            if (contenturl.matches("^https?://[^/]+/gp/.+")) {
                br.getPage(contenturl);
                final String redirectedurl = br.getURL();
                if (flickrHostPlugin.canHandle(redirectedurl)) {
                    /* Single photo -> Pass to hostplugin */
                    final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
                    ret.add(createDownloadlink(redirectedurl));
                    return ret;
                } else if (canHandle(redirectedurl)) {
                    /*
                     * Guest pass link ("/gp/<nsid>/<passkey>"): Gives anonymous access to non-public albums. Flickr redirects to the normal
                     * album URL and sets a cookie that grants access. Without that cookie the API answers with {"stat":"fail","code":1,
                     * "message":"Photoset not found"}. Because of this we must continue crawling in this instance instead of returning the
                     * redirected URL as a new link (a new crawler instance would have a fresh Browser without the guest pass cookie). The
                     * cookie stays in our Browser instance and is sent along with the API requests. Tested/confirmed working.
                     */
                    if (redirectedurl.matches(TYPE_SETS_OF_USER_ALL)) {
                        return apiCrawlSetsOfUser(param, redirectedurl, account);
                    } else {
                        return crawlStreamsAPI(param, redirectedurl, account);
                    }
                }
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            if (contenturl.matches(TYPE_SETS_OF_USER_ALL)) {
                return apiCrawlSetsOfUser(param, contenturl, account);
            } else {
                return crawlStreamsAPI(param, contenturl, account);
            }
        }
    }

    /** Corrects links added by the user. */
    private String correctAddedURL(final CryptedLink param) {
        String remove_string = null;
        String newurl = Encoding.htmlDecode(param.getCryptedUrl()).replaceFirst("(?i)http://", "https://");
        newurl = newurl.replace("secure.flickr.com/", this.getHost() + "/");
        final String[] removeStuff = { "(/player/.+)", "(/with/.+)" };
        for (final String removethis : removeStuff) {
            remove_string = new Regex(newurl, removethis).getMatch(0);
            if (remove_string != null) {
                newurl = newurl.replace(remove_string, "");
            }
        }
        if (newurl.matches(TYPE_PHOTO)) {
            remove_string = new Regex(newurl, "(/sizes/.+)").getMatch(0);
            if (remove_string != null) {
                newurl = newurl.replace(remove_string, "");
            }
        }
        return newurl;
    }

    /**
     * Handles crawl via API.
     *
     * @throws Exception
     */
    private ArrayList<DownloadLink> crawlStreamsAPI(final CryptedLink param, final String contenturl, final Account account) throws Exception {
        final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
        final String apikey = getPublicAPIKey(this, this.br);
        if (StringUtils.isEmpty(apikey)) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        br.getHeaders().put("Origin", "https://www." + this.getHost());
        br.getHeaders().put("Referer", "https://www." + this.getHost());
        br.getHeaders().put("Accept", "*/*");
        String usernameFromURL = null;
        String username = null; // username lowercase (inside URLs) e.g. "exampleusername"
        String usernameInternal = null; // Internal username e.g. "123456@N04"
        boolean givenUsernameDataIsValidForAllMediaItems;
        /* Set this if we pre-access items to e.g. get specific fields in beforehand. */
        boolean alreadyAccessedFirstPage;
        String nameOfMainMap;
        final UrlQuery query = new UrlQuery();
        query.add("api_key", apikey);
        query.add("extras", FlickrCom.getApiParamExtras());
        query.add("format", "json");
        /* Max items per page: Can be lowered below for API methods which don't accept the default. */
        int maxEntriesPerPage = api_max_entries_per_page;
        /* True if the crawl does not need a login and can therefore be continued logged out if the API fails while logged in. */
        boolean retryLoggedOutPossible = false;
        /* Becomes false if we switch to logged out crawling although an account is available. */
        boolean loggedin = account != null;
        query.add("per_page", Integer.toString(maxEntriesPerPage));
        query.add("hermes", "1");
        query.add("hermesClient", "1");
        query.add("nojsoncallback", "1");
        if (account != null) {
            query.add("csrf", Encoding.urlEncode(account.getStringProperty(FlickrCom.PROPERTY_ACCOUNT_CSRF)));
            query.add("viewerNSID", Encoding.urlEncode(account.getStringProperty(FlickrCom.PROPERTY_ACCOUNT_USERNAME_INTERNAL)));
        } else {
            query.add("csrf", "");
        }
        final FlickrAlbum album = new FlickrAlbum();
        if (contenturl.matches(TYPE_SET_SINGLE)) {
            album.setType(AlbumType.SET);
            usernameFromURL = new Regex(contenturl, TYPE_SET_SINGLE).getMatch(0);
            album.setSetID(new Regex(contenturl, TYPE_SET_SINGLE).getMatch(1));
            /* This request is only needed to get the title and owner of the photoset */
            query.add("photoset_id", album.getSetID());
            /* Append the info-only method to a copy of the query string so that "query" itself stays unchanged. */
            apiGetPage(API_BASE + "services/rest?" + query.toString() + "&method=flickr.photosets.getInfo");
            final Map<String, Object> entries = JavaScriptEngineFactory.jsonToJavaMap(br.toString());
            final Map<String, Object> setInfo = (Map<String, Object>) entries.get("photoset");
            usernameInternal = (String) setInfo.get("owner");
            album.setUsernameFull((String) setInfo.get("ownername"));
            album.setTitle((String) JavaScriptEngineFactory.walkJson(setInfo, "title/_content"));
            album.setDescription((String) JavaScriptEngineFactory.walkJson(setInfo, "description/_content"));
            album.setCreateTimestamp(Long.parseLong(setInfo.get("date_create").toString()) * 1000);
            album.setLastUpdatedTimestamp(Long.parseLong(setInfo.get("date_update").toString()) * 1000);
            query.addAndReplace("method", "flickr.photosets.getPhotos");
            nameOfMainMap = "photoset";
            alreadyAccessedFirstPage = false;
            givenUsernameDataIsValidForAllMediaItems = true;
        } else if (contenturl.matches(TYPE_GALLERY)) {
            album.setType(AlbumType.GALLERY);
            usernameFromURL = new Regex(contenturl, TYPE_GALLERY).getMatch(0);
            album.setGalleryID(new Regex(contenturl, TYPE_GALLERY).getMatch(1));
            query.add("method", "flickr.galleries.getPhotos");
            query.add("gallery_id", album.getGalleryID());
            /* Only request gallery info on first request: Do not add it to "query" itself. */
            apiGetPage(API_BASE + "services/rest?" + query.toString() + "&get_gallery_info=1");
            final Map<String, Object> entries = restoreFromString(br.toString(), TypeRef.MAP);
            final Map<String, Object> galleryInfo = (Map<String, Object>) entries.get("gallery");
            username = (String) galleryInfo.get("username");
            usernameInternal = (String) galleryInfo.get("owner");
            album.setTitle((String) JavaScriptEngineFactory.walkJson(galleryInfo, "title/_content"));
            album.setDescription((String) JavaScriptEngineFactory.walkJson(galleryInfo, "description/_content"));
            album.setCreateTimestamp(Long.parseLong(galleryInfo.get("date_create").toString()) * 1000);
            album.setLastUpdatedTimestamp(Long.parseLong(galleryInfo.get("date_update").toString()) * 1000);
            nameOfMainMap = "photos";
            alreadyAccessedFirstPage = true;
            givenUsernameDataIsValidForAllMediaItems = false;
        } else if (contenturl.matches(TYPE_FAVORITES)) {
            album.setType(AlbumType.USER_FAVORITES);
            usernameFromURL = new Regex(contenturl, TYPE_FAVORITES).getMatch(0);
            usernameInternal = this.lookupUser(usernameFromURL, account);
            query.add("method", "flickr.favorites.getList");
            query.add("user_id", Encoding.urlEncode(usernameInternal));
            nameOfMainMap = "photos";
            alreadyAccessedFirstPage = false;
            givenUsernameDataIsValidForAllMediaItems = false;
        } else if (contenturl.matches(TYPE_GROUPS)) {
            album.setType(AlbumType.GROUPS);
            usernameFromURL = new Regex(contenturl, TYPE_GROUPS).getMatch(0);
            usernameInternal = this.lookupGroup(usernameFromURL, account);
            query.add("group_id", Encoding.urlEncode(usernameInternal));
            query.add("method", "flickr.groups.pools.getPhotos");
            /* Only request group info on first request. */
            apiGetPage(API_BASE + "services/rest?" + query.toString() + "&get_group_info=1");
            final Map<String, Object> entries = JavaScriptEngineFactory.jsonToJavaMap(br.toString());
            final Map<String, Object> groupInfo = (Map<String, Object>) entries.get("group");
            username = (String) groupInfo.get("pathalias");
            album.setUsernameFull((String) groupInfo.get("name"));
            /* Use name of group as title */
            album.setTitle((String) groupInfo.get("name"));
            /* Get group create date and convert it to timestamp */
            final String groupCreateDate = (String) JavaScriptEngineFactory.walkJson(groupInfo, "datecreate/_content");
            album.setCreateTimestamp(TimeFormatter.getMilliSeconds(groupCreateDate, "yyyy-MM-dd HH:mm:ss", Locale.ENGLISH));
            album.setLastUpdatedTimestamp(Long.parseLong(JavaScriptEngineFactory.walkJson(groupInfo, "dateactivity/_content").toString()) * 1000);
            nameOfMainMap = "photos";
            alreadyAccessedFirstPage = true;
            givenUsernameDataIsValidForAllMediaItems = false;
        } else if (contenturl.matches(TYPE_USER)) {
            album.setType(AlbumType.USER);
            /* Crawl all items of a user */
            usernameFromURL = new Regex(contenturl, TYPE_USER).getMatch(0);
            usernameInternal = this.lookupUser(usernameFromURL, account);
            query.add("user_id", usernameInternal);
            /*
             * 2026-12-09: flickr.people.getPublicPhotos only accepts per_page <= 100 now. Higher values (e.g. 500) fail with
             * {"stat":"fail","code":2,"message":"Excessive photo offset"} already on page 1. The other methods used here still accept 500.
             * flickr.people.getPhotos still accepts 500 and returns only public items without login. Because it would also return items
             * which are only visible for the logged in user, it is only used when no account is available.
             */
            if (account == null) {
                query.add("method", "flickr.people.getPhotos");
            } else {
                query.add("method", "flickr.people.getPublicPhotos");
                maxEntriesPerPage = 100;
                query.addAndReplace("per_page", Integer.toString(maxEntriesPerPage));
                /*
                 * getPublicPhotos only returns public items, so a login is not needed to get them (only hidden mature content may be
                 * missing when logged out) -> We may fall back to logged out crawling if the API fails with an account.
                 */
                retryLoggedOutPossible = true;
            }
            nameOfMainMap = "photos";
            alreadyAccessedFirstPage = false;
            givenUsernameDataIsValidForAllMediaItems = true;
        } else {
            /* Unsupported URL */
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        if (looksLikeInternalUsername(usernameFromURL)) {
            usernameInternal = usernameFromURL;
        } else if (username == null) {
            username = usernameFromURL;
        }
        album.setUsernameURL(usernameFromURL);
        album.setUsernameInternal(usernameInternal);
        album.setUsername(username);
        FilePackage fp = null;
        int totalNumberofItems = -1;
        int totalpages = -1;
        int imagePosition = 0;
        DecimalFormat df = null;
        int page = 1;
        pagination: do {
            if (page > 1 || !alreadyAccessedFirstPage) {
                query.addAndReplace("page", Integer.toString(page));
                try {
                    apiGetPage(API_BASE + "services/rest?" + query.toString());
                } catch (final PluginException pe) {
                    if (!br.containsHTML("Excessive photo offset")) {
                        throw pe;
                    }
                    /* e.g. {"stat":"fail","code":2,"message":"Excessive photo offset"} */
                    /* Typically happens after crawling 4100 items (on page 41->42 with 100 items per page). */
                    if (retryLoggedOutPossible) {
                        /*
                         * Workaround: Continue logged out, same as it is done for crawls without account: Remove the account parameters and
                         * use the method for logged out users. per_page stays the same so the current page number is still valid. Only done
                         * once and only for crawls which don't need a login (see declaration of the variable).
                         */
                        retryLoggedOutPossible = false;
                        loggedin = false;
                        logger.info("Got error 'Excessive photo offset' on page " + page + " --> Retrying logged out");
                        query.addAndReplace("csrf", "");
                        query.remove("viewerNSID");
                        query.addAndReplace("method", "flickr.people.getPhotos");
                        /* Remove all cookies (login cookies) too, otherwise the API still treats us as logged in. */
                        br.clearCookies(null);
                        try {
                            apiGetPage(API_BASE + "services/rest?" + query.toString());
                        } catch (final PluginException pe2) {
                            if (br.containsHTML("Excessive photo offset") && ret.size() > 0) {
                                logger.info("Workaround failed");
                                return ret;
                            }
                            throw pe2;
                        }
                    } else if (ret.size() > 0) {
                        logger.info("Detected early abort");
                        return ret;
                    } else {
                        throw pe;
                    }
                }
            }
            final Map<String, Object> entries = JavaScriptEngineFactory.jsonToJavaMap(br.toString());
            final Map<String, Object> photoInfo = (Map<String, Object>) entries.get(nameOfMainMap);
            totalpages = ((Number) photoInfo.get("pages")).intValue();
            totalNumberofItems = ((Number) photoInfo.get("total")).intValue();
            if (totalNumberofItems == 0) {
                /* The album/user/group itself exists (otherwise the API would have returned an error) but it is empty. */
                logger.info("ZERO items available");
                return ret;
            }
            if (df == null || fp == null) {
                /* Set this on first run. */
                df = new DecimalFormat(String.valueOf(totalNumberofItems).replaceAll("\\d", "0"));
                album.setTotalNumberofItems(totalNumberofItems);
                fp = FilePackage.getInstance();
                fp.setName(this.getFormattedPackagename(album));
                if (!StringUtils.isEmpty(album.getDescription())) {
                    fp.setComment(album.getDescription());
                }
            }
            final List<Map<String, Object>> photoList = (List<Map<String, Object>>) photoInfo.get("photo");
            final boolean looksLikeSomeItemsAreMissing = page < totalpages && photoList.size() < maxEntriesPerPage;
            if (looksLikeSomeItemsAreMissing) {
                logger.info("There is probably hidden mature content present? Found only " + photoList.size() + " of max " + maxEntriesPerPage + " items on page " + page + " although we're not yet on the last page");
            }
            photoLoop: for (final Map<String, Object> photo : photoList) {
                imagePosition += 1;
                final String thisUsernameSlug = (String) photo.get("pathalias");
                final String thisUsernameInternal = (String) photo.get("owner");
                final String photoID = photo.get("id").toString();
                final String usernameForContentURL;
                if (givenUsernameDataIsValidForAllMediaItems) {
                    usernameForContentURL = usernameFromURL;
                } else if (!StringUtils.isEmpty(thisUsernameSlug)) {
                    usernameForContentURL = thisUsernameSlug;
                } else {
                    usernameForContentURL = thisUsernameInternal;
                }
                if (StringUtils.isEmpty(usernameForContentURL)) {
                    /* This should never happen! */
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                }
                String contentURL = buildContentURL(usernameForContentURL, photoID);
                /* The following is really only to match the URLs exactly like in browser and is not necessary for that URL to be valid! */
                if (album.getSetID() != null) {
                    contentURL += "/in/album-" + album.getSetID() + "/";
                } else if (album.getGalleryID() != null) {
                    contentURL += "/in/gallery-" + usernameFromURL + "-" + album.getGalleryID();
                }
                final DownloadLink pic = createDownloadlink(contentURL);
                FlickrCom.parseInfoAPI(this, pic, photo);
                {
                    /* Set different username/name properties in context */
                    if (givenUsernameDataIsValidForAllMediaItems) {
                        setStringProperty(pic, FlickrCom.PROPERTY_USERNAME, username, false);
                        setStringProperty(pic, FlickrCom.PROPERTY_USERNAME_INTERNAL, usernameInternal, false);
                        setStringProperty(pic, FlickrCom.PROPERTY_USERNAME_FULL, album.getUsernameFull(), false);
                    }
                    /* Overwrite previously set properties if our "photo" object has them too as we can trust those ones 100%. */
                    pic.setProperty(FlickrCom.PROPERTY_USERNAME_URL, usernameForContentURL);
                }
                if (album.getSetID() != null) {
                    pic.setProperty(FlickrCom.PROPERTY_SET_ID, album.getSetID());
                }
                if (album.getGalleryID() != null) {
                    pic.setProperty(FlickrCom.PROPERTY_GALLERY_ID, album.getGalleryID());
                }
                pic.setProperty(FlickrCom.PROPERTY_ORDER_ID, df.format(imagePosition));
                FlickrCom.setFilename(this, pic);
                pic.setAvailable(true);
                pic._setFilePackage(fp);
                distribute(pic);
                ret.add(pic);
            }
            logger.info("Crawled page " + page + " / " + totalpages + " | Progress: " + ret.size() + "/" + totalNumberofItems + " | account=" + (account != null) + " | loggedin=" + loggedin);
            if (this.isAbort()) {
                logger.info("Stopping because: Aborted by user");
                return ret;
            } else if (page >= totalpages) {
                logger.info("Stopping because: Reached last page number " + page);
                break pagination;
            } else {
                page += 1;
                /* continue pagination; */
            }
        } while (true);
        if (ret.size() != totalNumberofItems) {
            logger.warning("Number of results != expected number of results: Found: " + ret.size() + " Expected: " + totalNumberofItems);
        }
        return ret;
    }

    private String getFormattedPackagename(final FlickrAlbum album) throws ParseException {
        String ret;
        final SubConfiguration cfg = getPluginConfig();
        final String customStringForEmptyTags = FlickrCom.getCustomStringForEmptyTags(this);
        if (album.getType() == AlbumType.GALLERY || album.getType() == AlbumType.SET) {
            ret = cfg.getStringProperty(FlickrCom.CUSTOM_PACKAGENAME_SET_GALLERY, FlickrCom.defaultCustomPackagenameSetGallery);
        } else {
            ret = cfg.getStringProperty(FlickrCom.CUSTOM_PACKAGENAME_OTHERS, FlickrCom.defaultCustomPackagenameOthers);
        }
        final String userDefinedDateFormat = cfg.getStringProperty(FlickrCom.CUSTOM_DATE, FlickrCom.defaultCustomDate);
        final String dateFormatted = FlickrCom.formatToUserDefinedDate(album.getCreateTimestamp(), userDefinedDateFormat, customStringForEmptyTags);
        final String dateUpdatedFormatted = FlickrCom.formatToUserDefinedDate(album.getLastUpdatedTimestamp(), userDefinedDateFormat, customStringForEmptyTags);
        ret = ret.replace("*type*", StringUtils.firstNotEmpty(album.getTypeAsString(), customStringForEmptyTags));
        ret = ret.replace("*total_number_of_items*", Integer.toString(album.getTotalNumberofItems()));
        ret = ret.replace("*set_id*", StringUtils.firstNotEmpty(album.getSetID(), customStringForEmptyTags));
        ret = ret.replace("*gallery_id*", StringUtils.firstNotEmpty(album.getGalleryID(), customStringForEmptyTags));
        ret = ret.replace("*set_or_gallery_id*", StringUtils.firstNotEmpty(album.getSetOrGalleryID(), customStringForEmptyTags));
        ret = ret.replace("*date*", dateFormatted);
        ret = ret.replace("*date_update*", dateUpdatedFormatted);
        ret = ret.replace("*title*", StringUtils.firstNotEmpty(album.getTitle(), customStringForEmptyTags));
        ret = ret.replace("*username*", StringUtils.firstNotEmpty(album.getUsername(), customStringForEmptyTags));
        ret = ret.replace("*username_internal*", StringUtils.firstNotEmpty(album.getUsernameInternal(), customStringForEmptyTags));
        ret = ret.replace("*username_full*", StringUtils.firstNotEmpty(album.getUsernameFull(), customStringForEmptyTags));
        ret = ret.replace("*username_url*", StringUtils.firstNotEmpty(album.getUsernameURL(), customStringForEmptyTags));
        ret = ret.replace("*description*", StringUtils.firstNotEmpty(album.getDescription(), customStringForEmptyTags));
        return ret;
    }

    /** Crawls all sets/albums of a user. */
    private ArrayList<DownloadLink> apiCrawlSetsOfUser(final CryptedLink param, final String contenturl, final Account account) throws Exception {
        final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
        final String username = new Regex(contenturl, TYPE_SETS_OF_USER_ALL).getMatch(0);
        if (username == null) {
            /* Most likely developer mistake */
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        final String nsid = lookupUser(username, account);
        final UrlQuery query = new UrlQuery();
        query.add("format", "json");
        query.add("api_key", getPublicAPIKey(this, br));
        query.add("per_page", Integer.toString(api_max_entries_per_page));
        query.add("user_id", Encoding.urlEncode(nsid));
        query.add("method", "flickr.photosets.getList");
        query.add("hermes", "1");
        query.add("hermesClient", "1");
        query.add("nojsoncallback", "1");
        if (account != null) {
            query.add("csrf", Encoding.urlEncode(account.getStringProperty(FlickrCom.PROPERTY_ACCOUNT_CSRF)));
            query.add("viewerNSID", Encoding.urlEncode(account.getStringProperty(FlickrCom.PROPERTY_ACCOUNT_USERNAME_INTERNAL)));
        } else {
            query.add("csrf", "");
        }
        int totalitems = -1;
        int maxPage = -1;
        int page = 1;
        do {
            query.addAndReplace("page", Integer.toString(page));
            this.apiGetPage(API_BASE + "services/rest?" + query.toString());
            final Map<String, Object> entries = JavaScriptEngineFactory.jsonToJavaMap(br.toString());
            final Map<String, Object> setInfo = (Map<String, Object>) entries.get("photosets");
            totalitems = ((Number) setInfo.get("total")).intValue();
            maxPage = ((Number) setInfo.get("pages")).intValue();
            logger.info("Crawling page " + page + " / " + maxPage + " | Sets crawler: " + ret.size() + " / " + totalitems);
            final List<Map<String, Object>> sets = (List<Map<String, Object>>) setInfo.get("photoset");
            for (final Map<String, Object> set : sets) {
                /* Those ones go back into our crawler. */
                final String contenturlSet = "https://www." + this.getHost() + "/photos/" + username + "/sets/" + set.get("id") + "/";
                final DownloadLink fina = createDownloadlink(contenturlSet);
                ret.add(fina);
            }
            if (this.isAbort()) {
                logger.info("Stopping because: Aborted by user");
                return ret;
            } else if (sets.isEmpty()) {
                /* Do not stop on "less than max items per page" as the API may return fewer items per page than requested. */
                logger.info("Stopping because: Current page is empty");
                break;
            } else if (page >= maxPage) {
                logger.info("Stopping because: Reached last page: " + maxPage);
                break;
            } else {
                page += 1;
                /* Continue */
            }
        } while (true);
        if (ret.size() < totalitems) {
            logger.warning("Number of results != expected number of results: Found: " + ret.size() + " Expected: " + totalitems);
        }
        return ret;
    }

    public static boolean looksLikeInternalUsername(final String str) {
        if (str == null) {
            return false;
        } else if (str.matches("\\d+@N\\d+")) {
            return true;
        } else {
            return false;
        }
    }

    private String lookupUser(final String username, final Account account) throws Exception {
        if (StringUtils.isEmpty(username)) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        } else if (looksLikeInternalUsername(username)) {
            /* We already got what we need. */
            return username;
        } else {
            synchronized (INTERNAL_USERNAME_CACHE) {
                if (!INTERNAL_USERNAME_CACHE.containsKey(username)) {
                    final String userURL = "https://www." + this.getHost() + "/photos/" + username + "/";
                    final UrlQuery query = new UrlQuery();
                    query.add("format", "json");
                    if (account != null) {
                        query.add("csrf", Encoding.urlEncode(account.getStringProperty(FlickrCom.PROPERTY_ACCOUNT_CSRF)));
                    } else {
                        query.add("csrf", "");
                    }
                    query.add("api_key", getPublicAPIKey(this, br));
                    query.add("method", "flickr.urls.lookupUser");
                    query.add("url", Encoding.urlEncode(userURL));
                    query.add("nojsoncallback", "1");
                    apiGetPage(API_BASE + "services/rest?" + query.toString());
                    final Map<String, Object> entries = JavaScriptEngineFactory.jsonToJavaMap(br.toString());
                    final String usernameInternal = (String) JavaScriptEngineFactory.walkJson(entries, "user/id");
                    if (StringUtils.isEmpty(usernameInternal)) {
                        throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                    }
                    INTERNAL_USERNAME_CACHE.put(username, usernameInternal);
                }
                return INTERNAL_USERNAME_CACHE.get(username);
            }
        }
    }

    private String lookupGroup(final String groupname, final Account account) throws Exception {
        if (StringUtils.isEmpty(groupname)) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        } else if (looksLikeInternalUsername(groupname)) {
            /* We already got what we need. */
            return groupname;
        }
        synchronized (INTERNAL_GROUPNAME_CACHE) {
            if (!INTERNAL_GROUPNAME_CACHE.containsKey(groupname)) {
                final String groupURL = "https://www." + this.getHost() + "/groups/" + groupname + "/";
                final UrlQuery query = new UrlQuery();
                query.add("format", "json");
                if (account != null) {
                    query.add("csrf", Encoding.urlEncode(account.getStringProperty(FlickrCom.PROPERTY_ACCOUNT_CSRF)));
                } else {
                    query.add("csrf", "");
                }
                query.add("api_key", getPublicAPIKey(this, br));
                query.add("method", "flickr.urls.lookupGroup");
                query.add("url", Encoding.urlEncode(groupURL));
                query.add("nojsoncallback", "1");
                apiGetPage(API_BASE + "services/rest?" + query.toString());
                final Map<String, Object> entries = JavaScriptEngineFactory.jsonToJavaMap(br.toString());
                final String usernameInternal = (String) JavaScriptEngineFactory.walkJson(entries, "group/id");
                if (StringUtils.isEmpty(usernameInternal)) {
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                }
                INTERNAL_GROUPNAME_CACHE.put(groupname, usernameInternal);
            }
            return INTERNAL_GROUPNAME_CACHE.get(groupname);
        }
    }

    private static Object LOCK = new Object();

    private void apiGetPage(final String url) throws Exception {
        synchronized (LOCK) {
            final URLConnectionAdapter con = br.openGetConnection(url);
            try {
                switch (con.getResponseCode()) {
                case 500:
                case 504:
                    con.setAllowedResponseCodes(new int[] { con.getResponseCode() });
                    br.followConnection();
                    sleep(1000, getCurrentLink().getCryptedLink());
                    br.getPage(url);
                    break;
                default:
                    br.followConnection();
                    break;
                }
            } finally {
                con.disconnect();
            }
        }
        this.handleAPIErrors(this.br);
    }

    /* Handles most of the possible API errorcodes - most of them should never happen. */
    private void handleAPIErrors(final Browser br) throws Exception {
        final Map<String, Object> entries = JavaScriptEngineFactory.jsonToJavaMap(br.toString());
        final String status = (String) entries.get("stat");
        if (StringUtils.equalsIgnoreCase(status, "fail")) {
            // final String messageServerside = (String) entries.get("message");
            final int statuscode = ((Number) entries.get("code")).intValue();
            final String statusMessage;
            switch (statuscode) {
            case 0:
                /* Everything ok */
                statusMessage = null;
                break;
            case 1:
                /**
                 * This will also happen for items for which an account is required. Browser will return a more accurate error (403) in this
                 * case but we won't do the extra step to find the exact reason of failure.
                 */
                statusMessage = "Group/user/photo not found - possibly invalid nsid (or account required to view)";
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            case 2:
                statusMessage = "No user specified or permission denied";
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            case 98:
                /* Login failed */
                statusMessage = "Login failed";
                throw new AccountInvalidException();
            case 100:
                /* Invalid api key */
                statusMessage = "Invalid api key";
                throw new AccountInvalidException();
            case 105:
                statusMessage = "Service currently unavailable";
                throw new DecrypterException("API_SERVICE_CURRENTLY_UNAVAILABLE");
            case 106:
                /* This should never happen */
                statusMessage = "Write operation failed";
                throw new DecrypterException("API_WRITE_OPERATION FAILED");
            case 111:
                /* This should never happen */
                statusMessage = "Format not found";
                throw new DecrypterException("API_FORMAT_NOT_FOUND");
            case 112:
                /* This should never happen */
                statusMessage = "Method not found";
                throw new DecrypterException("API_METHOD_NOT_FOUND");
            case 114:
                statusMessage = "Invalid SOAP envelope";
                throw new DecrypterException("API_INVALID_SOAP_ENVELOPE");
            case 115:
                statusMessage = "Invalid XML-RPC Method Call";
                throw new DecrypterException("API_INVALID_XML_RPC_METHOD_CALL");
            case 116:
                statusMessage = "Bad URL found";
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            default:
                /**
                 * 2021-09-22: E.g. {"stat":"fail","code":119,"message":"The API thinks the user is logged out, but the client thinks the
                 * user is 123456@N04"} </br>
                 * --> This may happen if we try to do API calls without user loggedin cookies!
                 */
                statusMessage = "Unknown/unsupported statusCode:" + statuscode;
                logger.info(statusMessage);
                throw new DecrypterException(statusMessage);
            }
        }
    }

    public static String getPublicAPIKey(final Plugin plugin, final Browser br) throws IOException {
        synchronized (api) {
            if (!api.containsKey("apikey") || !api.containsKey("timestamp") || Time.systemIndependentCurrentJVMTimeMillis() - ((Number) api.get("timestamp")).longValue() > TimeUnit.HOURS.toMillis(1)) {
                if (!api.containsKey("apikey")) {
                    plugin.getLogger().info("apikey needs to be crawled for the first time");
                } else {
                    plugin.getLogger().info("apikey refresh required");
                }
                final Browser brc = br.cloneBrowser();
                brc.setFollowRedirects(true);
                brc.setVerbose(false);
                /* 2025-01-02: apikey is now not available anymore in html of main page. */
                String apikey = null;
                try {
                    brc.getPage("https://www.flickr.com/photos/" + new Random().nextInt(10000) + "/");
                    apikey = brc.getRegex("root\\.YUI_config\\.flickr\\.api\\.site_key\\s*=\\s*\"([^\"]+)\"").getMatch(0);
                    if (apikey == null) {
                        apikey = PluginJSonUtils.getJsonValue(brc, "api_key");
                    }
                } catch (final IOException e) {
                    /* E.g. random user does not exist (404) -> Use fallback key below. */
                    plugin.getLogger().log(e);
                }
                if (StringUtils.isEmpty(apikey)) {
                    /* Try static attempt as final fallback. Do not store this one in api map! */
                    return "d4164f487cc0c73caae134d4644b3410";
                }
                api.put("apikey", apikey);
                api.put("timestamp", Time.systemIndependentCurrentJVMTimeMillis());
            }
            return api.get("apikey").toString();
        }
    }

    private String buildContentURL(final String pathAlias, final String contentID) {
        return "https://www." + this.getHost() + "/photos/" + pathAlias + "/" + contentID;
    }

    public boolean setStringProperty(final DownloadLink link, final String property, String value, final boolean overwrite) {
        return FlickrCom.setStringProperty(this, link, property, value, overwrite);
    }

    public boolean hasCaptcha(final CryptedLink link, final jd.plugins.Account acc) {
        return false;
    }

    public boolean isProxyRotationEnabledForLinkCrawler() {
        return false;
    }

    private enum AlbumType {
        SET("Set"),
        GALLERY("Gallery"),
        GROUPS("Groups"),
        USER("User"),
        USER_FAVORITES("Favorites");

        private final String stringValue;

        private AlbumType(String value) {
            stringValue = value;
        }

        public String getNiceName() {
            return stringValue;
        }
    }

    public class FlickrAlbum {
        protected AlbumType getType() {
            return albumType;
        }

        protected String getTypeAsString() {
            return albumType.getNiceName();
        }

        protected void setType(AlbumType albumType) {
            this.albumType = albumType;
        }

        protected String getUsername() {
            return username;
        }

        protected void setUsername(String username) {
            this.username = username;
        }

        protected String getUsernameURL() {
            return usernameURL;
        }

        protected void setUsernameURL(String usernameURL) {
            this.usernameURL = usernameURL;
        }

        protected String getUsernameInternal() {
            return usernameInternal;
        }

        protected void setUsernameInternal(String usernameInternal) {
            this.usernameInternal = usernameInternal;
        }

        protected String getUsernameFull() {
            return usernameFull;
        }

        protected void setUsernameFull(String usernameFull) {
            this.usernameFull = usernameFull;
        }

        protected String getGalleryID() {
            return galleryID;
        }

        protected void setGalleryID(String galleryID) {
            this.galleryID = galleryID;
        }

        protected String getSetID() {
            return setID;
        }

        protected void setSetID(String setID) {
            this.setID = setID;
        }

        public String getDescription() {
            return description;
        }

        public void setDescription(String description) {
            this.description = description;
        }

        public String getTitle() {
            return title;
        }

        public void setTitle(String title) {
            this.title = title;
        }

        public long getCreateTimestamp() {
            return createTimestamp;
        }

        public void setCreateTimestamp(long createTimestamp) {
            this.createTimestamp = createTimestamp;
        }

        public long getLastUpdatedTimestamp() {
            return lastUpdatedTimestamp;
        }

        public void setLastUpdatedTimestamp(long lastUpdatedTimestamp) {
            this.lastUpdatedTimestamp = lastUpdatedTimestamp;
        }

        public int getTotalNumberofItems() {
            return totalNumberofItems;
        }

        public void setTotalNumberofItems(int totalNumberofItems) {
            this.totalNumberofItems = totalNumberofItems;
        }

        protected String getSetOrGalleryID() {
            if (this.setID != null) {
                return this.setID;
            } else if (this.galleryID != null) {
                return this.galleryID;
            } else {
                return null;
            }
        }

        private AlbumType albumType            = null;
        private String    username             = null;
        private String    usernameURL          = null;
        private String    usernameInternal     = null;
        private String    usernameFull         = null;
        private String    galleryID            = null;
        private String    setID                = null;
        private String    title                = null;
        private String    description          = null;
        private long      createTimestamp      = -1;
        private long      lastUpdatedTimestamp = -1;
        private int       totalNumberofItems   = -1;

        public FlickrAlbum() {
        }

        public FlickrAlbum(final String usernameURL) {
            this.usernameURL = usernameURL;
        }
    }
}