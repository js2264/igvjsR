HTMLWidgets.widget({

  name: 'igv_session',

  type: 'output',

  factory: function(el, width, height) {

    var browser = null;

    function initBrowser(el, x) {
      el.innerHTML = '';
      el.style.height = x.height || '600px';

      var config = x.config;
      config.queryParametersSupported = false;

      igv.createBrowser(el, config).then(function(b) {
        browser = b;
        if (x.locus) {
          browser.search(x.locus);
        }
      });
    }

    return {

      renderValue: function(x) {
        var igvUrl = x.igvjs_url;

        // If a CDN URL is provided and igv is not yet loaded, load it
        if (igvUrl && typeof igv === 'undefined') {
          var script = document.createElement('script');
          script.src = igvUrl;
          script.onload = function() {
            initBrowser(el, x);
          };
          script.onerror = function() {
            // Fallback: igv.js should be available via htmlwidgets dep
            if (typeof igv !== 'undefined') {
              initBrowser(el, x);
            } else {
              el.innerHTML = '<p style="color:red">Failed to load igv.js from ' +
                igvUrl + '</p>';
            }
          };
          document.head.appendChild(script);
        } else {
          initBrowser(el, x);
        }
      },

      resize: function(width, height) {
        el.style.height = height + 'px';
        if (browser) {
          browser.resize();
        }
      },

      getBrowser: function() {
        return browser;
      }
    };
  }
});
