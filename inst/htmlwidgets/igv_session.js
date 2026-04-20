HTMLWidgets.widget({

  name: 'igv_session',

  type: 'output',

  factory: function(el, width, height) {

    var browser = null;

    return {

      renderValue: function(x) {
        // Clear any existing browser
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
